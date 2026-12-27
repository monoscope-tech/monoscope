import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { randomUUID } from 'node:crypto';
import { existsSync } from 'node:fs';
import { chmod, mkdir, mkdtemp, readdir, readFile, readlink, realpath, rename, rm, stat, symlink, utimes, writeFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { Readable } from 'node:stream';
import { test } from 'node:test';
import { promisify } from 'node:util';
import { fileURLToPath } from 'node:url';
import { jsonLines } from './jsonl.mjs';
import { wake } from './standby.mjs';
import { documentCache, readOnly } from './egress.mjs';
import { hostTools, parseSubmission, runPi } from './pi-host.mjs';
import { runToolCall } from '@earendil-works/pi-agent-core';
import { ModelRuntime, SessionManager } from '@earendil-works/pi-coding-agent';
import { AssistantMessageEventStream } from '@earendil-works/pi-ai';

const exec = promisify(execFile);
const records = (chunks, limit) => Array.fromAsync(jsonLines(Readable.from(chunks.map((chunk) => Buffer.from(chunk))), limit));

test('research submissions obey the supplied host schema, including changed limits and strict nested objects', () => {
  const finding = { type: 'object', properties: { line: { type: 'integer', minimum: 1 }, message: { type: 'string', minLength: 1, maxLength: 4 } }, required: ['line', 'message'], additionalProperties: false };
  const parameters = { type: 'object', properties: { findings: { type: 'array', items: finding, maxItems: 1 } }, required: ['findings'], additionalProperties: false };
  const checkout = { policy: { tools: [{ name: 'submit_findings', parameters }] } };
  const valid = { findings: [{ line: 1, message: 'bug' }] };
  assert.equal(parseSubmission(checkout, 'submit_findings', valid), valid);
  for (const draft of [{}, { ...valid, extra: true }, { findings: [...valid.findings, ...valid.findings] }, ...[{ line: 0, message: 'bug' }, { line: 1.5, message: 'bug' }, { line: 1, message: '' }, { line: 1, message: 'large' }, { line: 1, message: 'bug', extra: true }].map((item) => ({ findings: [item] }))]) assert.throws(() => parseSubmission(checkout, 'submit_findings', draft));
  parameters.properties.findings.maxItems = 0;
  assert.throws(() => parseSubmission(checkout, 'submit_findings', valid));
  assert.throws(() => parseSubmission(checkout, 'submit_review', valid), /Host policy does not define submit_review/);
});

test('native bash timeouts reject invalid bounds before the guest and keep the next call usable', async () => {
  const requests = [];
  const tools = hostTools({ policy: { builtins: [] } }, '/unused', async operation => {
    requests.push(operation);
    return { Right: { exitCode: 0, timedOut: false, truncated: false, log: '/run/command.log', output: Buffer.from('ok').toString('base64') } };
  });
  const invoke = async timeout => {
    const call = { type: 'toolCall', id: 'timeout-boundary', name: 'bash', arguments: { command: 'printf ok', ...(timeout === undefined ? {} : { timeout }) } };
    return runToolCall(call, { tools, assistantMessage: { role: 'assistant', content: [call] }, context: { systemPrompt: '', messages: [], tools } });
  };
  for (const timeout of [-1, 0, 2 ** 32, NaN, Infinity]) {
    const outcome = await invoke(timeout);
    assert.equal(outcome.isError, true, String(timeout));
    assert.deepEqual(requests, []);
  }
  for (const timeout of [undefined, 0.01, 1, 2 ** 32 - 1]) assert.equal((await invoke(timeout)).isError, false, String(timeout));
  assert.deepEqual(requests.map(operation => operation.contents.timeout), [null, 0.01, 1, 2 ** 32 - 1]);
});

// A fix's one cold build with no timeout ran 49 minutes and used its whole budget before it could submit.
test('native bash calls end by the agent deadline, whatever timeout they ask for', async () => {
  const requests = [];
  const tools = hostTools({ policy: { builtins: [] } }, '/unused', async operation => {
    requests.push(operation);
    return { Right: { exitCode: 0, timedOut: false, truncated: false, log: '/run/command.log', output: Buffer.from('ok').toString('base64') } };
  }, Date.now() + 90_000);
  for (const timeout of [undefined, 2 ** 32 - 1, 30]) {
    const call = { type: 'toolCall', id: 'deadline', name: 'bash', arguments: { command: 'cabal build', ...(timeout === undefined ? {} : { timeout }) } };
    await runToolCall(call, { tools, assistantMessage: { role: 'assistant', content: [call] }, context: { systemPrompt: '', messages: [], tools } });
  }
  const [unset, huge, small] = requests.map(operation => operation.contents.timeout);
  // Each call reads the clock, so two calls may straddle a second and differ by one.
  assert.ok([unset, huge].every(t => t <= 90 && t >= 85) && Math.abs(huge - unset) <= 1, `${unset} ${huge}`);
  assert.equal(small, 30);
});

test('oversized JSONL records are rejected regardless of newline or chunk boundaries', async () => {
  for (const chunks of [['12345'], ['12345\n'], ['123', '45'], ['123', '45\n'], ['ok\n12345\n'], ['1234', '5\n']]) {
    await assert.rejects(records(chunks, 4), /Protocol record exceeds its size limit/);
  }
  await assert.rejects(records([Buffer.alloc(16 * 1024 * 1024 + 1, 97)]), /Protocol record exceeds its size limit/);
});

test('JSONL preserves valid records at the byte limit and LF-only framing', async () => {
  assert.deepEqual(await records(['1234\n\n12', '34\n1234'], 4), ['1234', '', '1234', '1234']);
  assert.deepEqual(await records(['abc\r', '\n'], 4), ['abc']);
  assert.deepEqual(await records(['"\u2028\u2029"\n'], 8), ['"\u2028\u2029"']);
  assert.deepEqual(await records(['é', 'é\n'], 4), ['éé']);
  await assert.rejects(records(['ééé\n'], 4), /Protocol record exceeds its size limit/);
});

test('guest builds use one available or explicitly selected engine through asset export', async (t) => {
  for (const { engines, preferred, profile = 'minimal', selected } of [
    { engines: ['podman'], selected: 'podman', profile: 'monoscope' },
    { engines: ['docker', 'podman'], selected: 'docker', profile: 'monoscope' },
    { engines: ['docker'], selected: 'docker', profile: 'browser' },
    { engines: ['docker', 'podman'], preferred: 'podman', selected: 'podman' },
    { engines: ['docker'], preferred: 'podman' },
    { engines: [] },
  ]) await t.test(JSON.stringify({ engines, preferred, profile }), async () => {
    const root = await mkdtemp(join(tmpdir(), 'impact-guest-test-'));
    try {
      // Run the real builder with fake engine executables and only SDK asset export replaced.
      for (const engine of engines) {
        const path = join(root, engine);
        await writeFile(path, `#!${process.execPath}
import { appendFileSync, writeFileSync } from 'node:fs';
import { basename } from 'node:path';
const args = process.argv.slice(2);
appendFileSync(process.env.ENGINE_LOG, JSON.stringify([basename(process.argv[1]), ...args]) + '\\n');
if (args[0] === 'image') console.log('sha256:fixture');
if (args.includes('build')) writeFileSync(args[args.indexOf('--iidfile') + 1], 'sha256:built');
`);
        await chmod(path, 0o755);
      }
      const sdk = 'data:text/javascript,' + encodeURIComponent(`
import { writeFileSync } from 'node:fs';
export const getDefaultBuildConfig = () => ({});
export const buildAssets = async (config) => writeFileSync(process.env.ASSET_CONFIG, JSON.stringify(config));
`);
      const hook = join(root, 'sdk.mjs');
      await writeFile(hook, `import { registerHooks } from 'node:module';
registerHooks({ resolve(specifier, context, next) {
  return specifier === '@earendil-works/gondolin' ? { url: ${JSON.stringify(sdk)}, shortCircuit: true } : next(specifier, context);
} });`);
      const env = { ...process.env, PATH: root, ENGINE_LOG: join(root, 'engine.jsonl'), ASSET_CONFIG: join(root, 'assets.json'), IMPACT_REVIEW_DEPS_IMAGE: 'deps' };
      delete env.IMPACT_REVIEW_CONTAINER_ENGINE;
      delete env.MONOSCOPE_BUILDER;
      if (profile === 'browser') {
        env.MONOSCOPE_BUILDER = 'monoscope-local-amd64';
        env.IMPACT_REVIEW_DEPS_IMAGE = 'deps@sha256:' + 'a'.repeat(64);
      }
      if (preferred) env.IMPACT_REVIEW_CONTAINER_ENGINE = preferred;
      const build = () => exec(process.execPath, ['--import', hook, fileURLToPath(new URL('./build-guest.mjs', import.meta.url)), profile, join(root, 'output')], { env, timeout: 30000 });
      if (!selected) {
        await assert.rejects(build(), /No usable container engine/);
        return;
      }
      await build();
      const commands = (await readFile(env.ENGINE_LOG, 'utf8')).trim().split('\n').map(JSON.parse);
      assert.ok(commands.every(([engine]) => engine === selected));
      const steps = commands.map(([, command]) => command);
      if (profile === 'browser') {
        assert.deepEqual(steps, ['--version', 'buildx', 'run']);
        assert.deepEqual(commands[1].slice(2, 8), ['build', '--builder', env.MONOSCOPE_BUILDER, '--platform', 'linux/amd64', '--load']);
        assert.equal(commands[2].at(-1), '/opt/proof-kit/seed.sh');
      } else assert.deepEqual(steps, profile === 'minimal' ? ['--version', 'build'] : ['--version', 'image', 'tag', 'build']);
      const config = JSON.parse(await readFile(env.ASSET_CONFIG, 'utf8'));
      assert.deepEqual(config.oci, { image: 'sha256:built', pullPolicy: 'never', runtime: selected });
    } finally { await rm(root, { recursive: true, force: true }); }
  });
});

test('native sessions preserve events, recoverable RPC errors and cleanup on EOF or abort', { timeout: 10000 }, async (t) => {
  const root = await mkdtemp(join(tmpdir(), 'impact-native-session-'));
  const previous = process.env.IMPACT_REVIEW_NATIVE_CLI;
  try {
    const cli = join(root, 'native.mjs');
    await writeFile(cli, `#!${process.execPath}
import assert from 'node:assert/strict';
import { readFileSync, writeFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
const args = process.argv.slice(2);
assert.equal(args[0], 'workspace');
const request = JSON.parse(readFileSync(args[args.indexOf('--request') + 1], 'utf8'));
assert.equal(request.ownerPid, process.ppid);
if (args[1] === 'check') {
  assert.ok(args.includes('--bridge'));
  console.log(JSON.stringify(request));
  process.exit(0);
}
assert.equal(args[1], 'session');
assert.equal(readFileSync(request.host.workspace.script, 'utf8'), 'trusted preparation');
const send = (value) => process.stdout.write(JSON.stringify(value) + '\\n');
const finish = (outcome) => {
  writeFileSync(request.cleanup, outcome);
  process.stdout.write(JSON.stringify({ event: 'agent_allocation', receipt: { id: outcome } }) + '\\n', () => process.exit(0));
};
process.once('SIGTERM', () => finish('aborted'));
send({ event: 'agent_allocation', receipt: { id: 'before-ready' } });
send({ Right: { skills: '/fixture-skills' } });
for await (const line of createInterface({ input: process.stdin })) {
  const message = JSON.parse(line);
  if (message.tag === 'Check') send({ Left: 'Comparison budget exhausted' });
  else if (message.tag === 'Wait') send({ event: 'command_started' });
  else send({ Right: message.contents });
}
finish('eof');
`);
    await chmod(cli, 0o755);
    process.env.IMPACT_REVIEW_NATIVE_CLI = cli;
    const { runRegression, withNativeSession } = await import('./workspace.mjs');
    await t.test('standalone regression invokes the native verifier', async () => {
      const request = { projectId: 'project', base: 'base', artifact: { script: 'test' }, revisions: [['base', 'base']] };
      const result = await runRegression(request, { assetDir: '/image', buildId: 'pinned-image' }, { artifactDir: '/artifacts', checkout: '/checkout' });
      assert.deepEqual(result, { ...request, imageBuildId: 'pinned-image', workspace: { tag: 'Pristine' }, ownerPid: process.pid });
    });
    for (const abort of [false, true]) await t.test(abort ? 'abort' : 'normal EOF', async () => {
      const controller = new AbortController();
      const cleanup = join(root, abort ? 'abort-cleanup' : 'eof-cleanup');
      const events = [];
      const session = withNativeSession({ host: { workspace: {} }, cleanup }, {
        signal: controller.signal, script: 'trusted preparation',
        onEvent(event) {
          events.push(event);
          if (event.type === 'command_started') controller.abort();
        },
      }, async (ready, rpc) => {
        assert.deepEqual(ready, { skills: '/fixture-skills' });
        if (abort) return rpc('Wait', null);
        await assert.rejects(rpc('Check', {}), /Comparison budget exhausted/);
        return rpc('Operate', { path: '/workspace/source.hs' });
      });
      if (abort) await assert.rejects(session, /closed before replying/);
      else assert.deepEqual(await session, { path: '/workspace/source.hs' });
      const outcome = abort ? 'aborted' : 'eof';
      assert.equal(await readFile(cleanup, 'utf8'), outcome);
      assert.deepEqual(events.filter((event) => event.type === 'agent_allocation').map((event) => event.receipt.id), ['before-ready', outcome]);
    });
    await t.test('already aborted', async () => {
      const controller = new AbortController();
      controller.abort();
      const cleanup = join(root, 'pre-abort-cleanup');
      await assert.rejects(withNativeSession({ host: { workspace: {} }, cleanup }, {
        signal: controller.signal, script: 'trusted preparation', onEvent() {},
      }, () => assert.fail('An aborted session must not become ready')), { name: 'AbortError' });
      await assert.rejects(readFile(cleanup), { code: 'ENOENT' });
    });
  } finally {
    if (previous === undefined) delete process.env.IMPACT_REVIEW_NATIVE_CLI;
    else process.env.IMPACT_REVIEW_NATIVE_CLI = previous;
    await rm(root, { recursive: true, force: true });
  }
});


test('sandbox bridge loads its real SDK imports and answers without creating a VM', async () => {
  const bridge = exec(process.execPath, [fileURLToPath(new URL('./sandbox.mjs', import.meta.url))], { timeout: 10000 });
  bridge.child.stdin.end(JSON.stringify({ tag: 'Resolve', contents: '/nonexistent-monoscope-guest' }) + '\n');
  const { stdout } = await bridge;
  assert.equal(typeof JSON.parse(stdout).Left, 'string');
});


test('standby waits for QEMU to listen on its socket and honors cancellation', async () => {
  const dir = await mkdtemp('/tmp/standby-');
  try {
    const path = join(dir, 'binding'), server = createServer();
    await new Promise(resolve => server.listen(path, resolve));
    try { await rename(path, join(dir, 'qmp')); }
    finally { await new Promise(resolve => server.close(resolve)); }
    await assert.rejects(wake(dir, null, AbortSignal.timeout(100)), { name: 'AbortError' });
  } finally { await rm(dir, {recursive: true, force: true}); }
});

test('sandbox refuses standby operations out of order and never arms a disabled host', async () => {
  for (const tag of ['Wake', 'Park', 'Preboot']) {
    const bridge = exec(process.execPath, [fileURLToPath(new URL('./sandbox.mjs', import.meta.url))], {
      timeout: 10000, env: { ...process.env, PROOF_CACHE_DRIVES: '0' }
    });
    bridge.child.stdin.end(['Preboot', tag].map(tag => JSON.stringify({ tag, contents: [] }) + '\n').join(''));
    const replies = (await bridge).stdout.trim().split('\n').map(line => JSON.parse(line));
    assert.equal(replies[0].Right, false);
    assert.equal(typeof replies[1].Left, 'string');
  }
});


test('resolving a guest preserves earlier resolutions and unregistered cached images', async () => {
  const root = await realpath(await mkdtemp(join(tmpdir(), 'impact-image-store-')));
  const env = { ...process.env, GONDOLIN_IMAGE_STORE: join(root, 'images'), GONDOLIN_SESSIONS_DIR: join(root, 'sessions') };
  const objectsDir = join(root, 'images', 'objects');
  try {
    const makeGuest = async (buildId) => {
      const guest = join(root, buildId);
      await mkdir(guest, { recursive: true });
      await Promise.all(['vmlinuz', 'initramfs', 'rootfs.ext4'].map((name) => writeFile(join(guest, name), name)));
      await writeFile(join(guest, 'manifest.json'), JSON.stringify({ version: 1, buildId, config: { arch: 'x86_64' }, assets: { kernel: 'vmlinuz', initramfs: 'initramfs', rootfs: 'rootfs.ext4' } }));
      return guest;
    };
    const resolveGuest = async (selector) => {
      const bridge = exec(process.execPath, [fileURLToPath(new URL('./sandbox.mjs', import.meta.url))], { timeout: 10000, env });
      bridge.child.stdin.end(JSON.stringify({ tag: 'Resolve', contents: selector }) + '\n');
      return JSON.parse((await bridge).stdout).Right;
    };
    const [tagged, old, current] = ['11111111-2222-4333-8444-555555555555', 'bf102ad2-19de-5d56-802a-53ac05d11108', '5df490c7-ccb8-509e-aafe-2601b862b599'];
    const [taggedDir, oldDir, currentDir] = await Promise.all([tagged, old, current].map(makeGuest));
    await exec(process.execPath, ['--input-type=module', '-e', 'import { importImageFromDirectory, tagImage } from "@earendil-works/gondolin"; const img = importImageFromDirectory(process.argv[1]); tagImage(img.buildId, "pinned:keep", "x86_64");', taggedDir], { env });
    const inflightTmp = `.tmp-${current}-inflight`;
    await mkdir(join(objectsDir, inflightTmp), { recursive: true });

    assert.equal((await resolveGuest(oldDir)).buildId, old);
    assert.deepEqual((await readdir(objectsDir)).sort(), [inflightTmp, tagged, old].sort());

    // Resolving an already-imported buildId or in-store path does not evict other untagged builds.
    assert.equal((await resolveGuest(tagged)).buildId, tagged);
    assert.equal((await resolveGuest(join(objectsDir, tagged))).buildId, tagged);
    assert.deepEqual((await readdir(objectsDir)).sort(), [inflightTmp, tagged, old].sort());

    // A resolved image can still be waiting for Create, or back a retained checkpoint.
    // Concurrent resolution of another profile does not establish its release.
    const [r1, r2] = await Promise.all([resolveGuest(oldDir), resolveGuest(currentDir)]);
    assert.equal(r1.buildId, old);
    assert.equal(r2.buildId, current);
    assert.deepEqual((await readdir(objectsDir)).sort(), [inflightTmp, tagged, current, old].sort());

    try { await exec('qemu-img', ['--version']); } catch (error) { if (error.code === 'ENOENT') return; throw error; }
    const { VmCheckpoint } = await import('@earendil-works/gondolin');
    const disk = join(root, 'baseline.qcow2');
    for (const backing of [join(r2.assetDir, 'rootfs.ext4'), '/etc/hosts']) {
      await exec('qemu-img', ['create', '-u', '-f', 'qcow2', '-F', 'raw', '-b', backing, disk, '1M']);
      VmCheckpoint.writeTrailer(disk, { version: 1, guestAssetBuildId: current });
      const bridge = exec(process.execPath, [fileURLToPath(new URL('./sandbox.mjs', import.meta.url))], { timeout: 10000, env });
      bridge.child.stdin.end([{ tag: 'Resolve', contents: current }, { tag: 'InspectCheckpoint', contents: disk }].map(x => JSON.stringify(x) + '\n').join(''));
      const result = JSON.parse((await bridge).stdout.trim().split('\n')[1]);
      assert.equal(result.Right?.guestAssetBuildId, backing === '/etc/hosts' ? undefined : current);
    }
  } finally {
    await rm(root, { recursive: true, force: true });
  }
});


for (const decision of ['approve', 'reject', 'removed', 'changed-schema']) test(`native Pi continuation resumes the pending host call without repeating a completed file edit or model response: ${decision}`, { timeout: 10000 }, async () => {
  const root = await mkdtemp(join(tmpdir(), 'impact-pi-continuation-'));
  try {
    const firstWorkspace = join(root, 'first'), restoredWorkspace = join(root, 'restored');
    await Promise.all([firstWorkspace, restoredWorkspace, join(root, 'skills')].map((path) => mkdir(path)));
    let modelCalls = 0, fileEdits = 0, checkpoint;
    const hostCalls = [];
    const runtime = await ModelRuntime.create({ authPath: join(root, 'auth.json'), modelsPath: null, refreshOnCreate: false });
    runtime.registerProvider('continuation-fixture', {
      api: 'openai-completions', apiKey: 'fixture-key', baseUrl: 'http://127.0.0.1',
      models: [{ id: 'fixture', name: 'Continuation fixture', reasoning: false, input: ['text'], cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 }, contextWindow: 16384, maxTokens: 1024 }],
      streamSimple(model, context) {
        modelCalls++;
        const results = context.messages.filter((message) => message.role === 'toolResult');
        const call = (id, name, args = {}) => ({ type: 'toolCall', id, name, arguments: args });
        const content = results.some((message) => message.toolName === 'submit_review') ? [{ type: 'text', text: 'Review finished.' }]
          : results.some((message) => message.toolName === 'write_project_memory') ? [call('submit', 'submit_review', { summary: results.findLast((message) => message.toolName === 'write_project_memory').isError ? 'The host action was refused.' : 'The earlier edit survived.' })]
          : [call('edit', 'append_file'), call('remember', 'write_project_memory')];
        const message = { role: 'assistant', content, api: 'openai-completions', provider: model.provider, model: model.id, timestamp: Date.now(), stopReason: content[0].type === 'text' ? 'stop' : 'toolUse', usage: { input: 1, output: 1, cacheRead: 0, cacheWrite: 0, totalTokens: 2, cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, total: 0 } } };
        const stream = new AssistantMessageEventStream();
        queueMicrotask(() => { stream.push({ type: 'start', partial: message }); stream.push({ type: 'done', reason: message.stopReason, message }); });
        return stream;
      },
    });
    const parameters = { type: 'object', properties: {}, additionalProperties: false };
    const policy = { instructions: 'Use the supplied tools to retain the edit and submit a review.', builtins: [], tools: ['append_file', 'write_project_memory', 'submit_review'].map((name) => ({ name, description: name, sequential: true, parameters: name === 'submit_review' ? { type: 'object', properties: { summary: { type: 'string' } }, required: ['summary'], additionalProperties: false } : parameters })) };
    const common = { preparedCheckout: { policy, repositorySkills: root }, request: { provider: 'continuation-fixture', model: 'fixture', prompt: 'Append one edit, remember it, then submit.', thinkingLevel: 'off' }, modelRuntime: runtime, attemptId: '00000000-0000-0000-0000-000000000001', workflow: { name: 'submit_review', prepare: async (draft) => ({ Right: draft }) }, skillsDir: join(root, 'skills'), root, onEvent: () => {} };
    const tools = (workspace) => [{ name: 'append_file', parameters, async execute() { fileEdits++; await writeFile(join(workspace, 'edited.txt'), 'one edit\n', { flag: 'a' }); return { content: [{ type: 'text', text: 'Appended once.' }], details: {} }; } }];
    const original = SessionManager.inMemory('/workspace'), controller = new AbortController();
    await assert.rejects(runPi({ ...common, sessionManager: original, tools: tools(firstWorkspace), signal: controller.signal, optionsTool: async (invocation) => {
      hostCalls.push(invocation.name);
      checkpoint = structuredClone([original.getHeader(), ...original.getEntries()]);
      controller.abort();
      throw new Error('Awaiting the retained action review');
    } }));
    await writeFile(join(restoredWorkspace, 'edited.txt'), await readFile(join(firstWorkspace, 'edited.txt')));
    const sessionFile = join(root, 'resume.jsonl');
    await writeFile(sessionFile, checkpoint.map((entry) => JSON.stringify(entry)).join('\n') + '\n');
    const resumed = SessionManager.open(sessionFile, root);
    if (decision === 'removed') policy.tools = policy.tools.filter((tool) => tool.name !== 'write_project_memory');
    if (decision === 'changed-schema') policy.tools.find((tool) => tool.name === 'write_project_memory').parameters = { type: 'object', properties: { currentGrant: { type: 'string' } }, required: ['currentGrant'], additionalProperties: false };
    const result = await runPi({ ...common, sessionManager: resumed, tools: tools(restoredWorkspace), optionsTool: async (invocation) => {
      hostCalls.push(invocation.name);
      return decision === 'approve' ? { Right: 'Approved and saved once.' } : { Left: 'The action review was rejected.' };
    } });
    assert.equal(fileEdits, 1, 'Resume repeated an already completed workspace edit');
    assert.equal(await readFile(join(restoredWorkspace, 'edited.txt'), 'utf8'), 'one edit\n');
    assert.deepEqual(hostCalls, ['write_project_memory', ...(['approve', 'reject'].includes(decision) ? ['write_project_memory'] : [])]);
    assert.equal(modelCalls, 3, 'Resume repeated a completed model response');
    assert.deepEqual(result, { summary: decision === 'approve' ? 'The earlier edit survived.' : 'The host action was refused.' });
  } finally { await rm(root, { recursive: true, force: true }); }
});

// 2026-11-26: 85 fix runs in two days were killed by the job timeout mid-work and lost their findings.
test('a run near its deadline is told to submit before it is killed', { timeout: 10000 }, async () => {
  const root = await mkdtemp(join(tmpdir(), 'impact-pi-deadline-'));
  const runtime = await ModelRuntime.create({ authPath: join(root, 'auth.json'), modelsPath: null, refreshOnCreate: false });
  const prompts = [];
  runtime.registerProvider('anthropic', {
    api: 'openai-completions', apiKey: 'fixture-key', baseUrl: 'http://127.0.0.1',
    models: [{ id: 'fixture', name: 'Fixture', reasoning: false, input: ['text'], cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 }, contextWindow: 16384, maxTokens: 1024 }],
    streamSimple(model, context) {
      prompts.push(context.messages.filter((message) => message.role === 'user').map((message) => typeof message.content === 'string' ? message.content : message.content.map((part) => part.text).join('')).join('\n'));
      const step = prompts.length;
      const content = step === 1 ? [{ type: 'toolCall', id: 'work', name: 'work', arguments: {} }] : step === 2 ? [{ type: 'toolCall', id: 'submit', name: 'submit_fix', arguments: { tag: 'Unfixed' } }] : [{ type: 'text', text: 'Done.' }];
      const message = { role: 'assistant', content, api: 'openai-completions', provider: model.provider, model: model.id, timestamp: Date.now(), stopReason: content[0].type === 'text' ? 'stop' : 'toolUse', usage: { input: 1, output: 1, cacheRead: 0, cacheWrite: 0, totalTokens: 2, cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, total: 0 } } };
      const stream = new AssistantMessageEventStream();
      queueMicrotask(() => { stream.push({ type: 'start', partial: message }); stream.push({ type: 'done', reason: message.stopReason, message }); });
      return stream;
    },
  });
  await mkdir(join(root, 'skills'));
  const work = { name: 'work', label: 'work', description: 'Slow work', parameters: { type: 'object', properties: {} }, execute: async () => { await new Promise((done) => setTimeout(done, 300)); return { content: [{ type: 'text', text: 'worked' }], details: {} }; } };
  const policy = { instructions: 'Fix it.', builtins: [], tools: [{ name: 'submit_fix', description: 'Submit', parameters: { type: 'object', properties: { tag: { type: 'string' } }, required: ['tag'], additionalProperties: false } }] };
  await runPi({ preparedCheckout: { policy, repositorySkills: root }, request: { provider: 'anthropic', model: 'fixture', prompt: 'Fix the issue.', thinkingLevel: 'off' }, modelRuntime: runtime, attemptId: '00000000-0000-0000-0000-000000000001', workflow: { name: 'submit_fix', prepare: async (draft) => ({ Right: draft }) }, skillsDir: join(root, 'skills'), root, onEvent: () => {}, tools: [work], warnAt: Date.now() + 100 });
  assert.ok(!prompts[0].includes('Time is almost up'), 'no warning before the deadline');
  assert.ok(prompts[1].includes('Time is almost up') && prompts[1].includes('submit_fix'), 'the next model call carries the warning');
});

for (const capture of [undefined, 'SPAN_ONLY']) test(`Pi traces follow the OTel GenAI conventions, priced by Pi and grouped by the session file; content capture ${capture ?? 'unset'}`, { timeout: 10000 }, async () => {
  const root = await mkdtemp(join(tmpdir(), 'impact-pi-otel-'));
  const spans = [];
  const server = createServer((request, response) => {
    let body = '';
    request.on('data', (chunk) => body += chunk).on('end', () => {
      if (request.url === '/v1/traces') for (const { resource, scopeSpans } of JSON.parse(body).resourceSpans) for (const { spans: batch } of scopeSpans) for (const span of batch) {
        const values = (attributes) => Object.fromEntries(attributes.map(({ key, value }) => [key, Object.values(value)[0]]));
        spans.push({ name: span.name, error: span.status.code === 2, service: values(resource.attributes)['service.name'], ...values(span.attributes) });
      }
      response.end('{}');
    });
  });
  await new Promise((listening) => server.listen(0, '127.0.0.1', listening));
  const exporter = { OTEL_EXPORTER_OTLP_ENDPOINT: `http://127.0.0.1:${server.address().port}`, OTEL_EXPORTER_OTLP_PROTOCOL: 'http/json', OTEL_SERVICE_NAME: 'pi-review', OTEL_LOGS_EXPORTER: 'none', ...capture && { OTEL_INSTRUMENTATION_GENAI_CAPTURE_CONTENT: capture } };
  Object.assign(process.env, exporter);
  try {
    const runtime = await ModelRuntime.create({ authPath: join(root, 'auth.json'), modelsPath: null, refreshOnCreate: false });
    let calls = 0;
    runtime.registerProvider('anthropic', {
      api: 'openai-completions', apiKey: 'fixture-key', baseUrl: 'http://127.0.0.1',
      models: [{ id: 'fixture', name: 'Fixture', reasoning: false, input: ['text'], cost: { input: 3, output: 15, cacheRead: 0.3, cacheWrite: 3.75 }, contextWindow: 16384, maxTokens: 1024 }],
      streamSimple(model) {
        const content = calls++ === 0 ? [{ type: 'toolCall', id: 'submit', name: 'submit_review', arguments: { summary: 'Reviewed.' } }] : [{ type: 'text', text: 'Review finished.' }];
        const message = { role: 'assistant', content, api: 'openai-completions', provider: model.provider, model: model.id, timestamp: Date.now(), stopReason: content[0].type === 'text' ? 'stop' : 'toolUse', usage: { input: 10, output: 5, cacheRead: 1000, cacheWrite: 50, totalTokens: 1065, cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0, total: 0.0123 } } };
        const stream = new AssistantMessageEventStream();
        queueMicrotask(() => { stream.push({ type: 'start', partial: message }); stream.push({ type: 'done', reason: message.stopReason, message }); });
        return stream;
      },
    });
    await mkdir(join(root, 'skills'));
    const policy = { instructions: 'Submit a review.', builtins: [], tools: [{ name: 'submit_review', description: 'Submit', parameters: { type: 'object', properties: { summary: { type: 'string' } }, required: ['summary'], additionalProperties: false } }] };
    await runPi({ preparedCheckout: { policy, repositorySkills: root }, request: { provider: 'anthropic', model: 'fixture', prompt: 'Secret customer source.', thinkingLevel: 'off' }, modelRuntime: runtime, attemptId: '00000000-0000-0000-0000-000000000001', workflow: { name: 'submit_review', prepare: async (draft) => ({ Right: draft }) }, skillsDir: join(root, 'skills'), root, onEvent: () => {}, tools: [], sessionManager: SessionManager.open(join(root, 'routine-run.jsonl'), root) });
    const chats = spans.filter((span) => span['gen_ai.operation.name'] === 'chat');
    assert.deepEqual(spans.map((span) => span.name).filter((name) => !name.startsWith('pi.')).sort(), ['chat fixture', 'chat fixture', 'execute_tool submit_review', 'invoke_agent pi']);
    assert.ok(spans.every((span) => span.service === 'pi-review' && span['gen_ai.conversation.id'] === 'routine-run' && !span.error));
    assert.deepEqual(chats.map((span) => [span['gen_ai.provider.name'], span['gen_ai.request.model'], span['gen_ai.usage.input_tokens'], span['gen_ai.usage.cache_read_input_tokens'], span['pi.cost.usd']]), [['anthropic', 'fixture', 10, 1000, 0.0123], ['anthropic', 'fixture', 10, 1000, 0.0123]]);
    assert.equal(JSON.stringify(spans).includes('Secret customer source'), Boolean(capture), 'Prompt content is exported exactly when capture is on');
  } finally {
    for (const name of [...Object.keys(exporter), 'PI_OTEL_SPAN_NAMING', 'PI_OTEL_CAPTURE_CONTENT']) delete process.env[name];
    server.close();
    await rm(root, { recursive: true, force: true });
  }
});

test('config documents survive a failing upstream: retried, then the last good copy; nothing else is touched', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'egress-')), upstream = [], fetched = [];
  const hook = documentCache(dir, (request) => new URL(request.url).hostname === 'www.stackage.org', { limit: 16, retries: [0, 0],
    fetcher: async (url, init) => { fetched.push([url, init.redirect]); return upstream.shift() ?? new Response('', { status: 502 }); } });
  const get = (url, method = 'GET') => new Request(url, { method });
  const config = 'https://www.stackage.org/nightly/cabal.config';
  upstream.push(new Response('', { status: 503 }), new Response('constraints: a', { headers: { 'content-type': 'text/plain', 'content-encoding': 'gzip' } }));
  const retried = await hook(get(config));
  assert.deepEqual([retried.status, retried.headers.get('content-encoding'), await retried.text()], [200, null, 'constraints: a']);
  assert.deepEqual(fetched.map(([, redirect]) => redirect), ['manual', 'manual']);
  const stale = await hook(get(config));
  assert.deepEqual([stale.status, stale.headers.get('content-type'), await stale.text()], [200, 'text/plain', 'constraints: a']);
  upstream.push(new Response(null, { status: 302, headers: { location: 'https://elsewhere.example/cabal.config' } }));
  const redirect = await hook(get('https://www.stackage.org/lts/cabal.config'));
  assert.deepEqual([redirect.status, redirect.headers.get('location')], [302, 'https://elsewhere.example/cabal.config']);
  fetched.length = 0;
  for (const request of [get('https://www.stackage.org/ghc.tar.xz'), get('https://evil.example/x.json'), get(config, 'HEAD')]) assert.equal(await hook(request), undefined);
  assert.equal(await hook(get('https://www.stackage.org/never.json')), undefined);
  assert.equal(fetched.length, 3);
  await rm(dir, { recursive: true, force: true });
});

test('only anonymous, publicly cacheable config documents are kept or answered from the last good copy', async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'egress-')), upstream = [];
  t.after(() => rm(dir, { recursive: true, force: true }));
  const hook = documentCache(dir, () => true, { retries: [], fetcher: async () => upstream.shift() ?? new Response('', { status: 502 }) });
  const url = 'https://registry.npmjs.org/pkg/config.json', get = (headers) => new Request(url, { headers });
  for (const name of ['authorization', 'cookie', 'proxy-authorization', 'private-token', 'x-api-key']) {
    upstream.push(new Response('private'));
    assert.equal(await hook(get({ [name]: 'x' })), undefined, name);
    assert.equal(upstream.splice(0).length, 1, `${name}: the proxy streams it`);
  }
  for (const control of ['private, max-age=60', 'No-Store']) {
    upstream.push(new Response('private', { headers: { 'cache-control': control } }));
    assert.equal(await (await hook(get())).text(), 'private');
    assert.equal(await hook(get()), undefined, control);
  }
  upstream.push(new Response('public', { headers: { 'cache-control': 'public, max-age=300', vary: 'Authorization' } }));
  await hook(get());
  assert.equal(await (await hook(get())).text(), 'public');
  assert.equal(await hook(get({ authorization: 'x' })), undefined);
});

test('a document over the limit is left to the proxy after reading no more than the limit', async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'egress-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  let pulled = 0, cancelled = false, fetches = 0;
  const body = new ReadableStream({ pull: (c) => { if (++pulled > 100) c.close(); else c.enqueue(new Uint8Array(8)); }, cancel: () => { cancelled = true; } });
  const hook = documentCache(dir, () => true, { limit: 16, retries: [0], fetcher: async () => { fetches++; return new Response(body); } });
  assert.equal(await hook(new Request('https://conda.anaconda.org/repodata.json')), undefined);
  assert.ok(pulled <= 4, `${pulled} chunks read`);
  assert.deepEqual([cancelled, fetches], [true, 1]);
});

test('the document cache drops its oldest entries beyond a total size, files of an earlier format included', async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'egress-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const block = 4096, body = 'x'.repeat(block - 100);
  const legacy = join(dir, 'legacy');
  await writeFile(legacy, body);
  await utimes(legacy, 1, 1);
  let online = true;
  const hook = documentCache(dir, () => true, { total: 3 * block, retries: [], fetcher: async () => online ? new Response(body) : new Response('', { status: 502 }) });
  const get = (n) => hook(new Request(`https://www.stackage.org/a.json?${n}`));
  for (const n of [1, 2, 3, 4]) {
    await get(n);
    const names = await readdir(dir);
    for (const name of names) if (name !== 'legacy') await utimes(join(dir, name), ...Array(2).fill((await stat(join(dir, name))).mtimeMs / 1000 - 10));
  }
  assert.ok(!existsSync(legacy));
  assert.equal((await readdir(dir)).length, 3);
  online = false;
  assert.deepEqual(await Promise.all([1, 2, 3, 4].map(async (n) => (await (await get(n))?.text())?.length)), [undefined, body.length, body.length, body.length]);
});

test('guests read only the ghcup metadata from raw.githubusercontent.com, on any port', () => {
  const allowed = (url, method = 'GET') => readOnly(new Request(url, { method }));
  for (const port of ['', ':8443']) {
    assert.ok(allowed(`https://raw.githubusercontent.com${port}/haskell/ghcup-metadata/master/ghcup-0.0.9.yaml`));
    assert.ok(!allowed(`https://raw.githubusercontent.com${port}/someone/else/main/file`));
  }
  assert.ok(allowed('https://github.com/a/b.git/git-upload-pack', 'POST'));
  assert.ok(!allowed('https://github.com/a/b.git/git-receive-pack', 'POST'));
});

const prepare = root => exec('bash', [fileURLToPath(new URL('./prepare.sh', import.meta.url))], {
  cwd: root, env: { HOME: root, PATH: `${root}:/usr/bin:/bin` },
});

test('a fresh checkout restores only unchanged source times and portable ignored output', async t => {
  const root = await mkdtemp(join(tmpdir(), 'portable-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  const script = join(root, 'prepare.sh'), target = join(root, 'proof-build/target');
  await writeFile(script, await readFile(new URL('./prepare.sh', import.meta.url)));
  await mkdir(join(root, 'proof-cache'));
  await mkdir(target, {recursive: true});
  for (const rev of [1, 2]) {
    const cwd = join(root, String(rev));
    await exec('git', ['init', '-q', cwd]);
    const file = join(cwd, 'unchanged.rs'), changed = join(cwd, 'src/lib.rs');
    await mkdir(join(cwd, 'src'));
    await writeFile(join(cwd, '.gitignore'), '/target/\n');
    await writeFile(join(cwd, 'Cargo.toml'), '[package]\nname="example"\nversion="1.0.0"\n');
    await writeFile(file, 'pub fn test() {}\n');
    await writeFile(changed, `pub const REV: i32 = ${rev};\n`);
    for (const path of [file, changed]) await utimes(path, rev, rev);
    await exec('git', ['add', '.'], { cwd });
    const prepareHere = (...args) => exec('bash', [script, ...args], { cwd, env: { HOME: root, PATH: '/usr/bin:/bin' } });
    await prepareHere('--head');
    if (rev === 2) {
      await writeFile(join(root, 'proof-cache/failed'), '');
      await prepareHere();
      await assert.rejects(prepareHere('--head'), { code: 75 });
    }
    assert.equal((await stat(file)).mtimeMs, 1000);
    assert.equal((await stat(changed)).mtimeMs, 1000 * rev);
    assert.equal(await readlink(join(cwd, 'target')), target);
    assert.equal((await exec('git', ['ls-files', '--others', '--exclude-standard', 'target'], {cwd})).stdout, '');
  }
});

test('prepare warms nested services with their own manifests and skips vendored projects', async t => {
  const root = await mkdtemp(join(tmpdir(), 'prepare-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  for (const name of ['uv', 'cargo', 'go', 'npm', 'bundle', 'mvn']) {
    await writeFile(join(root, name), '#!/bin/sh\necho "${PWD##*/} $@" >> "$HOME/calls"\n', { mode: 0o755 });
  }
  for (const [service, files] of Object.entries({
    'apps/web': ['package.json', 'package-lock.json'], 'services/api': ['uv.lock', 'pyproject.toml'],
    'apps/billing': ['Gemfile', 'Gemfile.lock'], 'services/orders': ['pom.xml'],
    'services/jobs': ['go.mod'], 'tools/client': ['Cargo.toml', 'Cargo.lock'], 'vendor/dependency': ['go.mod'],
  })) {
    await mkdir(join(root, service), { recursive: true });
    for (const file of files) await writeFile(join(root, service, file), '{}');
  }
  await writeFile(join(root, 'services/orders/mvnw'), '#!/bin/sh\necho "wrapper $@" >> "$HOME/calls"\n', { mode: 0o755 });
  // A service the manifests name is installed into the checkpoint; one they do not is not.
  await writeFile(join(root, 'docker-compose.yml'), 'services:\n  db:\n    image: postgres:16\n  analytics:\n    image: ghcr.io/monoscope-tech/timefusion:latest\n');
  await writeFile(join(root, 'proof-service'), '#!/bin/sh\necho "$@" >> "$HOME/installed"\n', { mode: 0o755 });
  await prepare(root);
  assert.deepEqual((await readFile(join(root, 'calls'), 'utf8')).trim().split('\n').sort(), [
    'api sync --locked --all-extras', 'billing install', 'client test --no-run --locked', "jobs test -run ^$ ./...",
    'web ci --no-audit --no-fund', 'wrapper -q -B test-compile',
  ]);
  const postgres = existsSync('/opt/proof-kit/seed.sh') ? 'warm' : 'bin';
  assert.equal(await readFile(join(root, 'installed'), 'utf8'), `${postgres} postgres\nbin timefusion\n`);
});

test('prepare warms nextest metadata and tests with the locked runner when configured', async t => {
  const root = await mkdtemp(join(tmpdir(), 'prepare-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  await mkdir(join(root, '.config'));
  for (const file of ['Cargo.toml', 'Cargo.lock', '.config/nextest.toml']) await writeFile(join(root, file), '');
  const cargo = join(root, 'cargo');
  await writeFile(cargo, '#!/bin/sh\necho "$@" >> "$HOME/calls"\n', { mode: 0o755 });
  await symlink(cargo, join(root, 'cargo-nextest'));
  await prepare(root);
  await rm(join(root, 'cargo-nextest'));
  await prepare(root);
  assert.equal(await readFile(join(root, 'calls'), 'utf8'), 'nextest run --no-run --locked\ntest --no-run --locked\n');
});

test('prepare reuses an unchanged npm install but rebuilds the app and invalidates a changed lock', async t => {
  const root = await mkdtemp(join(tmpdir(), 'prepare-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  await symlink(process.execPath, join(root, 'node'));
  await writeFile(join(root, 'package.json'), JSON.stringify({ scripts: { build: 'vite build' } }));
  const lock = join(root, 'package-lock.json');
  await writeFile(lock, '{"lockfileVersion":3,"packages":{}}');
  await writeFile(join(root, 'npm'), `#!/bin/sh
case "$1" in
  ci) mkdir -p node_modules; cp package-lock.json node_modules/.package-lock.json; [ ! -f fail ] || { echo failed >> calls; exit 1; } ;;
  run) [ "$npm_config_prefer_offline" = true ] || { echo refetch >> calls; exit 1; } ;;
  *) exit 0 ;;
esac
echo "$1" >> calls
`, { mode: 0o755 });
  await prepare(root);
  await prepare(root);
  await writeFile(lock, '{"lockfileVersion":3,"packages":{"node_modules/pkg":{"version":"1.0.0"}}}');
  await writeFile(join(root, 'fail'), '');
  await prepare(root);
  await rm(join(root, 'fail'));
  await prepare(root);
  await writeFile(join(root, 'package.json'), JSON.stringify({ scripts: { prepare: 'generate' } }));
  await prepare(root);
  await prepare(root);
  assert.deepEqual((await readFile(join(root, 'calls'), 'utf8')).trim().split('\n'),
    ['ci', 'run', 'run', 'failed', 'run', 'ci', 'run', 'ci', 'ci']);
});

test('prepare reuses a complete Cabal plan only after a successful update for the same fixed index', async t => {
  const root = await mkdtemp(join(tmpdir(), 'prepare-'));
  t.after(() => rm(root, { recursive: true, force: true }));
  await exec('git', ['init', '-q'], { cwd: root });
  await writeFile(join(root, '.gitignore'), 'cabal.project.local\n');
  await writeFile(join(root, 'cabal.project'), 'packages: .\n');
  await writeFile(join(root, 'cabal'), `#!/bin/sh
case "$*" in
  *--dry-run*) [ ! -f missing ] || { test -s missing && cat missing; } ;;
  *) echo "$@" >> calls; [ "$1" != update ] || [ ! -f offline ] ;;
esac
`, { mode: 0o755 });
  await prepare(root);
  await prepare(root);
  await writeFile(join(root, 'cabal.project.local'), 'jobs: 1\n');
  await prepare(root);
  assert.equal(await readFile(join(root, 'cabal.project.local'), 'utf8'), 'jobs: 1\n');
  await writeFile(join(root, 'missing'), '');
  await prepare(root);
  await writeFile(join(root, 'missing'), ' - wai (requires download & build)');
  await prepare(root);
  await rm(join(root, 'missing'));
  await writeFile(join(root, 'cabal.project.freeze'), 'index-state: 2026-12-19T00:00:00Z\n');
  await prepare(root);
  await prepare(root);
  await writeFile(join(root, 'cabal.project.freeze'), 'index-state: hackage.haskell.org 2026-12-20T00:00:00Z\n');
  await writeFile(join(root, 'offline'), '');
  await prepare(root);
  await rm(join(root, 'offline'));
  await prepare(root);
  await prepare(root);
  await writeFile(join(root, 'missing'), ' - text (requires download & build)');
  await prepare(root);
  await rm(join(root, 'missing'));
  await writeFile(join(root, 'cabal.project.freeze'), 'index-state: HEAD\n');
  await prepare(root);
  await prepare(root);
  const build = 'build all --enable-tests --ghc-options=-O0';
  assert.deepEqual((await readFile(join(root, 'calls'), 'utf8')).trim().split('\n'),
    ['build all', 'build all', build, 'update', build, 'update', build, 'update', build, build,
      'update', build, 'update', build, build, 'update', build, 'update', build, 'update', build]);
  await rm(join(root, 'cabal.project.freeze'));
  await rm(join(root, 'calls'));
  for (const snapshot of ['nightly-2026-06-01', 'lts-24.1', 'nightly']) {
    await writeFile(join(root, 'cabal.project'), `import: https://www.stackage.org/${snapshot}/cabal.config\n`);
    await prepare(root);
    await prepare(root);
  }
  assert.deepEqual((await readFile(join(root, 'calls'), 'utf8')).trim().split('\n'),
    ['update', build, build, 'update', build, build, 'update', build, 'update', build]);
});
