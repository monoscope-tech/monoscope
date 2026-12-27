#!/usr/bin/env node
// Exercise release decisions with a local Git remote and a fake image registry.
import assert from 'node:assert/strict';
import { execFileSync, spawnSync } from 'node:child_process';
import { afterEach, beforeEach, test } from 'node:test';
import { mkdtempSync, mkdirSync, copyFileSync, writeFileSync, readFileSync, existsSync, readdirSync, rmSync, statSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const script = fileURLToPath(new URL('release.sh', import.meta.url));
const read = path => readFileSync(fileURLToPath(new URL(`../../${path}`, import.meta.url)), 'utf8');
const digest = `sha256:${'c'.repeat(64)}`;
const image = 'ghcr.io/monoscope-tech/monoscope';
const masterSigner = 'https://github.com/monoscope-tech/monoscope/.github/workflows/production-image.yml@refs/heads/master';
const depsSigner = masterSigner.replace('production-image', 'deps-image');
// What a keyless certificate also carries: the CALLER's repository and ref, whatever reusable workflow signed.
const claims = (ref = 'refs/heads/master') => ['repo=monoscope-tech/monoscope', `ref=${ref}`];
const signKeyless = (d, signer = depsSigner) => {
  const state = existsSync(env.REGISTRY) ? registry() : {};
  (state.signatures ??= {})[d] = [[`keyless:${signer}`, ...claims()]];
  writeFileSync(env.REGISTRY, JSON.stringify(state));
};
let root, repo, env, sha;
const git = (...args) => execFileSync('git', args, { cwd: repo, encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] }).trim();
const calls = () => existsSync(join(root, 'calls')) ? readFileSync(join(root, 'calls'), 'utf8').trim().split('\n').map(JSON.parse) : [];
const builds = () => calls().filter(args => args[0] === 'buildx' && args[1] === 'build');
const imageBuilds = () => builds().filter(args => !args.includes('compile-cache-out'));
const registry = () => JSON.parse(readFileSync(env.REGISTRY, 'utf8'));
const release = (args, success = true, overrides = {}) => {
  const result = spawnSync('bash', [script, ...args], { cwd: repo, env: { ...env, ...overrides }, encoding: 'utf8' });
  assert.ifError(result.error);
  if (success) assert.equal(result.status, 0, result.stderr);
  else assert.notEqual(result.status, 0, result.stdout);
  return result;
};

beforeEach(() => {
  root = mkdtempSync(join(tmpdir(), 'monoscope-release-'));
  repo = join(root, 'repo');
  mkdirSync(join(repo, 'scripts/ci'), { recursive: true });
  copyFileSync(script, join(repo, 'scripts/ci/release.sh'));
  env = { ...process.env, REGISTRY: join(root, 'registry.json'), CALLS: join(root, 'calls'), CI_ROOT: repo, GITHUB_OUTPUT: join(root, 'outputs'), DOCKER_CONTEXT: 'orbstack', MONOSCOPE_BUILDER: 'monoscope-local-amd64', GITHUB_ACTIONS: '', GITHUB_REF: '', BUILD_HOST: '', MONOSCOPE_DEPS_IMAGE: '', COSIGN_KEY: join(root, 'cosign.key') };
  git('init', '-q');
  git('config', 'user.email', 'test@example.com');
  git('config', 'user.name', 'test');
  writeFileSync(join(repo, 'source'), 'original');
  writeFileSync(join(repo, 'scripts/ci/cosign.pub'), 'public key');
  writeFileSync(env.COSIGN_KEY, 'private key');
  git('add', '.');
  git('commit', '-qm', 'first');
  sha = git('rev-parse', 'HEAD');
  git('init', '--bare', '-q', join(root, 'remote'));
  git('remote', 'add', 'origin', join(root, 'remote'));
  git('push', '-q', 'origin', 'HEAD:master');
  const bin = join(root, 'bin');
  mkdirSync(bin);
  writeFileSync(join(bin, 'uname'), '#!/bin/sh\nif [ "$1" = -s ]; then printf "%s\\n" "${TEST_PLATFORM:-Darwin}"; else exec /usr/bin/uname "$@"; fi\n', { mode: 0o755 });
  writeFileSync(join(bin, 'ssh'), '#!/bin/sh\nprintf attempted > "$CALLS-ssh"\nexit 99\n', { mode: 0o755 });
  writeFileSync(join(bin, 'docker'), `#!/usr/bin/env node
const fs = require('node:fs');
const args = process.argv.slice(2);
fs.appendFileSync(process.env.CALLS, JSON.stringify(args) + '\\n');
const path = process.env.REGISTRY;
const state = fs.existsSync(path) ? JSON.parse(fs.readFileSync(path, 'utf8')) : {};
const is = (...prefix) => prefix.every((arg, i) => args[i] === arg);
if (is('context', 'inspect', 'orbstack')) console.log(process.env.TEST_DOCKER_ENDPOINT ?? 'unix:///Users/test/.orbstack/run/docker.sock');
else if (is('buildx', 'inspect')) {
  const name = args[2] === '--bootstrap' ? args[3] : args[2];
  const created = fs.existsSync(process.env.CALLS + '-builder');
  if (name !== 'monoscope-local-amd64' || (process.env.TEST_BUILDER_MISSING || fs.existsSync(process.env.CALLS + '-removed')) && !created) process.exit(1);
  console.log('Name: monoscope-local-amd64');
  console.log('Driver: docker-container');
  for (const endpoint of (process.env.TEST_BUILDER_ENDPOINT ?? 'orbstack').split(',')) console.log('Endpoint: ' + endpoint);
  // scripts/ci/buildkitd.toml's cache-mount rule, as buildx prints it.
  if (created ? fs.readFileSync(process.env.CALLS + '-builder', 'utf8').includes('--buildkitd-config') : !process.env.TEST_BUILDER_DEFAULT_GC) console.log(' Filters:        type==exec.cachemount');
}
else if (is('buildx', 'create')) fs.writeFileSync(process.env.CALLS + '-builder', args.join(' '));
else if (is('buildx', 'rm')) fs.writeFileSync(process.env.CALLS + '-removed', '');
else if (is('manifest', 'inspect')) process.exit(args[2] in state ? 0 : 1);
else if (is('buildx', 'imagetools', 'inspect')) {
  const ref = args[3];
  const digest = ref.includes('@sha256:') ? ref.split('@')[1] : ref === 'ghcr.io/monoscope-tech/monoscope-deps:latest' ? state.deps ?? 'sha256:' + 'a'.repeat(64)
    : ref === 'debian:12-slim' ? 'sha256:' + 'b'.repeat(64) : state[ref];
  if (!digest) {
    if (process.env.FAIL_LOOKUP) console.error('registry unavailable');
    process.exit(1);
  }
  const format = args[args.indexOf('--format') + 1];
  console.log(format === '{{.Manifest.Digest}}' ? digest : JSON.stringify(format === '{{json .Image}}' ? state.config : { digest }));
} else if (is('buildx', 'build')) {
  fs.writeFileSync(process.env.CALLS + '-context.tar', fs.readFileSync(0));
  if (process.env.FAIL_BUILD) process.exit(2);
  const cache = args.includes('compile-cache-out');
  if (cache && process.env.FAIL_CACHE) process.exit(3);
  const digest = 'sha256:' + (cache ? 'f' : 'c').repeat(64);
  args.forEach((arg, i) => { if (arg === '-t') state[args[i + 1]] = digest; });
  const labels = Object.fromEntries(args.flatMap((arg, i) => arg === '--label' ? [args[i + 1].split('=')] : []));
  if (!cache) state.config = { os: 'linux', architecture: 'amd64', config: { Labels: labels } };
  fs.writeFileSync(path, JSON.stringify(state));
  if (args.includes('--metadata-file')) fs.writeFileSync(args[args.indexOf('--metadata-file') + 1], JSON.stringify({ 'containerimage.digest': digest }));
} else if (is('buildx', 'imagetools', 'create')) {
  // More than one source makes an index over those digests.
  const opt = flag => args.flatMap((arg, i) => arg === flag ? [args[i + 1]] : []);
  const sources = args.slice(3).filter((arg, i, xs) => !arg.startsWith('-') && !xs[i - 1]?.startsWith('-'));
  const digest = sources.length === 1 ? sources[0].split('@')[1] : 'sha256:' + require('node:crypto').createHash('sha256').update(sources.join()).digest('hex');
  if (sources.length > 1) (state.indexes ??= {})[digest] = sources;
  for (const tag of opt('-t')) state[tag] = digest;
  fs.writeFileSync(path, JSON.stringify(state));
  for (const file of opt('--metadata-file')) fs.writeFileSync(file, JSON.stringify({ 'containerimage.descriptor': { digest } }));
} else if (args[0] === 'compose') fs.appendFileSync(process.env.CALLS + '-compose', (process.env.MONOSCOPE_CI_DEPS_IMAGE ?? '') + '\\n');
else if (!is('volume', 'create')) process.exit(1);
`, { mode: 0o755 });
  // Signatures live in the fake registry, keyed by digest, as [signer, ...annotations]. The signer is the
  // key, or keylessly the job's OIDC identity (TEST_OIDC_IDENTITY, else master's production-image
  // workflow); verify matches the requested signer and every requested annotation.
  writeFileSync(join(bin, 'cosign'), `#!/usr/bin/env node
const fs = require('node:fs');
const [command, ...args] = process.argv.slice(2);
const state = fs.existsSync(process.env.REGISTRY) ? JSON.parse(fs.readFileSync(process.env.REGISTRY, 'utf8')) : {};
const opt = name => args.includes(name) ? args[args.indexOf(name) + 1] : undefined, key = opt('--key');
// A blob bundle carries the keyless signer and the blob's hash.
if (command.endsWith('-blob')) {
  const hash = require('node:crypto').createHash('sha256').update(fs.readFileSync(args.at(-1))).digest('hex');
  if (command === 'sign-blob') fs.writeFileSync(opt('--bundle'), JSON.stringify({ signer: process.env.ACTIONS_ID_TOKEN_REQUEST_URL && process.env.TEST_OIDC_IDENTITY, sha: process.env.TEST_OIDC_SHA, hash }));
  else {
    const bundle = JSON.parse(fs.readFileSync(opt('--bundle'), 'utf8'));
    if (opt('--certificate-oidc-issuer') !== 'https://token.actions.githubusercontent.com' || bundle.signer !== opt('--certificate-identity') || (opt('--certificate-github-workflow-sha') ?? bundle.sha) !== bundle.sha || bundle.hash !== hash) process.exit(1);
  }
  process.exit(0);
}
const digest = args.at(-1).split('@')[1], annotations = args.flatMap((arg, i) => arg === '-a' ? [args[i + 1]] : []);
const signer = key ? fs.existsSync(key) && 'key'
  : command === 'sign' ? process.env.ACTIONS_ID_TOKEN_REQUEST_URL && 'keyless:' + (process.env.TEST_OIDC_IDENTITY ?? '${masterSigner}')
  : opt('--certificate-oidc-issuer') === 'https://token.actions.githubusercontent.com' && 'keyless:' + opt('--certificate-identity');
if (!key && command === 'sign') annotations.push('repo=monoscope-tech/monoscope', 'ref=' + (process.env.TEST_OIDC_REF ?? 'refs/heads/master'));
for (const [flag, claim] of [['--certificate-github-workflow-repository', 'repo'], ['--certificate-github-workflow-ref', 'ref']]) if (opt(flag)) annotations.push(claim + '=' + opt(flag));
if (!digest || !signer) process.exit(2);
const signatures = (state.signatures ??= {})[digest] ??= [];
if (command === 'sign') signatures.push([signer, ...annotations]), fs.writeFileSync(process.env.REGISTRY, JSON.stringify(state));
else if (!signatures.some(([by, ...signed]) => by === signer && annotations.every(a => signed.includes(a)))) { console.error('no matching signatures'); process.exit(1); }
`, { mode: 0o755 });
  env.PATH = `${bin}:${env.PATH}`;
  signKeyless(`sha256:${'a'.repeat(64)}`);
});
afterEach(() => rmSync(root, { recursive: true, force: true }));

test('e2e prepares missing or stale frontend assets before starting the server', () => {
  const ci = join(repo, 'scripts/ci/ci.sh');
  copyFileSync(join(dirname(script), 'ci.sh'), ci);
  mkdirSync(join(repo, 'web-components'));
  writeFileSync(join(root, 'bin/npm'), '#!/bin/sh\nexit 0\n', { mode: 0o755 });
  writeFileSync(join(root, 'bin/npx'), `#!/usr/bin/env node
const fs = require('node:fs');
if (process.argv[2] === 'tailwindcss') fs.writeFileSync(process.argv[process.argv.indexOf('-o') + 1], 'current CSS');
if (process.argv[2] === 'vite') fs.writeFileSync('../static/public/assets/web-components/dist/manifest.json', '{}');
`, { mode: 0o755 });
  writeFileSync(join(repo, 'scripts/e2e.sh'), '#!/bin/sh\n[ "$(cat static/public/assets/css/tailwind.min.css 2>/dev/null)" = "current CSS" ] && [ "$(cat static/public/assets/web-components/dist/manifest.json 2>/dev/null)" = "{}" ] || { echo "e2e received missing or stale frontend assets" >&2; exit 73; }\n', { mode: 0o755 });
  for (const stale of [false, true]) {
    if (stale) {
      writeFileSync(join(repo, 'static/public/assets/css/tailwind.min.css'), 'old CSS');
      writeFileSync(join(repo, 'static/public/assets/web-components/dist/manifest.json'), 'old manifest');
    }
    const result = spawnSync('bash', [ci, 'body', 'e2e'], {
      cwd: repo, env: { ...env, E2E_SERVER_BIN: 'true', CI_BROWSER_PREPARED: 'true', CI_FRONTEND_PREPARED: '' }, encoding: 'utf8',
    });
    assert.ifError(result.error);
    assert.equal(result.status, 0, result.stdout + result.stderr);
  }
});

test('installer recognizes an installed release without downloading it again', () => {
  const installed = join(root, 'installed');
  mkdirSync(installed);
  writeFileSync(join(root, 'bin/curl'), '#!/bin/sh\nexit 99\n', { mode: 0o755 });
  for (const version of ['0.6.31', 'v0.6.31']) {
    writeFileSync(join(installed, 'monoscope'), `#!/bin/sh\necho 'monoscope ${version}'\n`, { mode: 0o755 });
    const result = spawnSync('sh', [fileURLToPath(new URL('../install.sh', import.meta.url)), 'v0.6.31'], {
      env: { ...env, MONOSCOPE_INSTALL_DIR: installed }, encoding: 'utf8',
    });
    assert.equal(result.status, 0, result.stdout + result.stderr);
    assert.match(result.stdout, /already installed and up to date/);
  }
});

// The run steps of a workflow job, in order, as bash; each step starts in the checkout, as on a runner.
const jobRuns = (path, job) => {
  const yaml = read(path);
  const body = yaml.slice(yaml.indexOf(`\n  ${job}:\n`) + 1).split(/\n  (?=\S)/)[0];
  return [...body.matchAll(/^( +)run: (?:\|\n((?:\1  .*\n|\n)+)|(.+))/gm)].map(([, , block, line]) => `(\n${line ?? block}\n)`).join('\n');
};
const cliSigner = tag => masterSigner.replace('production-image.yml@refs/heads/master', `cli-release.yml@refs/tags/${tag}`);

// cliReleaseAnyTag_unsignedCurlSh: any v* tag, on any commit, published (or --clobber replaced) the CLI that
// install.sh installs, checked only against a checksum the same release serves.
test('CLI releases publish only master commits, never replace assets, and sign their checksums', () => {
  const artifacts = join(repo, 'artifacts');
  mkdirSync(artifacts);
  writeFileSync(join(artifacts, 'monoscope-linux-x86_64.tar.gz'), 'cli');
  writeFileSync(join(root, 'bin/gh'), '#!/bin/sh\nprintf "%s\\n" "$*" >> "$CALLS-gh"\n', { mode: 0o755 });
  // An annotated tag's push names the tag object.
  const publish = () => spawnSync('bash', ['-euo', 'pipefail', '-c', jobRuns('.github/workflows/cli-release.yml', 'release')], { cwd: repo, encoding: 'utf8',
    env: { ...env, GITHUB_ACTIONS: 'true', GITHUB_SHA: (git('tag', '-fam', 'release', 'v1.2.3'), git('rev-parse', 'v1.2.3')), GITHUB_REF_NAME: 'v1.2.3', ACTIONS_ID_TOKEN_REQUEST_URL: 'https://token.invalid', TEST_OIDC_IDENTITY: cliSigner('v1.2.3') } });
  git('checkout', '-q', '-b', 'unreviewed');
  git('commit', '--allow-empty', '-qm', 'not on master');
  assert.notEqual(publish().status, 0);
  assert.ok(!existsSync(`${env.CALLS}-gh`));
  git('checkout', '-q', '--detach', sha);
  const result = publish();
  assert.equal(result.status, 0, result.stderr);
  const [create] = readFileSync(`${env.CALLS}-gh`, 'utf8').trim().split('\n');
  assert.match(create, /^release create v1\.2\.3 /);
  assert.doesNotMatch(create, /clobber|upload/);
  for (const asset of ['monoscope-linux-x86_64.tar.gz', 'checksums.txt', 'checksums.txt.sigstore.json']) assert.ok(create.split(' ').map(arg => arg.replace(/^\.\//, '')).includes(asset), asset);
  assert.equal(JSON.parse(readFileSync(join(artifacts, 'checksums.txt.sigstore.json'), 'utf8')).signer, cliSigner('v1.2.3'));
});

test('the installer refuses a release its workflow did not sign for that tag', () => {
  const assets = join(root, 'assets'), pkg = join(root, 'pkg'), installed = join(root, 'installed');
  mkdirSync(assets);
  mkdirSync(pkg);
  const arch = execFileSync('uname', ['-m'], { encoding: 'utf8' }).trim().replace('aarch64', 'arm64').replace('amd64', 'x86_64');
  const tarball = `monoscope-darwin-${arch}.tar.gz`;
  const releaseAssets = (binary, signer, commit = 'merged') => {
    writeFileSync(join(pkg, 'monoscope'), `#!/bin/sh\necho ${binary}\n`, { mode: 0o755 });
    execFileSync('tar', ['-czf', join(assets, tarball), '-C', pkg, 'monoscope']);
    writeFileSync(join(assets, 'checksums.txt'), `${execFileSync('shasum', ['-a', '256', tarball], { cwd: assets, encoding: 'utf8' })}`);
    if (signer) spawnSync('cosign', ['sign-blob', '--yes', '--bundle', join(assets, 'checksums.txt.sigstore.json'), join(assets, 'checksums.txt')], {
      env: { ...env, ACTIONS_ID_TOKEN_REQUEST_URL: 'https://token.invalid', TEST_OIDC_IDENTITY: signer, TEST_OIDC_SHA: commit } });
  };
  writeFileSync(join(root, 'bin/curl'), `#!/usr/bin/env node
const fs = require('node:fs'), args = process.argv.slice(2), out = args[args.indexOf('-o') + 1];
if (args.at(-1).startsWith('https://api.github.com/')) {
  if (!process.env.TEST_TAG_COMMIT) process.exit(22);
  console.log(args.at(-1).endsWith('/commits/refs/tags/v1.2.3') ? process.env.TEST_TAG_COMMIT : '  "ahead_by": ' + (args.at(-1).endsWith('/compare/refs/heads/master...merged') ? 0 : 10) + ',');
  process.exit(0);
}
const asset = require('node:path').join(process.env.TEST_ASSETS, args.at(-1).split('/').at(-1));
if (!fs.existsSync(asset)) process.exit(22);
fs.copyFileSync(asset, out);
`, { mode: 0o755 });
  const install = (path, commit = 'merged') => spawnSync('sh', [fileURLToPath(new URL('../install.sh', import.meta.url)), 'v1.2.3', '--force'], {
    env: { ...env, PATH: path, MONOSCOPE_INSTALL_DIR: installed, TEST_ASSETS: assets, TEST_TAG_COMMIT: commit }, encoding: 'utf8' });
  const installedBinary = () => existsSync(join(installed, 'monoscope')) && execFileSync(join(installed, 'monoscope'), { encoding: 'utf8' }).trim();
  releaseAssets('signed', cliSigner('v1.2.3'));
  assert.equal(install(env.PATH).status, 0);
  assert.equal(installedBinary(), 'signed');
  // Replaced assets under the old signature, a signature from another tag or workflow, or none at all.
  const refused = (name, commit, message = /[Ss]ignature/) => {
    const result = install(env.PATH, commit);
    assert.notEqual(result.status, 0, name);
    assert.match(result.stderr, message, name);
    assert.equal(installedBinary(), 'signed', name);
  };
  for (const signer of [undefined, cliSigner('v9.9.9'), masterSigner]) {
    releaseAssets('planted', signer);
    refused(String(signer));
  }
  // A commit that is not on master, a signature from another commit than the tag's, or no answer from GitHub.
  releaseAssets('planted', cliSigner('v1.2.3'), 'unmerged');
  refused('unmerged tag', 'unmerged', /on master/);
  refused('moved tag', 'merged');
  refused('no answer', '', /on master/);
  rmSync(join(assets, 'checksums.txt.sigstore.json'));
  refused('no signature');
  // Without cosign the installer still installs on the checksum, and says it could not check the signature.
  rmSync(join(root, 'bin/cosign'));
  releaseAssets('unsigned');
  const result = install(`${root}/bin:${dirname(process.execPath)}:/usr/bin:/bin:/usr/sbin:/sbin`);
  assert.equal(result.status, 0, result.stderr);
  assert.match(result.stdout, /cosign/);
  assert.equal(installedBinary(), 'unsigned');
});

test('squash merge reuses digest without rebuilding or moving latest', () => {
  release(['build']);
  git('commit', '--allow-empty', '-qm', 'squash metadata');
  release(['build']);
  assert.equal(builds().length, 1);
  for (const [flag, value] of [['--builder', 'monoscope-local-amd64'], ['--platform', 'linux/amd64']])
    assert.equal(builds()[0][builds()[0].indexOf(flag) + 1], value);
  assert.ok(!builds().some(args => args.includes(`${image}:latest`)));
  assert.equal(registry()[`${image}:${git('rev-parse', 'HEAD')}`], digest);
});

test('source and toolchain changes both rebuild', () => {
  release(['build']);
  writeFileSync(join(repo, 'source'), 'changed');
  git('add', '.');
  git('commit', '-qm', 'source change');
  release(['build']);
  const deps = `sha256:${'d'.repeat(64)}`;
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), deps }));
  signKeyless(deps);
  release(['build']);
  assert.equal(builds().length, 3);
  assert.ok(builds().at(-1).includes(`DEPS_IMAGE=ghcr.io/monoscope-tech/monoscope-deps@${deps}`));
});

// A newer master commit whose image is promoted to latest; the old sha is then stale.
const newerLatest = () => {
  writeFileSync(join(repo, 'source'), 'newer');
  git('commit', '-qam', 'new master');
  git('push', '-q', 'origin', 'HEAD:master');
  const newer = `sha256:${'d'.repeat(64)}`;
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${image}:tree-${git('rev-parse', 'HEAD^{tree}')}`]: newer, [`${image}:latest`]: newer }));
};

test('latest moves to an older master commit while newer ones wait, never backwards', () => {
  release(['build']);
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${image}:latest`]: `sha256:${'0'.repeat(64)}` }));
  git('commit', '--allow-empty', '-qm', 'same tree');
  writeFileSync(join(repo, 'source'), 'imageless');
  git('commit', '-qam', 'newer, no image yet');
  git('push', '-q', 'origin', 'HEAD:master');
  release(['latest', sha, digest]);
  release(['current-master', sha]);
  assert.equal(registry()[`${image}:latest`], digest);
  newerLatest();
  assert.match(release(['latest', sha, digest], false).stderr, /stale/);
  assert.equal(registry()[`${image}:latest`], `sha256:${'d'.repeat(64)}`);
});

// Regression: 2026-11-26 prod sat ~7h on 7ae8ef9df because every run handed off to a newer push
// before the Mac finished its image, and the Mac never built those newer pushes' images in time.
test('CI builds no image for a commit whose newer master commit already has one', () => {
  writeFileSync(join(repo, 'source'), 'newer');
  git('commit', '-qam', 'newer master');
  git('push', '-q', 'origin', 'HEAD:master');
  const newerTree = git('rev-parse', 'HEAD^{tree}');
  git('checkout', '-q', '--detach', sha);
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${image}:tree-${newerTree}`]: `sha256:${'d'.repeat(64)}` }));
  assert.match(release(['build'], false, { GITHUB_ACTIONS: 'true', GITHUB_REF: 'refs/heads/master' }).stderr, /superseded/);
  assert.equal(builds().length, 0);
});

// Builds restore the last build's objects, and cabal then skips GHC unless a file it tracks changed.
test('every file spliced in at compile time is one cabal tracks', () => {
  const at = path => fileURLToPath(new URL(`../../${path}`, import.meta.url)), tracked = read('monoscope.cabal');
  const files = readdirSync(at('src'), { recursive: true }).filter(f => f.endsWith('.hs')).flatMap(f =>
    [...read(`src/${f}`).matchAll(/(?:embedFile|embedDir) "([^"]+)"|"(static\/[^"]+\.svg)"/g)].map(m => m[1] ?? m[2]))
    .flatMap(f => statSync(at(f)).isDirectory() ? readdirSync(at(f)).map(name => `${f}/${name}`) : [f]).filter(f => !/\.(hs|md)$/.test(f));
  assert.ok(files.some(f => f.endsWith('.svg')) && files.some(f => f.includes('i18n')) && files.some(f => f.includes('dashboards')));
  assert.deepEqual(files.filter(f => !tracked.includes(`\n    ${f}\n`)), []);
});

test('GitHub builds and keylessly signs the image, then reuses it', () => {
  // Master moved on without an image; a shallow checkout could not see the ancestry either way.
  git('commit', '--allow-empty', '-qm', 'newer master');
  git('push', '-q', 'origin', 'HEAD:master');
  git('checkout', '-q', '--detach', sha);
  const gh = { GITHUB_ACTIONS: 'true', GITHUB_REF: 'refs/heads/master', TEST_PLATFORM: 'Linux',
    DOCKER_CONTEXT: 'default', MONOSCOPE_BUILDER: '', COSIGN_KEY: join(root, 'absent.key'), ACTIONS_ID_TOKEN_REQUEST_URL: 'https://token.invalid' };
  release(['build'], true, gh);
  const [build] = builds(), tree = git('rev-parse', 'HEAD^{tree}');
  assert.ok(!build.includes('--builder'));
  // signedBuild_importsRegistryWritableCache: any GH_TOKEN holder, PR code included, can write a registry cache.
  assert.ok(!build.some(arg => arg.startsWith('--cache-') || arg.startsWith('type=registry')), build.join(' '));
  // signedBuild_restoresMasterScopeDistCache: any master-scope job can save a cache key the signed build restores.
  // The same holds for the CLI binaries a release publishes and the signed toolchain both compile with.
  for (const path of ['.github/workflows/production-image.yml', '.github/workflows/cli-release.yml', '.github/workflows/deps-image.yml']) assert.ok(!/actions\/cache|cache-dance|type=gha/.test(read(path)), path);
  assert.match(readFileSync(env.GITHUB_OUTPUT, 'utf8'), new RegExp(`digest=${digest}`));
  assert.deepEqual(registry().signatures[digest], [[`keyless:${masterSigner}`, `io.monoscope.source-tree=${tree}`, ...claims()]]);
  release(['verified', sha]);
  release(['build'], true, gh);
  assert.equal(imageBuilds().length, 1);
});

// The cache is compiled code the server links, and any GH_TOKEN holder can push its tag.
test('image builds reuse the compile cache only when master\'s image workflow signed it', () => {
  const cache = `${image}-compile-cache`, planted = `sha256:${'9'.repeat(64)}`, context = args => args.find(arg => arg.startsWith('compile-cache=')),
    gh = { GITHUB_ACTIONS: 'true', GITHUB_REF: 'refs/heads/master', ACTIONS_ID_TOKEN_REQUEST_URL: 'https://token.invalid' };
  const commit = text => { writeFileSync(join(repo, 'source'), text); git('commit', '-qam', text); git('push', '-q', 'origin', 'HEAD:master'); };
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${cache}:latest`]: planted }));
  release(['build'], true, gh);
  assert.equal(context(imageBuilds()[0]), undefined);
  assert.equal(registry()[`${cache}:latest`], `sha256:${'f'.repeat(64)}`);
  commit('second');
  release(['build'], true, { ...gh, FAIL_CACHE: '1' }); // an unpublished cache does not fail the image
  assert.equal(context(imageBuilds()[1]), `compile-cache=docker-image://${cache}@sha256:${'f'.repeat(64)}`);
  commit('third');
  release(['build']);
  assert.equal(builds().filter(args => args.includes('compile-cache-out')).length, 2, 'only GitHub publishes the cache');
});

test('a pull request\'s image check builds the server and worker stages and publishes nothing', () => {
  release(['check'], true, { GITHUB_ACTIONS: 'true', TEST_PLATFORM: 'Linux', COSIGN_KEY: join(root, 'absent.key') });
  const [build, ...rest] = builds(), option = name => build[build.indexOf(name) + 1];
  assert.equal(rest.length, 0);
  assert.equal(option('--target'), 'impact-worker');
  assert.equal(option('--output'), 'type=cacheonly');
  assert.ok(!build.includes('--push') && !build.includes('-t'), build.join(' '));
  assert.ok(!calls().some(args => args.includes('create')), 'no tag moves');
  release(['check'], false, { FAIL_BUILD: '1' });
  const workflow = read('.github/workflows/image-check.yml');
  assert.ok(!/secrets\.|: write/.test(workflow), 'pull request code gets no secret and no write access');
});

test('promotion accepts keyless signatures only from master\'s production-image workflow for the tree', () => {
  const tree = git('rev-parse', 'HEAD^{tree}'), candidate = `sha256:${'e'.repeat(64)}`;
  const keyless = (signer, signedTree = tree, ref) => [[`keyless:${signer}`, `io.monoscope.source-tree=${signedTree}`, ...claims(ref)]];
  for (const [name, signatures, ok] of [
    ['master workflow', keyless(masterSigner), true],
    // keylessSigner_unboundToCaller: a branch or PR run calling production-image.yml@master gets master's SAN.
    ['pull request calling production-image.yml@master', keyless(masterSigner, tree, 'refs/pull/1/merge'), false],
    ['branch calling production-image.yml@master', keyless(masterSigner, tree, 'refs/heads/feature'), false],
    ['pull request', keyless(masterSigner.replace('refs/heads/master', 'refs/pull/1/merge')), false],
    ['other branch', keyless(masterSigner.replace('master', 'feature')), false],
    ['other workflow', keyless(masterSigner.replace('production-image', 'pullrequest')), false],
    ['other tree', keyless(masterSigner, 'f'.repeat(40)), false],
    ['unsigned', [], false],
  ]) {
    writeFileSync(env.REGISTRY, JSON.stringify({ signatures: { [candidate]: signatures } }));
    const result = release(['verified', sha, candidate], ok);
    if (!ok) assert.match(result.stderr, /no image signed/, name);
  }
});

// A tag and its labels are whatever the last pusher wrote; only the builder's signature for the
// commit's tree may promote a digest, through CI's image lookup, latest, and a CapRover deploy.
test('promotion refuses unsigned or other-tree digests and promotes the signed one', () => {
  release(['build']);
  const old = `sha256:${'0'.repeat(64)}`, signed = { ...registry(), [`${image}:latest`]: old }, planted = `sha256:${'e'.repeat(64)}`;
  writeFileSync(join(repo, 'source'), 'next');
  git('commit', '-qam', 'next master');
  git('push', '-q', 'origin', 'HEAD:master');
  const next = git('rev-parse', 'HEAD'), tree = git('rev-parse', 'HEAD^{tree}');
  const labels = { 'io.monoscope.source-tree': tree, 'io.monoscope.build-inputs': 'f'.repeat(64) };
  writeFileSync(join(root, 'bin/curl'), '#!/bin/sh\necho called > "$CALLS-caprover"\nexit 1\n', { mode: 0o755 });
  const deploy = () => spawnSync('bash', [join(dirname(script), 'ci.sh'), 'deploy', next], {
    cwd: repo, env: { ...env, CAPROVER_URL: 'https://example.invalid', CAPROVER_APP: 'test', CAPROVER_APP_TOKEN: 'test' }, encoding: 'utf8',
  });
  for (const [name, candidate] of [['unsigned', planted], ['signed for another tree', digest]]) {
    writeFileSync(env.REGISTRY, JSON.stringify({ ...signed, [`${image}:${next}`]: candidate, [`${image}:tree-${tree}`]: candidate,
      config: { os: 'linux', architecture: 'amd64', config: { Labels: labels } } }));
    assert.match(release(['latest', next, candidate], false).stderr, /refusing/, name);
    assert.match(deploy().stderr, /refusing/, name);
    assert.ok(!existsSync(`${env.CALLS}-caprover`), name);
    assert.match(release(['build'], false, { GITHUB_ACTIONS: 'true' }).stderr, /refusing/, name);
    assert.equal(registry()[`${image}:latest`], old, name);
  }
  release(['verified', sha]);
  release(['latest', sha, digest]);
  assert.equal(registry()[`${image}:latest`], digest);
});

test('promotion fails closed without the committed public key', () => {
  release(['build']);
  const old = `sha256:${'0'.repeat(64)}`;
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${image}:latest`]: old }));
  rmSync(join(repo, 'scripts/ci/cosign.pub'));
  assert.match(release(['latest', sha, digest], false).stderr, /cosign\.pub is missing/);
  assert.equal(registry()[`${image}:latest`], old);
});

test('unreachable master and dirty tree fail closed', () => {
  git('remote', 'set-url', 'origin', join(root, 'missing'));
  release(['current-master', sha], false);
  writeFileSync(join(repo, 'source'), 'dirty');
  release(['build'], false);
  assert.deepEqual(calls(), []);
});

test('stale local deploy never calls CapRover', () => {
  release(['build']);
  newerLatest();
  writeFileSync(join(root, 'bin/curl'), '#!/bin/sh\necho called > "$CALLS-caprover"\nexit 1\n', { mode: 0o755 });
  const result = spawnSync('bash', [join(dirname(script), 'ci.sh'), 'deploy', sha], {
    cwd: repo, env: { ...env, CAPROVER_URL: 'https://example.invalid', CAPROVER_APP: 'test', CAPROVER_APP_TOKEN: 'test' }, encoding: 'utf8',
  });
  assert.ifError(result.error);
  assert.notEqual(result.status, 0);
  assert.match(result.stderr, /stale/);
  assert.ok(!existsSync(`${env.CALLS}-caprover`));
});

test('ignored local settings are not part of build context', () => {
  writeFileSync(join(repo, '.gitignore'), 'cabal.project.local\n');
  git('add', '.');
  git('commit', '-qm', 'ignore local settings');
  writeFileSync(join(repo, 'cabal.project.local'), 'unreviewed build flags');
  release(['build']);
  const files = execFileSync('tar', ['-tf', `${env.CALLS}-context.tar`], { encoding: 'utf8' }).trim().split('\n');
  assert.ok(files.includes('source'));
  assert.ok(!files.includes('cabal.project.local'));
});

test('failed build keeps lookup diagnostics and does not publish a digest or promote', () => {
  env.FAIL_BUILD = 'true';
  env.FAIL_LOOKUP = 'true';
  assert.match(release(['build'], false).stderr, /registry unavailable/);
  assert.ok(!Object.keys(registry()).some(ref => ref.startsWith(image)));
  assert.ok(!existsSync(env.GITHUB_OUTPUT));
});

for (const [name, overrides] of [
  ['missing builder', { MONOSCOPE_BUILDER: 'missing' }],
  ['unset builder', { MONOSCOPE_BUILDER: '' }],
  ['unavailable local builder', { TEST_BUILDER_MISSING: 'true' }],
  ['wrong context', { DOCKER_CONTEXT: 'production' }],
  ['remote Docker socket', { TEST_DOCKER_ENDPOINT: 'ssh://production.example' }],
  ['remote builder node', { TEST_BUILDER_ENDPOINT: 'ssh://production.example' }],
  ['extra remote node', { TEST_BUILDER_ENDPOINT: 'orbstack,ssh://production.example' }],
  ['Linux host', { TEST_PLATFORM: 'Linux' }],
]) {
  test(`image generation rejects ${name} without falling back`, () => {
    const result = spawnSync('bash', [script, 'build'], { cwd: repo, env: { ...env, ...overrides }, encoding: 'utf8' });
    assert.ifError(result.error);
    assert.doesNotMatch(result.stderr, /SyntaxError|ReferenceError/);
    assert.notEqual(result.status, 0, `${name} must reject image generation`);
    assert.equal(builds().length, 0, `${name} must not start a build`);
  });
}

test('builder setup creates only the local OrbStack node and reuses it', () => {
  env.TEST_BUILDER_MISSING = 'true';
  for (let attempt = 0; attempt < 2; attempt++) {
    const result = spawnSync('bash', [join(dirname(script), 'ci.sh'), 'builder', 'setup'], { cwd: repo, env, encoding: 'utf8' });
    assert.ifError(result.error);
    assert.equal(result.status, 0, result.stderr);
  }
  const created = calls().filter(args => args[0] === 'buildx' && args[1] === 'create');
  assert.equal(created.length, 1);
  assert.equal(created[0].at(-1), 'orbstack');
  assert.equal(existsSync(`${env.CALLS}-ssh`), false);
});

test('builder setup recreates a builder whose GC policy evicts the compile cache', () => {
  env.TEST_BUILDER_DEFAULT_GC = 'true';
  const result = spawnSync('bash', [join(dirname(script), 'ci.sh'), 'builder', 'setup'], { cwd: repo, env, encoding: 'utf8' });
  assert.equal(result.status, 0, result.stderr);
  assert.ok(calls().some(args => args[0] === 'buildx' && args[1] === 'rm'));
  const created = calls().filter(args => args[0] === 'buildx' && args[1] === 'create');
  assert.equal(created.length, 1);
  assert.ok(created[0].includes('--buildkitd-config'));
});

test('legacy BUILD_HOST is rejected before any SSH or Docker operation', () => {
  env.BUILD_HOST = 'ubuntu@production.example';
  const result = spawnSync('bash', [join(dirname(script), 'ci.sh'), 'builder', 'setup'], { cwd: repo, env, encoding: 'utf8' });
  assert.ifError(result.error);
  assert.notEqual(result.status, 0);
  assert.match(result.stderr, /BUILD_HOST is prohibited/);
  assert.equal(existsSync(`${env.CALLS}-ssh`), false);
  assert.deepEqual(calls(), []);
});

// signedBuildDeps_registryWritable: monoscope-deps:latest and :buildcache are tags any GH_TOKEN holder can
// move, so the Mac signed whatever toolchain and layers they pointed at.
test('the Mac builds only on a dependency image master signed, and imports no registry cache', () => {
  const planted = `sha256:${'d'.repeat(64)}`;
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), deps: planted }));
  assert.match(release(['build'], false).stderr, /no builder signature/);
  assert.equal(builds().length, 0);
  signKeyless(planted);
  release(['build']);
  assert.ok(builds()[0].includes(`DEPS_IMAGE=ghcr.io/monoscope-tech/monoscope-deps@${planted}`));
  assert.ok(!builds()[0].includes('--cache-from'));
});

// depsImage_signsDigestResolvedFromMutableTags: between the arch builds and the merge, a GH_TOKEN holder
// could move :<sha>-<arch> or :<sha>, and master's run signed whatever those tags named by then.
test('deps-image signs the index over its own builds, never what its tags name later, and imports no registry cache', () => {
  assert.doesNotMatch(read('.github/workflows/deps-image.yml'), /type=registry/);
  const run = jobRuns('.github/workflows/deps-image.yml', 'merge-manifest');
  const deps = 'ghcr.io/monoscope-tech/monoscope-deps', planted = `sha256:${'d'.repeat(64)}`;
  const built = { amd64: `sha256:${'1'.repeat(64)}`, arm64: `sha256:${'2'.repeat(64)}` }, temp = join(root, 'runner');
  mkdirSync(join(temp, 'deps-digests'), { recursive: true });
  for (const [arch, d] of Object.entries(built)) writeFileSync(join(temp, 'deps-digests', arch), d);
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${deps}:${sha}-amd64`]: planted, [`${deps}:${sha}-arm64`]: built.arm64 }));
  const result = spawnSync('bash', ['-euo', 'pipefail', '-c', run.replaceAll('${{ github.sha }}', sha)], { cwd: repo, encoding: 'utf8',
    env: { ...env, GITHUB_ACTIONS: 'true', RUNNER_TEMP: temp, ACTIONS_ID_TOKEN_REQUEST_URL: 'https://token.invalid', TEST_OIDC_IDENTITY: depsSigner } });
  assert.equal(result.status, 0, result.stderr);
  const { indexes, signatures, [`${deps}:latest`]: latest } = registry();
  assert.deepEqual(indexes[latest], [`${deps}@${built.amd64}`, `${deps}@${built.arm64}`]);
  assert.deepEqual(Object.keys(signatures).filter(d => d in indexes), [latest]);
  // What master signed is what the Mac builds on.
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), deps: latest }));
  release(['build']);
  assert.ok(builds().at(-1).includes(`DEPS_IMAGE=${deps}@${latest}`));
});

// depsLatest_movesBeforeItsSignature: a0c81d4d6's deploy read :latest between its push and its signature.
test('deps-image moves latest only once signed, and skips a push that changes no dependency', () => {
  const deps = 'ghcr.io/monoscope-tech/monoscope-deps', digests = ['1', '2'].map(c => `sha256:${c.repeat(64)}`);
  const commit = (path, text) => { mkdirSync(join(repo, path, '..'), { recursive: true }); writeFileSync(join(repo, path), text); git('add', '-A'); git('commit', '-qm', path); return git('rev-parse', 'HEAD'); };
  const cabal = (modules, dep) => `name: x\nlibrary\n  exposed-modules:\n${modules.map(m => `      ${m}\n`).join('')}  build-depends:\n      ${dep}\n`;
  commit('scripts/ci/dep-manifests.awk', read('scripts/ci/dep-manifests.awk'));
  const head = commit('x.cabal', cabal(['A'], 'base'));
  const gh = { GITHUB_ACTIONS: 'true', TEST_OIDC_IDENTITY: depsSigner };
  release(['deps-manifest', head, ...digests], false, gh); // no OIDC token, so nothing is signed
  assert.equal(registry()[`${deps}:latest`], undefined);
  release(['deps-manifest', head, ...digests], true, { ...gh, ACTIONS_ID_TOKEN_REQUEST_URL: 'https://token.invalid' });
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), deps: registry()[`${deps}:latest`] }));
  release(['deps-current']);
  commit('x.cabal', cabal(['A', 'B'], 'base'));
  release(['deps-current']);
  commit('x.cabal', cabal(['A', 'B'], 'text'));
  release(['deps-current'], false);
});

// depsInputs_omitsChartRenderer: the deps image compiles chart-cli, which review guests copy, but its hash covered
// only the entry file, so a rebuild that would have refreshed the renderer was skipped.
test('the deps hash covers every file chart-cli bundles', () => {
  const root = new URL('../../', import.meta.url), seen = new Set();
  const visit = file => {
    if (seen.has(file.href)) return;
    seen.add(file.href);
    if (!file.pathname.endsWith('.ts')) return;
    for (const [, path] of readFileSync(file, 'utf8').matchAll(/(?:from|import)\s*\(?\s*['"](\.[^'"]+)['"]/g))
      visit(new URL(/\.\w+$/.test(path) ? path : `${path}.ts`, file));
  };
  visit(new URL('web-components/src/chart-cli.ts', root));
  const [, listed] = read('scripts/ci/release.sh').match(/^deps_inputs\(\) \{[^]*?git ls-files -s -- ([^]*?)\n    git/m);
  const hashed = execFileSync('bash', ['-c', `git ls-files -- ${listed.replaceAll('\\\n', ' ')}`], { cwd: root, encoding: 'utf8' }).split('\n');
  assert.ok(seen.size > 5);
  assert.deepEqual([...seen].map(href => href.slice(root.href.length)).filter(file => !hashed.includes(file)), []);
});

// unsignedDepsLatestContainer_buildsCliReleaseAndCi: CI jobs, CLI releases and `make ci` ran monoscope-deps:latest,
// a tag any GH_TOKEN holder can move, as their toolchain.
test('CI containers and the local CI runner use only the dependency image master signed', () => {
  // Only release.sh, which verifies it, and this test may name the tag.
  assert.equal(spawnSync('git', ['grep', '-l', 'monoscope-deps:latest', '--', '.', ':!scripts/ci/release.sh', ':!scripts/ci/release-test.mjs', ':!docs'],
    { cwd: fileURLToPath(new URL('../..', import.meta.url)), encoding: 'utf8' }).stdout, '');
  for (const path of ['.github/workflows/haskell.yml', '.github/workflows/pullrequest.yml', '.github/workflows/cli-release.yml']) {
    const source = read(path);
    for (const [, ref] of source.matchAll(/^ +container:.*\n +image: (.+)$/gm)) assert.equal(ref, '${{ needs.deps.outputs.image }}', path);
    assert.match(source, /^  deps:\n(?: [^\n]*\n)*? +uses: \.\/\.github\/workflows\/verified-deps\.yml$/m, path);
  }
  const run = jobRuns('.github/workflows/verified-deps.yml', 'resolve');
  const resolve = () => spawnSync('bash', ['-euo', 'pipefail', '-c', run], { cwd: repo, env: { ...env, GITHUB_ACTIONS: 'true' }, encoding: 'utf8' });
  const ci = join(repo, 'scripts/ci/ci.sh');
  copyFileSync(join(dirname(script), 'ci.sh'), ci);
  const shell = () => spawnSync('bash', [ci, 'shell'], { cwd: repo, env, encoding: 'utf8' });
  const planted = `sha256:${'d'.repeat(64)}`;
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), deps: planted }));
  for (const result of [resolve(), shell()]) {
    assert.notEqual(result.status, 0);
    assert.match(result.stderr, /no builder signature/);
  }
  assert.ok(!existsSync(env.GITHUB_OUTPUT));
  assert.ok(!existsSync(`${env.CALLS}-compose`));
  signKeyless(planted);
  const verified = `ghcr.io/monoscope-tech/monoscope-deps@${planted}`;
  assert.equal(resolve().status, 0);
  assert.equal(readFileSync(env.GITHUB_OUTPUT, 'utf8'), `image=${verified}\n`);
  assert.equal(shell().status, 0);
  assert.deepEqual([...new Set(readFileSync(`${env.CALLS}-compose`, 'utf8').trim().split('\n'))], [verified]);
});

test('a worker is reused only under the Mac key for the same inputs', () => {
  const worker = `${image}-impact-worker`, planted = `sha256:${'e'.repeat(64)}`;
  release(['build']);
  const fp = release(['worker-inputs', sha, `ghcr.io/monoscope-tech/monoscope-deps@sha256:${'a'.repeat(64)}`, `debian@sha256:${'b'.repeat(64)}`]).stdout.trim();
  signKeyless(planted, masterSigner);
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${worker}:inputs-${fp}`]: planted }));
  release(['worker', sha]);
  assert.equal(builds().length, 2);
  assert.equal(registry()[`${worker}:${sha}`], digest);
  release(['worker', sha]);
  assert.equal(builds().length, 2);
});

test('CI can reuse a locally built image without generating another', () => {
  release(['build']);
  git('commit', '--allow-empty', '-qm', 'merge metadata');
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), deps: `sha256:${'d'.repeat(64)}` }));
  const lookupStart = calls().length;
  env.GITHUB_ACTIONS = 'true';
  env.TEST_PLATFORM = 'Linux';
  env.DOCKER_CONTEXT = 'default';
  env.MONOSCOPE_BUILDER = '';
  release(['build']);
  assert.equal(builds().length, 1);
  assert.equal(registry()[`${image}:${git('rev-parse', 'HEAD')}`], digest);
  assert.ok(!calls().slice(lookupStart).some(args => args.includes('ghcr.io/monoscope-tech/monoscope-deps:latest') || args.includes('debian:12-slim')));
});

for (const [name, change] of [
  ['different source tree', config => { config.config.Labels['io.monoscope.source-tree'] = 'wrong'; }],
  ['wrong platform', config => { config.architecture = 'arm64'; }],
  ['missing provenance', config => { delete config.config.Labels['io.monoscope.build-inputs']; }],
]) {
  test(`CI rejects a completed image with ${name}`, () => {
    release(['build']);
    const state = registry();
    change(state.config);
    writeFileSync(env.REGISTRY, JSON.stringify(state));
    env.GITHUB_ACTIONS = 'true';
    const result = release(['build'], false);
    assert.match(result.stderr, /source tree|platform|provenance/);
    assert.equal(builds().length, 1);
  });
}

test('local builds can pin an immutable dependency image across tag changes', () => {
  env.MONOSCOPE_DEPS_IMAGE = `ghcr.io/monoscope-tech/monoscope-deps@sha256:${'e'.repeat(64)}`;
  release(['build']);
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), deps: `sha256:${'f'.repeat(64)}` }));
  release(['build']);
  assert.equal(builds().length, 1);
  assert.ok(builds()[0].includes(`DEPS_IMAGE=${env.MONOSCOPE_DEPS_IMAGE}`));
  assert.ok(!calls().some(args => args.includes('ghcr.io/monoscope-tech/monoscope-deps:latest')));
  env.MONOSCOPE_DEPS_IMAGE = 'ghcr.io/monoscope-tech/monoscope-deps:latest';
  assert.match(release(['build'], false).stderr, /immutable/);
});

test('requested revision must match checkout', () => {
  git('commit', '--allow-empty', '-qm', 'new');
  release(['build', sha], false);
  assert.deepEqual(calls(), []);
});

test('current master deploys by digest and explicit rollback preserves latest', () => {
  release(['build']);
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${image}:latest`]: `sha256:${'0'.repeat(64)}` }));
  writeFileSync(join(root, 'bin/curl'), `#!/usr/bin/env node
const fs = require('node:fs');
const args = process.argv.slice(2);
// Production's /status, polled after the deploy: it serves whatever TEST_SERVED names.
if (!args.includes('-o')) { process.stdout.write(JSON.stringify({ git_hash: process.env.TEST_SERVED })); process.exit(0); }
fs.writeFileSync(process.env.CALLS + '-caprover', args[args.indexOf('-d') + 1]);
fs.writeFileSync(args[args.indexOf('-o') + 1], '{"status":100}');
process.stdout.write('200');
`, { mode: 0o755 });
  const deploy = (command, served = sha) => {
    const result = spawnSync('bash', [join(dirname(script), 'ci.sh'), command, sha], {
      cwd: repo, env: { ...env, CAPROVER_URL: 'https://example.invalid', CAPROVER_APP: 'test', CAPROVER_APP_TOKEN: 'test', TEST_SERVED: served, ROLLOUT_TIMEOUT: '2', ROLLOUT_POLL: '1' }, encoding: 'utf8',
    });
    assert.ifError(result.error);
    if (served !== sha) return assert.match(result.stderr, /did not go live/);
    assert.equal(result.status, 0, result.stderr);
    const request = JSON.parse(readFileSync(`${env.CALLS}-caprover`, 'utf8'));
    assert.equal(JSON.parse(request.captainDefinitionContent).imageName, `${image}@${digest}`);
    assert.equal(request.gitHash, sha);
  };
  // Accepted is not live: a release production never serves fails the deploy.
  deploy('deploy', 'f'.repeat(40));
  deploy('deploy');
  assert.equal(registry()[`${image}:latest`], digest);
  git('commit', '--allow-empty', '-qm', 'new master');
  git('push', '-q', 'origin', 'HEAD:master');
  const currentDigest = `sha256:${'d'.repeat(64)}`;
  writeFileSync(env.REGISTRY, JSON.stringify({ ...registry(), [`${image}:latest`]: currentDigest }));
  deploy('deploy-rollback');
  assert.equal(registry()[`${image}:latest`], currentDigest);
});

test('cold Cabal cache preserves prebuilt dependencies and subsequent additions', () => {
  const dockerfile = readFileSync(new URL('../../Dockerfile', import.meta.url), 'utf8');
  const mounts = [...dockerfile.matchAll(/--mount=type=cache[^\s]*target=\/root\/\.cabal\/store[^\s]*/g)].map(([mount]) => `${mount},id=monoscope-seed-${root.split('/').at(-1)}`);
  assert.equal(mounts.length, 2);
  copyFileSync(new URL('../../.dockerignore', import.meta.url), join(repo, '.dockerignore'));
  // BuildKit can reuse the RUN layer across distinct cache mount IDs. Force both assertions to execute.
  writeFileSync(join(repo, 'cabal.project'), `packages: .\n-- ${root.split('/').at(-1)}`);
  writeFileSync(join(repo, 'cabal.project.local'), 'unreviewed build flags');
  const fixture = `FROM debian:12-slim AS dependencies
RUN mkdir -p /root/.cabal/store && printf 'prebuilt' > /root/.cabal/store/dependency
FROM dependencies AS builder
COPY cabal.project* /inputs/
RUN test ! -e /inputs/cabal.project.local
RUN ${mounts[0]} test ! -e /root/.cabal/store/addition && test "$(cat /root/.cabal/store/dependency)" = prebuilt && printf 'incremental' > /root/.cabal/store/addition
RUN ${mounts[1]} test "$(cat /root/.cabal/store/dependency)" = prebuilt && test "$(cat /root/.cabal/store/addition)" = incremental
`;
  const builder = process.platform === 'darwin' ? ['--builder', 'monoscope-local-amd64'] : [];
  if (process.platform === 'darwin') {
    const checked = spawnSync('bash', [script, 'local-builder'], { env: process.env, encoding: 'utf8' });
    assert.ifError(checked.error);
    assert.equal(checked.status, 0, checked.stderr);
  }
  // The unique mount ID and first assertion establish coldness without resetting later mounts.
  const result = spawnSync('docker', ['buildx', 'build', ...builder, '--progress=plain', '-f', '-', repo], {
    input: fixture, encoding: 'utf8', env: process.env,
  });
  assert.ifError(result.error);
  assert.equal(result.status, 0, result.stderr);
});

test('a busy worker never restarts at the drain deadline', () => {
  const follow = fileURLToPath(new URL('worker-follow.sh', import.meta.url));
  for (const [name, body] of Object.entries({
    systemctl: 'case "$1" in is-active) exit 1;; restart) echo restarted;; esac',
    'systemd-run': 'while [[ $1 != bash && $1 != sh ]]; do shift; done; exec "$@"',
    docker: 'case "$1" in top) echo sandbox.mjs;; inspect) echo "$PWD";; esac',
    sleep: ':',
    seq: 'echo 1',
  })) writeFileSync(join(repo, name), `#!/bin/bash\n${body}\n`, {mode: 0o755});
  const restart = () => spawnSync('bash', [follow, 'restart'], {cwd: repo, env: {PATH: `${repo}:${process.env.PATH}`}, encoding: 'utf8'});
  const result = restart();
  assert.doesNotMatch(result.stdout, /restarted/);
  assert.match(result.stdout, /drain timed out/);
  assert.equal(result.status, 1);
  writeFileSync(join(repo, 'docker'), '#!/bin/bash\nif [[ $1 == inspect ]]; then echo "$PWD"; fi\n');
  for (const lock of ['admission', 'active']) writeFileSync(join(repo, `monoscope-${lock}.lock`), '');
  writeFileSync(join(repo, 'flock'), '#!/bin/bash\necho "lock $4 $3"\n', {mode: 0o755});
  assert.match(restart().stdout, /lock 7 60\nlock 8 5520\nrestarted/);
});

// Thirteen merges restarted the worker on 2026-12-26, and their drains turned new reviews away for 6.5 of 10.5 hours.
test('a new worker build waits out an hour, then for a quiet moment, and drains a busy worker only after two', () => {
  const follow = fileURLToPath(new URL('worker-follow.sh', import.meta.url));
  const dir = mkdtempSync(join(tmpdir(), 'worker-due-'));
  const due = (minutes, busy) => {
    for (const [name, body] of Object.entries({
      docker: `case "$3" in *StartedAt*) echo started;; *) echo ${dir};; esac`,
      date: `[[ $1 == -d ]] && echo 0 || echo ${minutes * 60}`,
      flock: `exit ${busy ? 1 : 0}`,
    })) writeFileSync(join(dir, name), `#!/bin/bash\n${body}\n`, {mode: 0o755});
    writeFileSync(join(dir, 'monoscope-active.lock'), '');
    return spawnSync('bash', [follow, 'due'], {env: {PATH: `${dir}:${process.env.PATH}`}, encoding: 'utf8'}).status === 0;
  };
  assert.deepEqual([[59, false], [61, true], [61, false], [119, true], [121, true]].map(([m, b]) => due(m, b)), [false, false, true, false, true]);
  rmSync(dir, {recursive: true});
});
