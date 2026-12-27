import { execFileSync } from 'node:child_process';
import { cp, mkdtemp, readFile, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { buildAssets, getDefaultBuildConfig } from '@earendil-works/gondolin';
import { z } from 'zod';

const cwd = fileURLToPath(new URL('.', import.meta.url));
const profile = z.enum(['minimal', 'monoscope', 'browser']).parse(process.argv[2] ?? 'minimal');
const outputDir = resolve(cwd, process.argv[3] ?? (profile === 'minimal' ? '.guest' : `.guest-${profile}`));
const preferred = z.enum(['docker', 'podman']).optional().parse(process.env.IMPACT_REVIEW_CONTAINER_ENGINE);
const engine = (preferred ? [preferred] : ['docker', 'podman']).find((candidate) => {
  try { execFileSync(candidate, ['--version'], { stdio: 'ignore' }); return true; }
  catch { return false; }
});
if (!engine) throw new Error(`No usable container engine: ${preferred ?? 'install Docker or Podman'}`);
const context = await mkdtemp(join(tmpdir(), 'monoscope-guest-build-'));
try {
  await cp(join(cwd, { minimal: 'Dockerfile.guest', monoscope: 'Dockerfile.monoscope', browser: 'Dockerfile.browser' }[profile]), join(context, 'Dockerfile'));
  const builder = profile === 'browser' && engine === 'docker' && process.env.MONOSCOPE_BUILDER;
  const args = builder ? ['buildx', 'build', '--builder', builder, '--platform', 'linux/amd64', '--load'] : ['build'];
  args.push('--iidfile', join(context, 'image-id'));
  const pin = (source, name, arg) => {
    const imageId = execFileSync(engine, ['image', 'inspect', source, '--format', '{{.Id}}'], { encoding: 'utf8' }).trim();
    const pinned = `monoscope-impact-review-${name}:${imageId.replace('sha256:', '')}`;
    execFileSync(engine, ['tag', imageId, pinned]);
    args.push('--build-arg', `${arg}=${pinned}`);
  };
  if (builder) args.push('--build-arg', `DEPS_IMAGE=${z.string().regex(/@sha256:[0-9a-f]{64}$/).parse(process.env.IMPACT_REVIEW_DEPS_IMAGE)}`);
  else if (profile !== 'minimal') pin(z.string({ error: 'IMPACT_REVIEW_DEPS_IMAGE must name the signed deps image (scripts/ci/release.sh deps-image)' }).parse(process.env.IMPACT_REVIEW_DEPS_IMAGE), 'deps', 'DEPS_IMAGE');
  if (profile === 'browser') await cp(join(cwd, 'proof-kit'), join(context, 'proof-kit'), { recursive: true, filter: (path) => !path.includes('node_modules') });
  if (profile === 'monoscope') {
    // Send only CLI build inputs, never local credentials, artifacts, or caches.
    for (const path of ['monoscope.cabal', 'cabal.project', 'cabal.project.freeze', 'Makefile', 'shared/monoscope-shared.cabal', 'shared/src', 'cli/monoscope-cli.cabal', 'cli/CLI', 'cli/exe', 'cli/test']) {
      await cp(resolve(cwd, '..', path), join(context, path), { recursive: true });
    }
  }
  execFileSync(engine, [...args, context], { stdio: 'inherit' });
  const config = getDefaultBuildConfig();
  if (builder) config.arch = 'x86_64';
  // The browser profile carries GHC and its seed store, Rust, Go, Node, Python and Chromium.
  if (profile === 'browser') config.rootfs = { ...config.rootfs, sizeMb: 24576 };
  config.oci = { image: (await readFile(join(context, 'image-id'), 'utf8')).trim(), pullPolicy: 'never', runtime: engine };
  if (profile === 'browser') {
    const rootfsInit = join(context, 'init');
    await writeFile(rootfsInit, (await import('./guest-init.mjs')).default);
    config.init = { rootfsInit };
  } else config.init = { rootfsInitExtra: join(cwd, 'guest-init.sh') };
  await buildAssets(config, { outputDir });
  if (profile === 'browser') execFileSync(engine, ['run', '--rm', '--pull=never', '-v', `${outputDir}:/export`, '--entrypoint', '/bin/bash', config.oci.image, '/opt/proof-kit/seed.sh'], { stdio: 'inherit' });
} finally { await rm(context, { recursive: true, force: true }); }
