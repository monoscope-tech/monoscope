import { createHash, randomUUID } from 'node:crypto';
import { mkdir, readdir, readFile, rename, rm, stat, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { setTimeout as sleep } from 'node:timers/promises';

// ghcup's release metadata is the only GitHub content a guest may read.
export const readOnly = (request) => {
  const { hostname, pathname } = new URL(request.url);
  const read = ['GET', 'HEAD'].includes(request.method) || (request.method === 'POST' && hostname === 'github.com' && pathname.endsWith('/git-upload-pack'));
  return read && (hostname !== 'raw.githubusercontent.com' || pathname.startsWith('/haskell/ghcup-metadata/'));
};

// A registry outage must not fail a customer's build: Stackage's snapshot cabal.config, which Talstack imports,
// answered mostly 502 for hours on 2026-12-09. A GET for a config document on an allowed host is fetched here,
// retried on a 5xx, and answered with the last good copy when the upstream keeps failing. Only these documents
// come through here: gondolin buffers what a hook answers, so downloads must keep streaming through the proxy,
// as a document over the limit does. Every project's guests share the copies, so a request that carries a
// credential also goes to the proxy, and a response marked private or no-store is not kept.
// A redirect is handed back to the guest unfollowed, so its next hop goes through the proxy's own policy.
const document = /\.(config|json|toml|ya?ml|txt|xml)$/i;
const credential = /auth|cookie|token|secret|key|password/i;
const nullBody = [101, 204, 205, 304];

export function documentCache(dir, allowed, { limit = 4 << 20, total = 64 << 20, retries = [500, 1000, 2000], fetcher = fetch } = {}) {
  return async (request) => {
    if (request.method !== 'GET' || !document.test(new URL(request.url).pathname) || [...request.headers.keys()].some((name) => credential.test(name)) || !(await allowed(request))) return;
    // The suffix sets these apart from files of the earlier format, which held any response and are never read.
    const path = join(dir, `${createHash('sha256').update(request.url).digest('hex')}.public`);
    for (const delay of [0, ...retries]) {
      await sleep(delay);
      const response = await fetcher(request.url, { headers: request.headers, redirect: 'manual' }).catch(() => undefined);
      if (!response || response.status >= 500) continue;
      const body = await read(response, limit);
      if (!body) return;
      // fetch decodes the body but keeps the encoding headers, which would make the guest decode it twice.
      const headers = new Headers(response.headers);
      for (const name of ['content-encoding', 'content-length', 'transfer-encoding']) headers.delete(name);
      if (response.status === 200 && !/\b(private|no-store)\b/i.test(headers.get('cache-control'))) await keep(dir, path, headers.get('content-type') ?? '', body, total).catch(() => {});
      return new Response(nullBody.includes(response.status) ? null : body, { status: response.status, headers });
    }
    try {
      const entry = await readFile(path), end = entry.indexOf('\n');
      return new Response(entry.subarray(end + 1), { headers: { 'content-type': entry.toString('utf8', 0, end) } });
    } catch { return; }
  };
}

async function read(response, limit) {
  const chunks = [];
  let bytes = 0;
  for await (const chunk of response.body ?? []) {
    if ((bytes += chunk.length) > limit) return; // leaving the loop cancels the download
    chunks.push(chunk);
  }
  return Buffer.concat(chunks);
}

// An entry is its content type, a newline, then the body: one rename publishes both.
async function keep(dir, path, type, body, total) {
  await mkdir(dir, { recursive: true });
  const temporary = `${path}.${randomUUID()}`;
  await writeFile(temporary, Buffer.concat([Buffer.from(`${type}\n`), body]));
  await rename(temporary, path);
  // Other guests' bridges store and evict here too, so a file can be gone at any point.
  const files = (await Promise.all((await readdir(dir)).map(async (name) => {
    const file = join(dir, name), info = await stat(file).catch(() => undefined);
    return info && { file, age: info.mtimeMs, bytes: Math.ceil(info.size / 4096) * 4096 };
  }))).filter(Boolean).sort((a, b) => a.age - b.age);
  let used = files.reduce((sum, { bytes }) => sum + bytes, 0);
  for (const { file, bytes } of files) {
    if (used <= total) break;
    await rm(file, { force: true });
    used -= bytes;
  }
}
