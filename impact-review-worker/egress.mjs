import { createHash, randomUUID } from 'node:crypto';
import { mkdir, readFile, rename, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { setTimeout as sleep } from 'node:timers/promises';

// A registry outage must not fail a customer's build: Stackage's snapshot cabal.config, which Talstack imports,
// answered mostly 502 for hours on 2026-12-09. A GET for a config document on an allowed host is fetched here,
// retried on a 5xx, and answered with the last good copy when the upstream keeps failing. Only these documents
// come through here: gondolin buffers what a hook answers, so downloads must keep streaming through the proxy.
// A redirect is handed back to the guest unfollowed, so its next hop goes through the proxy's own policy.
const document = /\.(config|json|toml|ya?ml|txt|xml)$/i;
const nullBody = [101, 204, 205, 304];

export function documentCache(dir, allowed, { limit = 4 << 20, retries = [500, 1000, 2000], fetcher = fetch } = {}) {
  return async (request) => {
    if (request.method !== 'GET' || !document.test(new URL(request.url).pathname) || !(await allowed(request))) return;
    const path = join(dir, createHash('sha256').update(request.url).digest('hex'));
    for (const delay of [0, ...retries]) {
      await sleep(delay);
      const response = await fetcher(request.url, { headers: request.headers, redirect: 'manual' }).catch(() => undefined);
      if (!response || response.status >= 500) continue;
      const body = Buffer.from(await response.arrayBuffer());
      // fetch decodes the body but keeps the encoding headers, which would make the guest decode it twice.
      const headers = new Headers(response.headers);
      for (const name of ['content-encoding', 'content-length', 'transfer-encoding']) headers.delete(name);
      if (response.status === 200 && body.length <= limit) await keep(dir, path, headers.get('content-type') ?? '', body).catch(() => {});
      return new Response(nullBody.includes(response.status) ? null : body, { status: response.status, headers });
    }
    try {
      const [type, body] = await Promise.all([readFile(`${path}.type`, 'utf8'), readFile(path)]);
      return new Response(body, { headers: { 'content-type': type } });
    } catch { return; }
  };
}

async function keep(dir, path, type, body) {
  await mkdir(dir, { recursive: true });
  await writeFile(`${path}.type`, type);
  const temporary = `${path}.${randomUUID()}`;
  await writeFile(temporary, body);
  await rename(temporary, path);
}
