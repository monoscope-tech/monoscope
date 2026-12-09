import { createHash, randomUUID } from 'node:crypto';
import { mkdir, readFile, rename, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { setTimeout as sleep } from 'node:timers/promises';

// A registry outage must not fail a customer's build: Stackage's snapshot cabal.config, which Talstack imports,
// answered mostly 502 for hours on 2026-12-09. A GET that gets a 5xx is retried, then answered with the last good
// copy of that document when there is one. Small text documents are kept; archives never are, and a healthy
// upstream is always what the guest sees.
export function staleOnError(dir, { limit = 4 << 20, retries = [500, 1000, 2000], fetcher = fetch } = {}) {
  const at = (request) => join(dir, createHash('sha256').update(request.url).digest('hex'));
  const remember = (response, path) => {
    const type = response.headers.get('content-type') ?? '';
    if (response.status !== 200 || !response.body || !/^text\/|json|xml|yaml/.test(type)) return;
    void (async () => {
      const reader = response.clone().body.getReader(), chunks = [];
      for (let size = 0, read; !(read = await reader.read()).done;) {
        if ((size += read.value.length) > limit) return reader.cancel();
        chunks.push(read.value);
      }
      await mkdir(dir, { recursive: true });
      await writeFile(`${path}.type`, type);
      const temporary = `${path}.${randomUUID()}`;
      await writeFile(temporary, Buffer.concat(chunks));
      await rename(temporary, path);
    })().catch(() => {});
  };
  return async (response, request) => {
    if (request.method !== 'GET') return;
    const path = at(request);
    if (response.status < 500) return remember(response, path);
    for (const delay of retries) {
      await sleep(delay);
      const again = await fetcher(new Request(request.url, { headers: request.headers })).catch(() => undefined);
      if (!again || again.status >= 500) continue;
      // fetch decodes the body but keeps the encoding headers, which would make the guest decode it twice.
      const headers = new Headers(again.headers);
      for (const name of ['content-encoding', 'content-length']) headers.delete(name);
      const decoded = new Response(again.body, { status: again.status, headers });
      remember(decoded, path);
      return decoded;
    }
    try {
      const [type, body] = await Promise.all([readFile(`${path}.type`, 'utf8'), readFile(path)]);
      return new Response(body, { headers: { 'content-type': type } });
    } catch { return; }
  };
}
