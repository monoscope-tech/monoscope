import { createHash, randomUUID } from 'node:crypto';
import { mkdir, readFile, rename, writeFile } from 'node:fs/promises';
import { join } from 'node:path';

// The last good copy of each small text document a guest fetched, served when its upstream answers 5xx: a registry
// outage must not fail a customer's build (Stackage's snapshot cabal.config, which Talstack imports, returned 502
// for hours on 2026-12-09). Archives are not kept, and a healthy upstream is always what the guest sees.
export function staleOnError(dir, limit = 4 << 20) {
  const at = (request) => join(dir, createHash('sha256').update(request.url).digest('hex'));
  return async (response, request) => {
    if (request.method !== 'GET') return;
    const path = at(request);
    if (response.status >= 500) {
      try {
        const [type, body] = await Promise.all([readFile(`${path}.type`, 'utf8'), readFile(path)]);
        return new Response(body, { headers: { 'content-type': type } });
      } catch { return; }
    }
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
}
