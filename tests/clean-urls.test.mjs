import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { Store } from '../server/store.mjs';
import { LocalSheets } from '../server/sheets.mjs';
import { createApp } from '../server/index.mjs';
import { ASK_TEXT } from '../server/doc-review.mjs';

function makeWebFixture() {
  const webRoot = mkdtempSync(join(tmpdir(), 'clean-urls-'));
  mkdirSync(join(webRoot, 'assets'));
  mkdirSync(join(webRoot, 'identificar'));
  mkdirSync(join(webRoot, 'prueba-offline'));
  writeFileSync(
    join(webRoot, 'index.html'),
    '<!doctype html><html lang="es"><head><meta charset="utf-8" /><script src="./theme-boot.js"></script><script type="module" src="./assets/main-abc.js"></script></head><body><div id="app"></div></body></html>',
  );
  writeFileSync(join(webRoot, 'assets', 'main-abc.js'), 'console.log("ok");\n');
  writeFileSync(join(webRoot, 'version.json'), JSON.stringify({ build: 'test-build' }));
  writeFileSync(join(webRoot, 'sw.js'), 'self.addEventListener("install", () => {});\n');
  writeFileSync(join(webRoot, 'identificar', 'index.html'), '<!doctype html><html><head><title>Identificar</title></head><body>identify-page</body></html>');
  writeFileSync(join(webRoot, 'prueba-offline', 'index.html'), '<!doctype html><html><head><title>Offline</title></head><body>offline-page</body></html>');
  return webRoot;
}

for (const basePath of ['/', '/ithomiini']) {
  const prefix = basePath === '/' ? '' : basePath;
  const expectedBase = basePath === '/' ? '/' : `${basePath}/`;

  test(`clean history SPA fallback, asset 404s, and standalone pages at basePath=${basePath}`, async () => {
    const webRoot = makeWebFixture();
    const store = new Store({ localMode: true }, { sheets: new LocalSheets({}) });
    const app = await createApp(
      { localMode: true, secureCookies: false, syncIntervalMs: 0, basePath, webRoot },
      { store, skipInitialSync: true },
    );
    const { port } = await app.listen(0, '127.0.0.1');
    const origin = `http://127.0.0.1:${port}${prefix}`;
    try {
      // (a) Direct GET / deep-link reload on top-level and nested SPA routes serves index.html with <base>.
      for (const route of ['/sanger', '/secuenciacion', '/propuestas/test-1', '/activar?t=foo']) {
        const res = await fetch(`${origin}${route}`, {
          redirect: 'manual',
          headers: { accept: 'text/html,application/xhtml+xml' },
        });
        assert.equal(res.status, 200, `${basePath} ${route} status`);
        assert.match(res.headers.get('content-type') || '', /^text\/html/);
        assert.equal(res.headers.get('cache-control'), 'no-cache');
        const html = await res.text();
        assert.ok(html.includes(`<base href="${expectedBase}" />`), `${basePath} ${route} injects <base>`);
        assert.ok(
          html.indexOf(`<base href="${expectedBase}" />`) < html.indexOf('./theme-boot.js'),
          `<base> precedes relative assets on ${route}`,
        );
      }

      // Static files are served directly, never rewritten as SPA HTML.
      const ver = await fetch(`${origin}/version.json`);
      assert.equal(ver.status, 200);
      assert.deepEqual(await ver.json(), { build: 'test-build' });
      const sw = await fetch(`${origin}/sw.js`);
      assert.equal(sw.status, 200);
      assert.match(await sw.text(), /addEventListener/);
      const asset = await fetch(`${origin}/assets/main-abc.js`);
      assert.equal(asset.status, 200);
      assert.match(await asset.text(), /console\.log/);

      // (c) Missing assets return 404 (not index.html), as do explicit non-HTML Accept requests.
      for (const missing of ['/assets/does-not-exist.js', '/propuestas/assets/does-not-exist.js', '/missing.css', '/missing.png', '/missing.json']) {
        const res = await fetch(`${origin}${missing}`);
        assert.equal(res.status, 404, `${basePath} ${missing} should be 404`);
        assert.doesNotMatch(res.headers.get('content-type') || '', /^text\/html/);
      }
      const apiOnly = await fetch(`${origin}/sanger`, { headers: { accept: 'application/json' } });
      assert.equal(apiOnly.status, 404);
      assert.doesNotMatch(apiOnly.headers.get('content-type') || '', /^text\/html/);

      // /api/* never falls back to index.html (returns JSON auth/404 from API router).
      const missingApi = await fetch(`${origin}/api/does-not-exist`);
      assert.equal(missingApi.status, 401);
      assert.match(missingApi.headers.get('content-type') || '', /^application\/json/);

      // (d) Standalone cross-origin-isolated pages (/identificar/ and /prueba-offline/) still load cleanly.
      const idRedirect = await fetch(`${origin}/identificar`, { redirect: 'manual' });
      assert.equal(idRedirect.status, 301);
      assert.equal(idRedirect.headers.get('location'), 'identificar/');
      const idPage = await fetch(`${origin}/identificar/`);
      assert.equal(idPage.status, 200);
      assert.equal(idPage.headers.get('cross-origin-opener-policy'), 'same-origin');
      assert.equal(idPage.headers.get('cross-origin-embedder-policy'), 'require-corp');
      assert.match(await idPage.text(), /identify-page/);

      const offRedirect = await fetch(`${origin}/prueba-offline`, { redirect: 'manual' });
      assert.equal(offRedirect.status, 301);
      assert.equal(offRedirect.headers.get('location'), 'prueba-offline/');
      const offPage = await fetch(`${origin}/prueba-offline/`);
      assert.equal(offPage.status, 200);
      assert.equal(offPage.headers.get('cross-origin-opener-policy'), 'same-origin');
      assert.match(await offPage.text(), /offline-page/);

      // Share-target redirect uses clean path without /#/.
      const share = await fetch(`${origin}/share-target`, { method: 'POST', redirect: 'manual' });
      assert.equal(share.status, 303);
      assert.equal(share.headers.get('location'), `${prefix}/monitoreo?vista=importar&compartido=0`);
    } finally {
      await app.close();
      rmSync(webRoot, { recursive: true, force: true });
    }
  });
}

test('ASK_TEXT formats clean /instrucciones URL without hash prefix', () => {
  const text = ASK_TEXT(2, 'https://ithomiini-ikiam.com/ithomiini');
  assert.ok(text.includes('https://ithomiini-ikiam.com/ithomiini/instrucciones'));
  assert.ok(!text.includes('/#/'));
});
