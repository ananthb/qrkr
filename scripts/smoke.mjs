import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import ElmDefault, { Elm } from "../build/elm-worker.mjs";
import embeddedAssets from "../build/embedded-assets.mjs";
import worker, { createWorker } from "../worker/index.js";

assert.equal(ElmDefault, Elm, "default and named Elm exports must agree");

// 1. Direct Elm worker port tests
{
  const app = Elm.Worker.Main.init();
  const pending = new Map();
  app.ports.response.subscribe((reply) => {
    const resolve = pending.get(reply.id);
    if (resolve) {
      pending.delete(reply.id);
      resolve(reply);
    }
  });

  function send(msg) {
    return new Promise((resolve, reject) => {
      const timer = setTimeout(
        () => reject(new Error(`Elm port round-trip timed out for ${msg.id}`)),
        5000,
      );
      pending.set(msg.id, (reply) => {
        clearTimeout(timer);
        resolve(reply);
      });
      app.ports.request.send(msg);
    });
  }

  const echoReq = { id: "smoke-echo", kind: "echo", payload: { x: "1" } };
  const echoReply = await send(echoReq);
  assert.deepEqual(echoReply, {
    id: "smoke-echo",
    ok: true,
    value: { echo: echoReq },
    error: "",
  });

  const canonicalReply = await send({
    id: "smoke-canonical",
    kind: "canonicalQuery",
    payload: { query: "fg=%23ff0000&size=512&body=dots" },
  });
  assert.equal(canonicalReply.ok, true, `canonicalQuery failed: ${canonicalReply.error}`);
  assert.equal(canonicalReply.value.canonicalQuery, "body=dots&fg=%23FF0000");

  const queryReply = await send({
    id: "smoke-query",
    kind: "renderQuery",
    payload: { data: "https://example.com", query: "size=256&fg=%23ff0000" },
  });
  assert.equal(queryReply.ok, true, `renderQuery failed: ${queryReply.error}`);
  assert.equal(queryReply.value.width, 256);
  assert.equal(queryReply.value.height, 256);
  assert.equal(queryReply.value.canonicalQuery, "size=256&fg=%23FF0000");
  assert.match(queryReply.value.svg, /^<svg\b/);
  assert.match(queryReply.value.svg, /#ff0000/i);

  const jsonReply = await send({
    id: "smoke-json",
    kind: "renderJson",
    payload: { data: "hello", design: null },
  });
  assert.equal(jsonReply.ok, true, `renderJson failed: ${jsonReply.error}`);
  assert.equal(jsonReply.value.canonicalQuery, "");
  assert.match(jsonReply.value.svg, /^<svg\b/);

  const emptyDataReply = await send({
    id: "smoke-empty",
    kind: "renderQuery",
    payload: { data: "", query: "" },
  });
  assert.equal(emptyDataReply.ok, false);
  assert.equal(emptyDataReply.value, null);
  assert.ok(emptyDataReply.error.length > 0);
}

// 2. Cloudflare Worker HTTP fetch tests
const assetCalls = [];
const mockEnv = {
  ASSETS: {
    async fetch(request) {
      assetCalls.push(new URL(request.url).pathname);
      return new Response("<html>asset</html>", {
        status: 200,
        headers: { "content-type": "text/html; charset=utf-8" },
      });
    },
  },
};

// GET /api/health
{
  const res = await worker.fetch(new Request("https://qrkr.example/api/health"), mockEnv);
  assert.equal(res.status, 200);
  assert.deepEqual(await res.json(), { ok: true, service: "qrkr" });
}

// GET /api/qr.svg with styling & banner frame
{
  const res = await worker.fetch(
    new Request(
      "https://qrkr.example/api/qr.svg?data=https://example.com&body=dots&fg=%23ff0000&frame=banner&frameText=Scan",
    ),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-type"), "image/svg+xml; charset=utf-8");
  assert.equal(res.headers.get("cache-control"), "public, max-age=31536000, immutable");
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  assert.equal(res.headers.get("x-content-type-options"), "nosniff");
  assert.equal(res.headers.get("content-disposition"), null);
  const svg = await res.text();
  assert.match(svg, /^<svg\b/);
  assert.match(svg, /<\/svg>$/);
  assert.match(svg, /#FF0000/i);
  assert.ok(svg.includes("Scan"), "SVG should contain frameText 'Scan'");
}

// GET /api/qr with alias `d` and `download=1`
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr.svg?data=hello&download=1"),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-type"), "image/svg+xml; charset=utf-8");
  assert.equal(res.headers.get("content-disposition"), 'attachment; filename="qrkr.svg"');
  const svg = await res.text();
  assert.match(svg, /^<svg\b/);
}

// GET /api/qr with `text` alias
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr?text=alias-test"),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.match(await res.text(), /^<svg\b/);
}

// GET /api/qr.svg missing data -> 400 JSON error
{
  const res = await worker.fetch(new Request("https://qrkr.example/api/qr.svg"), mockEnv);
  assert.equal(res.status, 400);
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  const body = await res.json();
  assert.equal(typeof body.error, "string");
  assert.ok(body.error.length > 0);
}

// GET /api/qr.svg invalid query param -> 400 JSON error
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr.svg?data=hello&body=not-a-shape"),
    mockEnv,
  );
  assert.equal(res.status, 400);
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  const body = await res.json();
  assert.ok(body.error.length > 0);
}

// POST /api/qr with JSON { data, design } -> 200 image/svg+xml
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr", {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        data: "https://example.com",
        design: { body: "dots", fg: "#0055FF", frame: "banner", frameText: "Scan Me" },
      }),
    }),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-type"), "image/svg+xml; charset=utf-8");
  assert.equal(res.headers.get("cache-control"), "no-store");
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  assert.equal(res.headers.get("x-content-type-options"), "nosniff");
  const svg = await res.text();
  assert.match(svg, /^<svg\b/);
  assert.match(svg, /#0055FF/i);
  assert.ok(svg.includes("Scan Me"));
}

// POST /api/qr.svg with download=true and no design field
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr.svg?download=true", {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ data: "hello" }),
    }),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-disposition"), 'attachment; filename="qrkr.svg"');
  assert.match(await res.text(), /^<svg\b/);
}

// POST /api/qr with invalid JSON -> 400 JSON error
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr", {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: "{not valid json",
    }),
    mockEnv,
  );
  assert.equal(res.status, 400);
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  const body = await res.json();
  assert.equal(typeof body.error, "string");
  assert.ok(body.error.length > 0);
}

// POST /api/qr with missing data -> 400 JSON error
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr", {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ design: { fg: "#000000" } }),
    }),
    mockEnv,
  );
  assert.equal(res.status, 400);
  const body = await res.json();
  assert.ok(body.error.length > 0);
}

// OPTIONS /api/qr -> 204 with CORS headers
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr", { method: "OPTIONS" }),
    mockEnv,
  );
  assert.equal(res.status, 204);
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  assert.equal(res.headers.get("access-control-allow-methods"), "GET, POST, OPTIONS");
  assert.equal(res.headers.get("access-control-allow-headers"), "content-type");
}

// Non-API path `/` -> delegates to env.ASSETS.fetch
{
  const res = await worker.fetch(new Request("https://qrkr.example/"), mockEnv);
  assert.equal(res.status, 200);
  assert.equal(await res.text(), "<html>asset</html>");
  assert.deepEqual(assetCalls, ["/"]);
}

const PNG_MAGIC = new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]);
function assertValidPng(bytes, label) {
  assert.ok(bytes.length > 100, `${label}: expected non-trivial PNG size, got ${bytes.length}`);
  assert.deepEqual(bytes.subarray(0, 8), PNG_MAGIC, `${label}: invalid PNG magic bytes`);
}

// 3. Server-side PNG rasterization tests
// GET /api/qr.png?data=https://example.com&body=dots&fg=%23ff0000
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr.png?data=https://example.com&body=dots&fg=%23ff0000"),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-type"), "image/png");
  assert.equal(res.headers.get("cache-control"), "public, max-age=31536000, immutable");
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  assert.equal(res.headers.get("x-content-type-options"), "nosniff");
  assert.match(res.headers.get("etag") ?? "", /^"qrkr-[0-9a-f]{32}"$/);
  const bytes = new Uint8Array(await res.arrayBuffer());
  assertValidPng(bytes, "GET /api/qr.png");
}

// GET /api/qr?data=hello&format=png&download=1
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr?data=hello&format=png&download=1"),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-type"), "image/png");
  assert.equal(res.headers.get("content-disposition"), 'attachment; filename="qrkr.png"');
  const bytes = new Uint8Array(await res.arrayBuffer());
  assertValidPng(bytes, "GET /api/qr?format=png&download=1");
}

// POST /api/qr.png with JSON { data, design }
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr.png", {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        data: "https://example.com",
        design: { body: "dots", fg: "#0055FF", size: 256 },
      }),
    }),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-type"), "image/png");
  assert.equal(res.headers.get("cache-control"), "no-store");
  assert.equal(res.headers.get("access-control-allow-origin"), "*");
  assert.match(res.headers.get("etag") ?? "", /^"qrkr-[0-9a-f]{32}"$/);
  const bytes = new Uint8Array(await res.arrayBuffer());
  assertValidPng(bytes, "POST /api/qr.png");
}

// POST /api/qr with body.format === "png"
{
  const res = await worker.fetch(
    new Request("https://qrkr.example/api/qr", {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({
        data: "https://example.com",
        format: "png",
        design: { size: 128 },
      }),
    }),
    mockEnv,
  );
  assert.equal(res.status, 200);
  assert.equal(res.headers.get("content-type"), "image/png");
  const bytes = new Uint8Array(await res.arrayBuffer());
  assertValidPng(bytes, "POST /api/qr format=png");
}

// 4. Canonical immutable caching tests with in-memory mock cache
{
  const store = new Map();
  const mockCache = {
    async match(req) {
      const key = typeof req === "string" ? req : req.url;
      const entry = store.get(key);
      if (!entry) return undefined;
      return new Response(entry.body.slice(), {
        status: entry.status,
        headers: new Headers(entry.headers),
      });
    },
    async put(req, res) {
      const key = typeof req === "string" ? req : req.url;
      const body = new Uint8Array(await res.arrayBuffer());
      store.set(key, {
        status: res.status,
        headers: Array.from(res.headers.entries()),
        body,
      });
    },
  };
  const cachedEnv = { ...mockEnv, CACHE: mockCache };
  const waitUntilPromises = [];
  const mockCtx = {
    waitUntil(promise) {
      waitUntilPromises.push(promise);
    },
  };

  // First request -> MISS
  const res1 = await worker.fetch(
    new Request("https://qrkr.example/api/qr.png?fg=%23ff0000&data=https://example.com&body=dots"),
    cachedEnv,
    mockCtx,
  );
  await Promise.all(waitUntilPromises.splice(0));
  assert.equal(res1.status, 200);
  assert.equal(res1.headers.get("x-cache"), "MISS");
  assert.equal(res1.headers.get("content-disposition"), null);
  const etag1 = res1.headers.get("etag");
  assert.match(etag1 ?? "", /^"qrkr-[0-9a-f]{32}"$/);
  const bytes1 = new Uint8Array(await res1.arrayBuffer());
  assertValidPng(bytes1, "cache MISS");
  assert.equal(store.size, 1, "cache should store exactly one canonical entry");

  // Second request: reordered params, uppercase hex, explicit default size=512 -> HIT, identical ETag
  const res2 = await worker.fetch(
    new Request(
      "https://qrkr.example/api/qr.png?body=dots&size=512&data=https://example.com&fg=%23FF0000",
    ),
    cachedEnv,
    mockCtx,
  );
  assert.equal(res2.status, 200);
  assert.equal(res2.headers.get("x-cache"), "HIT");
  assert.equal(res2.headers.get("etag"), etag1);
  assert.equal(res2.headers.get("cache-control"), "public, max-age=31536000, immutable");
  assert.equal(res2.headers.get("content-disposition"), null);
  const bytes2 = new Uint8Array(await res2.arrayBuffer());
  assert.deepEqual(bytes2, bytes1, "cached PNG bytes must match");

  // Third request: If-None-Match -> 304 Not Modified
  const res3 = await worker.fetch(
    new Request(
      "https://qrkr.example/api/qr.png?body=dots&size=512&data=https://example.com&fg=%23FF0000",
      { headers: { "if-none-match": etag1 } },
    ),
    cachedEnv,
    mockCtx,
  );
  assert.equal(res3.status, 304);
  assert.equal(res3.headers.get("etag"), etag1);
  assert.equal(res3.headers.get("cache-control"), "public, max-age=31536000, immutable");
  assert.equal(res3.headers.get("access-control-allow-origin"), "*");
  assert.equal(await res3.text(), "");

  // Fourth request: download=1 on same generation -> HIT + Content-Disposition
  const res4 = await worker.fetch(
    new Request(
      "https://qrkr.example/api/qr.png?fg=%23ff0000&data=https://example.com&body=dots&download=1",
    ),
    cachedEnv,
    mockCtx,
  );
  assert.equal(res4.status, 200);
  assert.equal(res4.headers.get("x-cache"), "HIT");
  assert.equal(res4.headers.get("etag"), etag1);
  assert.equal(res4.headers.get("content-disposition"), 'attachment; filename="qrkr.png"');
  const bytes4 = new Uint8Array(await res4.arrayBuffer());
  assert.deepEqual(bytes4, bytes1);
}

// 5. Embedded static assets fallback tests (no env.ASSETS)
{
  // Default dev worker with no ASSETS returns 404 for unknown paths
  const devUnknown = await worker.fetch(new Request("https://qrkr.example/unknown"), {});
  assert.equal(devUnknown.status, 404);

  const releaseWorker = createWorker(embeddedAssets);

  // GET / -> 200 text/html with no-cache
  const rootRes = await releaseWorker.fetch(new Request("https://qrkr.example/"), {});
  assert.equal(rootRes.status, 200);
  assert.equal(rootRes.headers.get("content-type"), "text/html; charset=utf-8");
  assert.equal(rootRes.headers.get("cache-control"), "no-cache");
  assert.equal(rootRes.headers.get("x-content-type-options"), "nosniff");
  const html = await rootRes.text();
  assert.match(html, /<!doctype html>/i);
  assert.ok(html.includes("<title>qrkr"));

  // HEAD / -> 200 empty body
  const headRes = await releaseWorker.fetch(
    new Request("https://qrkr.example/", { method: "HEAD" }),
    {},
  );
  assert.equal(headRes.status, 200);
  assert.equal(headRes.headers.get("content-type"), "text/html; charset=utf-8");
  assert.equal(await headRes.text(), "");

  // POST / -> 405
  const postRes = await releaseWorker.fetch(
    new Request("https://qrkr.example/", { method: "POST" }),
    {},
  );
  assert.equal(postRes.status, 405);

  // Static asset routes & headers
  const expectedAssets = [
    ["/index.html", "text/html; charset=utf-8", "no-cache"],
    ["/styles.css", "text/css; charset=utf-8", "public, max-age=3600"],
    ["/favicon.svg", "image/svg+xml; charset=utf-8", "public, max-age=3600"],
    ["/site.webmanifest", "application/manifest+json; charset=utf-8", "public, max-age=3600"],
    ["/elm.js", "application/javascript; charset=utf-8", "public, max-age=3600"],
    ["/app.js", "application/javascript; charset=utf-8", "public, max-age=3600"],
  ];
  for (const [route, contentType, cacheControl] of expectedAssets) {
    const res = await releaseWorker.fetch(new Request(`https://qrkr.example${route}`), {});
    assert.equal(res.status, 200, `${route} should return 200`);
    assert.equal(res.headers.get("content-type"), contentType, `${route} content-type`);
    assert.equal(res.headers.get("cache-control"), cacheControl, `${route} cache-control`);
    const body = await res.text();
    assert.ok(body.length > 0, `${route} should have non-empty body`);
    if (route === "/site.webmanifest") {
      const manifest = JSON.parse(body);
      assert.equal(manifest.short_name, "qrkr");
      assert.ok(Array.isArray(manifest.icons) && manifest.icons.length >= 2);
    }
  }

  // Binary PNG static assets
  const expectedPngAssets = [
    "/favicon-32x32.png",
    "/apple-touch-icon.png",
    "/favicon-192x192.png",
    "/favicon-512x512.png",
    "/og-image.png",
  ];
  for (const route of expectedPngAssets) {
    const res = await releaseWorker.fetch(new Request(`https://qrkr.example${route}`), {});
    assert.equal(res.status, 200, `${route} should return 200`);
    assert.equal(res.headers.get("content-type"), "image/png", `${route} content-type`);
    assert.equal(res.headers.get("cache-control"), "public, max-age=3600", `${route} cache-control`);
    const bytes = new Uint8Array(await res.arrayBuffer());
    assertValidPng(bytes, `embedded ${route}`);
    if (route === "/og-image.png") {
      assert.ok(
        bytes.length < 300 * 1024,
        `embedded /og-image.png must be < 300 KB, got ${bytes.length} bytes`,
      );
    }
  }

  // Unknown path -> 404
  const unknownRes = await releaseWorker.fetch(new Request("https://qrkr.example/unknown"), {});
  assert.equal(unknownRes.status, 404);
}

// 6. Verify public/elm.js executes cleanly in browser-like global scope
{
  const vm = await import("node:vm");
  const rootDir = path.resolve(import.meta.dirname, "..");
  const elmUiCode = fs.readFileSync(path.join(rootDir, "public/elm.js"), "utf8");
  const sandbox = { console, setTimeout, clearTimeout };
  sandbox.globalThis = sandbox;
  sandbox.window = sandbox;
  vm.runInNewContext(elmUiCode, sandbox);
  assert.equal(typeof sandbox.Elm?.Ui?.Main?.init, "function", "public/elm.js must expose Elm.Ui.Main.init");
}

// 7. Verify dist/worker.mjs & dist/resvg.wasm if release bundle exists
{
  const rootDir = path.resolve(import.meta.dirname, "..");
  const distWorkerPath = path.join(rootDir, "dist/worker.mjs");
  const distWasmPath = path.join(rootDir, "dist/resvg.wasm");
  if (fs.existsSync(distWorkerPath)) {
    const code = fs.readFileSync(distWorkerPath, "utf8");
    assert.ok(!/["']node:/.test(code), "dist/worker.mjs must not contain node: imports");
    assert.match(code, /from\s*["']\.\/resvg\.wasm["']/, "dist/worker.mjs must import ./resvg.wasm");
    const wasm = fs.readFileSync(distWasmPath);
    assert.deepEqual(
      wasm.subarray(0, 4),
      Buffer.from([0x00, 0x61, 0x73, 0x6d]),
      "dist/resvg.wasm must be a valid WebAssembly binary",
    );
  }
}

console.log("Elm worker module, PNG rasterization, canonical caching, embedded assets, and HTTP API smoke tests passed");
