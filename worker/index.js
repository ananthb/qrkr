import Elm from "../build/elm-worker.mjs";
import embeddedAssets from "./assets.js";
import { rasterizeSvgToPng } from "./raster.js";

const IMMUTABLE_CACHE_CONTROL = "public, max-age=31536000, immutable";

const CORS_HEADERS = {
  "access-control-allow-origin": "*",
  "access-control-allow-methods": "GET, POST, OPTIONS",
  "access-control-allow-headers": "content-type",
};

const TEXT_ENCODER = new TextEncoder();

let app;
const pending = new Map();

function elmApp() {
  if (!app) {
    app = Elm.Worker.Main.init();
    app.ports.response.subscribe((reply) => {
      const resolve = pending.get(reply.id);
      if (resolve) {
        pending.delete(reply.id);
        resolve(reply);
      }
    });
  }
  return app;
}

function roundTrip(value) {
  const worker = elmApp();
  return new Promise((resolve) => {
    pending.set(value.id, resolve);
    worker.ports.request.send(value);
  });
}

function jsonResponse(body, status = 200) {
  return Response.json(body, {
    status,
    headers: {
      "content-type": "application/json; charset=utf-8",
      "access-control-allow-origin": "*",
    },
  });
}

function isDownloadRequested(url) {
  const download = url.searchParams.get("download");
  return download === "1" || download === "true";
}

function resolveFormat(pathname, queryFormat, bodyFormat) {
  if (pathname === "/api/qr.png") {
    return { ok: true, format: "png" };
  }
  const raw = queryFormat ?? bodyFormat;
  if (raw == null || raw === "") {
    return { ok: true, format: "svg" };
  }
  if (typeof raw !== "string") {
    return { ok: false, error: "Invalid 'format'; expected 'svg' or 'png'" };
  }
  const normalized = raw.trim().toLowerCase();
  if (normalized === "svg" || normalized === "png") {
    return { ok: true, format: normalized };
  }
  return { ok: false, error: `Unsupported format '${raw}'; expected 'svg' or 'png'` };
}

function contentTypeFor(format) {
  return format === "png" ? "image/png" : "image/svg+xml; charset=utf-8";
}

async function computeGenerationKey(format, data, canonicalQuery) {
  const input = `v1|${format}|${data}|${canonicalQuery}`;
  const digest = await crypto.subtle.digest("SHA-256", TEXT_ENCODER.encode(input));
  const bytes = new Uint8Array(digest);
  let hashHex = "";
  for (let i = 0; i < bytes.length; i++) {
    hashHex += bytes[i].toString(16).padStart(2, "0");
  }
  const etag = `"qrkr-${hashHex.slice(0, 32)}"`;
  const cacheKey = new Request(`https://cache.qrkr.internal/v1/${format}/${hashHex}`, {
    method: "GET",
  });
  return { hashHex, etag, cacheKey };
}

function matchesIfNoneMatch(headerValue, etag) {
  if (!headerValue) return false;
  const trimmed = headerValue.trim();
  if (trimmed === "*") return true;
  return trimmed
    .split(",")
    .map((part) => part.trim().replace(/^W\//i, ""))
    .includes(etag);
}

function imageHeaders({ format, cacheControl, etag, download, cacheStatus }) {
  const headers = {
    ...CORS_HEADERS,
    "content-type": contentTypeFor(format),
    "cache-control": cacheControl,
    etag,
    "x-content-type-options": "nosniff",
  };
  if (cacheStatus) {
    headers["x-cache"] = cacheStatus;
  }
  if (download) {
    headers["content-disposition"] = `attachment; filename="qrkr.${format}"`;
  }
  return headers;
}

function getEdgeCache(env) {
  return env?.CACHE ?? globalThis.caches?.default ?? null;
}

async function handleGetQr(request, url, env, ctx) {
  const formatResult = resolveFormat(url.pathname, url.searchParams.get("format"), null);
  if (!formatResult.ok) {
    return jsonResponse({ error: formatResult.error }, 400);
  }
  const { format } = formatResult;

  const data =
    url.searchParams.get("data") ??
    url.searchParams.get("text") ??
    url.searchParams.get("d");
  if (!data) {
    return jsonResponse({ error: "Missing 'data' query parameter" }, 400);
  }

  const query = url.search.slice(1);
  const canonicalReply = await roundTrip({
    id: crypto.randomUUID(),
    kind: "canonicalQuery",
    payload: { query },
  });
  if (!canonicalReply.ok) {
    return jsonResponse({ error: canonicalReply.error }, 400);
  }

  const { etag, cacheKey } = await computeGenerationKey(
    format,
    data,
    canonicalReply.value.canonicalQuery,
  );

  if (matchesIfNoneMatch(request.headers.get("if-none-match"), etag)) {
    return new Response(null, {
      status: 304,
      headers: {
        ...CORS_HEADERS,
        etag,
        "cache-control": IMMUTABLE_CACHE_CONTROL,
      },
    });
  }

  const download = isDownloadRequested(url);
  const cache = getEdgeCache(env);

  if (cache) {
    const cached = await cache.match(cacheKey);
    if (cached) {
      return new Response(cached.body, {
        status: 200,
        headers: imageHeaders({
          format,
          cacheControl: IMMUTABLE_CACHE_CONTROL,
          etag,
          download,
          cacheStatus: "HIT",
        }),
      });
    }
  }

  const reply = await roundTrip({
    id: crypto.randomUUID(),
    kind: "renderQuery",
    payload: { data, query },
  });
  if (!reply.ok) {
    return jsonResponse({ error: reply.error }, 400);
  }

  const body =
    format === "png"
      ? await rasterizeSvgToPng(reply.value.svg, reply.value.width)
      : reply.value.svg;

  const baseResponse = new Response(body, {
    status: 200,
    headers: imageHeaders({
      format,
      cacheControl: IMMUTABLE_CACHE_CONTROL,
      etag,
      download: false,
    }),
  });

  if (cache) {
    const putPromise = cache.put(cacheKey, baseResponse.clone());
    if (ctx?.waitUntil) {
      ctx.waitUntil(putPromise);
    } else {
      await putPromise;
    }
  }

  const responseHeaders = new Headers(baseResponse.headers);
  responseHeaders.set("x-cache", "MISS");
  if (download) {
    responseHeaders.set("content-disposition", `attachment; filename="qrkr.${format}"`);
  }

  return new Response(baseResponse.body, {
    status: 200,
    headers: responseHeaders,
  });
}

async function handlePostQr(request, url) {
  let body;
  try {
    body = await request.json();
  } catch {
    return jsonResponse({ error: "Invalid JSON body" }, 400);
  }

  if (!body || typeof body !== "object" || Array.isArray(body)) {
    return jsonResponse({ error: "Request body must be a JSON object" }, 400);
  }

  if (typeof body.data !== "string" || body.data.length === 0) {
    return jsonResponse({ error: "Missing or invalid 'data' field" }, 400);
  }

  const formatResult = resolveFormat(url.pathname, url.searchParams.get("format"), body.format);
  if (!formatResult.ok) {
    return jsonResponse({ error: formatResult.error }, 400);
  }
  const { format } = formatResult;

  const reply = await roundTrip({
    id: crypto.randomUUID(),
    kind: "renderJson",
    payload: { data: body.data, design: body.design ?? null },
  });

  if (!reply.ok) {
    return jsonResponse({ error: reply.error }, 400);
  }

  const { etag } = await computeGenerationKey(
    format,
    body.data,
    reply.value.canonicalQuery,
  );

  const payload =
    format === "png"
      ? await rasterizeSvgToPng(reply.value.svg, reply.value.width)
      : reply.value.svg;

  return new Response(payload, {
    status: 200,
    headers: imageHeaders({
      format,
      cacheControl: "no-store",
      etag,
      download: isDownloadRequested(url),
    }),
  });
}

function serveEmbeddedAsset(request, url, assets) {
  const key = url.pathname === "/" ? "/index.html" : url.pathname;
  const asset = Object.hasOwn(assets, key) ? assets[key] : null;
  if (!asset) {
    return new Response("Not Found", {
      status: 404,
      headers: { "content-type": "text/plain; charset=utf-8" },
    });
  }
  if (request.method !== "GET" && request.method !== "HEAD") {
    return new Response("Method Not Allowed", {
      status: 405,
      headers: {
        "content-type": "text/plain; charset=utf-8",
        allow: "GET, HEAD",
      },
    });
  }
  let body = null;
  if (request.method !== "HEAD") {
    body =
      asset.base64 != null
        ? Uint8Array.from(atob(asset.base64), (c) => c.charCodeAt(0))
        : asset.body;
  }
  return new Response(body, {
    status: 200,
    headers: {
      "content-type": asset.contentType,
      "cache-control": asset.cacheControl,
      "x-content-type-options": "nosniff",
    },
  });
}

export function createWorker(assets = embeddedAssets) {
  return {
    async fetch(request, env, ctx) {
      const url = new URL(request.url);

      if (request.method === "OPTIONS" && url.pathname.startsWith("/api/")) {
        return new Response(null, { status: 204, headers: CORS_HEADERS });
      }

      if (url.pathname === "/api/health" && request.method === "GET") {
        return jsonResponse({ ok: true, service: "qrkr" }, 200);
      }

      if (
        url.pathname === "/api/qr" ||
        url.pathname === "/api/qr.svg" ||
        url.pathname === "/api/qr.png"
      ) {
        if (request.method === "GET") {
          return handleGetQr(request, url, env, ctx);
        }
        if (request.method === "POST") {
          return handlePostQr(request, url);
        }
        return jsonResponse({ error: "Method not allowed" }, 405);
      }

      if (env?.ASSETS) {
        return env.ASSETS.fetch(request);
      }

      return serveEmbeddedAsset(request, url, assets);
    },
  };
}

export default createWorker();
