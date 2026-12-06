import { spawn } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import zlib from "node:zlib";
import * as esbuild from "esbuild";
import { rasterizeSvgToPng } from "../worker/raster.js";

const root = path.resolve(import.meta.dirname, "..");
const args = process.argv.slice(2);
const watch = args.includes("--watch");
const target =
  args.find((arg) => arg === "ui" || arg === "worker" || arg === "release") ?? "all";

const STATIC_ASSETS = [
  {
    route: "/index.html",
    file: "public/index.html",
    contentType: "text/html; charset=utf-8",
    cacheControl: "no-cache",
  },
  {
    route: "/styles.css",
    file: "public/styles.css",
    contentType: "text/css; charset=utf-8",
    cacheControl: "public, max-age=3600",
  },
  {
    route: "/favicon.svg",
    file: "public/favicon.svg",
    contentType: "image/svg+xml; charset=utf-8",
    cacheControl: "public, max-age=3600",
  },
  {
    route: "/site.webmanifest",
    file: "public/site.webmanifest",
    contentType: "application/manifest+json; charset=utf-8",
    cacheControl: "public, max-age=3600",
  },
  {
    route: "/favicon-32x32.png",
    file: "public/favicon-32x32.png",
    contentType: "image/png",
    cacheControl: "public, max-age=3600",
    binary: true,
  },
  {
    route: "/apple-touch-icon.png",
    file: "public/apple-touch-icon.png",
    contentType: "image/png",
    cacheControl: "public, max-age=3600",
    binary: true,
  },
  {
    route: "/favicon-192x192.png",
    file: "public/favicon-192x192.png",
    contentType: "image/png",
    cacheControl: "public, max-age=3600",
    binary: true,
  },
  {
    route: "/favicon-512x512.png",
    file: "public/favicon-512x512.png",
    contentType: "image/png",
    cacheControl: "public, max-age=3600",
    binary: true,
  },
  {
    route: "/og-image.png",
    file: "public/og-image.png",
    contentType: "image/png",
    cacheControl: "public, max-age=3600",
    binary: true,
  },
  {
    route: "/elm.js",
    file: "public/elm.js",
    contentType: "application/javascript; charset=utf-8",
    cacheControl: "public, max-age=3600",
  },
  {
    route: "/app.js",
    file: "public/app.js",
    contentType: "application/javascript; charset=utf-8",
    cacheControl: "public, max-age=3600",
  },
];

function run(command, commandArgs) {
  return new Promise((resolve, reject) => {
    const child = spawn(command, commandArgs, {
      cwd: root,
      stdio: "inherit",
      env: process.env,
    });
    child.once("error", reject);
    child.once("exit", (code, signal) => {
      if (code === 0) resolve();
      else reject(new Error(`${command} exited with ${code ?? signal}`));
    });
  });
}

const ICON_OUTPUTS = [
  { source: "public/favicon.svg", out: "public/favicon-32x32.png", width: 32 },
  { source: "public/favicon.svg", out: "public/apple-touch-icon.png", width: 180 },
  { source: "public/favicon.svg", out: "public/favicon-192x192.png", width: 192 },
  { source: "public/favicon.svg", out: "public/favicon-512x512.png", width: 512 },
  { source: "public/og-image.svg", out: "public/og-image.png", width: 1200 },
];

const PNG_SIGNATURE = Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]);
const CRC32_TABLE = new Uint32Array(256);
for (let i = 0; i < 256; i++) {
  let c = i;
  for (let k = 0; k < 8; k++) {
    c = c & 1 ? 0xedb88320 ^ (c >>> 1) : c >>> 1;
  }
  CRC32_TABLE[i] = c >>> 0;
}

function crc32(buf) {
  let c = 0xffffffff;
  for (let i = 0; i < buf.length; i++) {
    c = CRC32_TABLE[(c ^ buf[i]) & 0xff] ^ (c >>> 8);
  }
  return (c ^ 0xffffffff) >>> 0;
}

function pngChunk(type, data) {
  const typeBuf = Buffer.from(type, "ascii");
  const lenBuf = Buffer.alloc(4);
  lenBuf.writeUInt32BE(data.length, 0);
  const body = Buffer.concat([typeBuf, data]);
  const crcBuf = Buffer.alloc(4);
  crcBuf.writeUInt32BE(crc32(body), 0);
  return Buffer.concat([lenBuf, body, crcBuf]);
}

// Re-encode an 8-bit RGBA PNG from resvg into a compact <=256-color indexed PNG
// while preserving exact flat fill colors and alpha transparency.
function optimizePng(pngBytes) {
  const buf = Buffer.from(pngBytes);
  let pos = 8;
  let width = 0;
  let height = 0;
  let bitDepth = 0;
  let colorType = 0;
  const idats = [];

  while (pos < buf.length) {
    const len = buf.readUInt32BE(pos);
    const type = buf.subarray(pos + 4, pos + 8).toString("ascii");
    const data = buf.subarray(pos + 8, pos + 8 + len);
    if (type === "IHDR") {
      width = data.readUInt32BE(0);
      height = data.readUInt32BE(4);
      bitDepth = data[8];
      colorType = data[9];
    } else if (type === "IDAT") {
      idats.push(data);
    }
    pos += 12 + len;
  }

  if (bitDepth !== 8 || colorType !== 6 || width === 0 || height === 0) {
    return buf;
  }

  const raw = zlib.inflateSync(Buffer.concat(idats));
  const bpp = 4;
  const stride = width * bpp;
  const pixels = Buffer.alloc(width * height * 4);

  for (let y = 0; y < height; y++) {
    const filter = raw[y * (stride + 1)];
    const rowIn = raw.subarray(y * (stride + 1) + 1, (y + 1) * (stride + 1));
    const rowOut = pixels.subarray(y * stride, (y + 1) * stride);
    const prev = y > 0 ? pixels.subarray((y - 1) * stride, y * stride) : null;
    for (let i = 0; i < stride; i++) {
      const a = i >= bpp ? rowOut[i - bpp] : 0;
      const b = prev ? prev[i] : 0;
      const c = prev && i >= bpp ? prev[i - bpp] : 0;
      let val = rowIn[i];
      if (filter === 1) val = (val + a) & 255;
      else if (filter === 2) val = (val + b) & 255;
      else if (filter === 3) val = (val + ((a + b) >> 1)) & 255;
      else if (filter === 4) {
        const p = a + b - c;
        const pa = Math.abs(p - a);
        const pb = Math.abs(p - b);
        const pc = Math.abs(p - c);
        val = (val + (pa <= pb && pa <= pc ? a : pb <= pc ? b : c)) & 255;
      }
      rowOut[i] = val;
    }
  }

  // Pick the finest quantization shift (0..5) whose unique bucket count fits in 64 palette entries.
  let chosenShift = 5;
  for (let shift = 0; shift <= 5; shift++) {
    const seen = new Set();
    let fits = true;
    for (let i = 0; i < pixels.length; i += 4) {
      const key =
        ((pixels[i] >> shift) << 24) |
        ((pixels[i + 1] >> shift) << 16) |
        ((pixels[i + 2] >> shift) << 8) |
        (pixels[i + 3] >> shift);
      seen.add(key);
      if (seen.size > 64) {
        fits = false;
        break;
      }
    }
    if (fits) {
      chosenShift = shift;
      break;
    }
  }

  // Build palette using the most frequent exact RGBA color in each bucket so flat fills stay exact.
  const buckets = new Map();
  const bucketKeys = new Int32Array(width * height);
  for (let p = 0; p < width * height; p++) {
    const off = p * 4;
    const r = pixels[off];
    const g = pixels[off + 1];
    const b = pixels[off + 2];
    const a = pixels[off + 3];
    const bKey =
      ((r >> chosenShift) << 24) |
      ((g >> chosenShift) << 16) |
      ((b >> chosenShift) << 8) |
      (a >> chosenShift);
    bucketKeys[p] = bKey;

    let bucket = buckets.get(bKey);
    if (!bucket) {
      bucket = { counts: new Map() };
      buckets.set(bKey, bucket);
    }
    const exactKey = (((r << 24) | (g << 16) | (b << 8) | a) >>> 0);
    bucket.counts.set(exactKey, (bucket.counts.get(exactKey) ?? 0) + 1);
  }

  const paletteEntries = [];
  const bucketToIndex = new Map();
  for (const [bKey, bucket] of buckets.entries()) {
    let bestExact = 0;
    let bestCount = -1;
    for (const [exactKey, count] of bucket.counts.entries()) {
      if (count > bestCount) {
        bestCount = count;
        bestExact = exactKey;
      }
    }
    bucketToIndex.set(bKey, paletteEntries.length);
    paletteEntries.push([
      (bestExact >>> 24) & 255,
      (bestExact >>> 16) & 255,
      (bestExact >>> 8) & 255,
      bestExact & 255,
    ]);
  }

  const scanNone = Buffer.alloc(height * (width + 1));
  const scanSub = Buffer.alloc(height * (width + 1));
  const scanUp = Buffer.alloc(height * (width + 1));
  for (let y = 0; y < height; y++) {
    const rowStart = y * (width + 1);
    scanNone[rowStart] = 0;
    scanSub[rowStart] = 1;
    scanUp[rowStart] = 2;
    let prevIdx = 0;
    for (let x = 0; x < width; x++) {
      const idx = bucketToIndex.get(bucketKeys[y * width + x]);
      const upIdx = y > 0 ? bucketToIndex.get(bucketKeys[(y - 1) * width + x]) : 0;
      scanNone[rowStart + 1 + x] = idx;
      scanSub[rowStart + 1 + x] = (idx - prevIdx) & 255;
      scanUp[rowStart + 1 + x] = (idx - upIdx) & 255;
      prevIdx = idx;
    }
  }

  const candidates = [
    zlib.deflateSync(scanNone, { level: 9 }),
    zlib.deflateSync(scanSub, { level: 9 }),
    zlib.deflateSync(scanUp, { level: 9 }),
  ];
  candidates.sort((a, b) => a.length - b.length);
  const idatData = candidates[0];

  const ihdr = Buffer.alloc(13);
  ihdr.writeUInt32BE(width, 0);
  ihdr.writeUInt32BE(height, 4);
  ihdr[8] = 8; // bit depth
  ihdr[9] = 3; // indexed color
  ihdr[10] = 0;
  ihdr[11] = 0;
  ihdr[12] = 0;

  const plte = Buffer.alloc(paletteEntries.length * 3);
  let lastAlphaIndex = -1;
  for (let i = 0; i < paletteEntries.length; i++) {
    plte[i * 3] = paletteEntries[i][0];
    plte[i * 3 + 1] = paletteEntries[i][1];
    plte[i * 3 + 2] = paletteEntries[i][2];
    if (paletteEntries[i][3] < 255) {
      lastAlphaIndex = i;
    }
  }

  const chunks = [PNG_SIGNATURE, pngChunk("IHDR", ihdr), pngChunk("PLTE", plte)];
  if (lastAlphaIndex >= 0) {
    const trns = Buffer.alloc(lastAlphaIndex + 1);
    for (let i = 0; i <= lastAlphaIndex; i++) {
      trns[i] = paletteEntries[i][3];
    }
    chunks.push(pngChunk("tRNS", trns));
  }
  chunks.push(pngChunk("IDAT", idatData), pngChunk("IEND", Buffer.alloc(0)));

  const optimized = Buffer.concat(chunks);
  return optimized.length < buf.length ? optimized : buf;
}

async function buildIcons() {
  const svgCache = new Map();
  for (const spec of ICON_OUTPUTS) {
    let svg = svgCache.get(spec.source);
    if (svg == null) {
      svg = fs.readFileSync(path.join(root, spec.source), "utf8");
      svgCache.set(spec.source, svg);
    }
    const png = optimizePng(await rasterizeSvgToPng(svg, spec.width));
    fs.writeFileSync(path.join(root, spec.out), png);
  }
}

async function buildUi() {
  fs.mkdirSync(path.join(root, "public"), { recursive: true });
  fs.mkdirSync(path.join(root, "build"), { recursive: true });
  await buildIcons();
  await run("npx", [
    "elm",
    "make",
    "src/Ui/Main.elm",
    "--output=build/elm-ui.raw.js",
    "--optimize",
  ]);
  const rawUiPath = path.join(root, "build/elm-ui.raw.js");
  const rawUi = fs.readFileSync(rawUiPath, "utf8").trimEnd();
  const uiMarker = "}(this));";
  if (!rawUi.endsWith(uiMarker)) {
    throw new Error("Elm UI output does not end with the expected marker");
  }
  fs.writeFileSync(rawUiPath, `${rawUi.slice(0, -uiMarker.length)}}(globalThis));\n`);
  await esbuild.build({
    entryPoints: [rawUiPath],
    minify: true,
    outfile: path.join(root, "public/elm.js"),
  });
  await esbuild.build({
    entryPoints: [path.join(root, "js/boot.js")],
    bundle: true,
    format: "esm",
    minify: true,
    outfile: path.join(root, "public/app.js"),
  });
}

async function buildWorker() {
  fs.mkdirSync(path.join(root, "build"), { recursive: true });
  await run("npx", [
    "elm",
    "make",
    "src/Worker/Main.elm",
    "--output=build/elm-worker.raw.js",
    "--optimize",
  ]);

  const rawPath = path.join(root, "build/elm-worker.raw.js");
  const outputPath = path.join(root, "build/elm-worker.mjs");
  const raw = fs.readFileSync(rawPath, "utf8").trimEnd();
  const marker = "}(this));";
  if (!raw.endsWith(marker)) {
    throw new Error("Elm worker output does not end with the expected marker");
  }
  const patched = `${raw.slice(0, -marker.length)}}(globalThis));\n`
    + "export const Elm = globalThis.Elm;\n"
    + "export default globalThis.Elm;\n";
  fs.writeFileSync(outputPath, patched);
}

function buildEmbeddedAssets() {
  fs.mkdirSync(path.join(root, "build"), { recursive: true });
  const assets = {};
  for (const entry of STATIC_ASSETS) {
    const filePath = path.join(root, entry.file);
    if (entry.binary) {
      assets[entry.route] = {
        base64: fs.readFileSync(filePath).toString("base64"),
        contentType: entry.contentType,
        cacheControl: entry.cacheControl,
      };
    } else {
      assets[entry.route] = {
        body: fs.readFileSync(filePath, "utf8"),
        contentType: entry.contentType,
        cacheControl: entry.cacheControl,
      };
    }
  }
  fs.writeFileSync(
    path.join(root, "build/embedded-assets.mjs"),
    `export default ${JSON.stringify(assets)};\n`,
  );
}

function formatSize(bytes) {
  return `${bytes} bytes (${(bytes / 1024).toFixed(2)} KiB)`;
}

async function buildRelease() {
  await buildUi();
  await buildWorker();
  buildEmbeddedAssets();

  const distDir = path.join(root, "dist");
  fs.mkdirSync(distDir, { recursive: true });

  const workerDir = path.join(root, "worker");
  const embeddedAssetsPath = path.join(root, "build/embedded-assets.mjs");
  const workerOutPath = path.join(distDir, "worker.mjs");
  const wasmSrcPath = path.join(root, "node_modules/@resvg/resvg-wasm/index_bg.wasm");
  const wasmOutPath = path.join(distDir, "resvg.wasm");

  await esbuild.build({
    entryPoints: [path.join(workerDir, "index.js")],
    bundle: true,
    format: "esm",
    minify: true,
    conditions: ["workerd"],
    outfile: workerOutPath,
    plugins: [
      {
        name: "qrkr-release",
        setup(pluginBuild) {
          pluginBuild.onResolve({ filter: /^\.\/assets\.js$/ }, (resolveArgs) => {
            if (path.resolve(resolveArgs.resolveDir) === workerDir) {
              return { path: embeddedAssetsPath };
            }
            return null;
          });
          pluginBuild.onResolve({ filter: /^@resvg\/resvg-wasm\/index_bg\.wasm$/ }, () => ({
            path: "./resvg.wasm",
            external: true,
          }));
        },
      },
    ],
  });

  fs.copyFileSync(wasmSrcPath, wasmOutPath);

  const workerBuf = fs.readFileSync(workerOutPath);
  const workerCode = workerBuf.toString("utf8");
  if (/["']node:/.test(workerCode)) {
    throw new Error("dist/worker.mjs unexpectedly contains a node: import");
  }
  if (!/from\s*["']\.\/resvg\.wasm["']/.test(workerCode)) {
    throw new Error("dist/worker.mjs does not import ./resvg.wasm");
  }

  const wasmBuf = fs.readFileSync(wasmOutPath);
  const workerGzip = zlib.gzipSync(workerBuf, { level: 9 }).length;
  const wasmGzip = zlib.gzipSync(wasmBuf, { level: 9 }).length;
  const totalRaw = workerBuf.length + wasmBuf.length;
  const totalGzip = workerGzip + wasmGzip;

  console.log(`dist/worker.mjs: ${formatSize(workerBuf.length)}, gzip ${formatSize(workerGzip)}`);
  console.log(`dist/resvg.wasm: ${formatSize(wasmBuf.length)}, gzip ${formatSize(wasmGzip)}`);
  console.log(`release total:   ${formatSize(totalRaw)}, gzip ${formatSize(totalGzip)}`);
}

async function build() {
  if (target === "release") {
    await buildRelease();
    return;
  }

  if (target === "ui" || target === "all") await buildUi();
  if (target === "worker" || target === "all") await buildWorker();
  if (target === "all") buildEmbeddedAssets();

  for (const file of ["public/elm.js", "public/app.js", "build/elm-worker.mjs"]) {
    if (target !== "all" && !file.includes(target === "ui" ? "public/" : "elm-worker")) continue;
    const bytes = fs.statSync(path.join(root, file)).size;
    console.log(`${file}: ${bytes} bytes`);
  }
}

await build();

if (watch) {
  let timer;
  let running = false;
  let queued = false;
  const rebuild = async () => {
    if (running) {
      queued = true;
      return;
    }
    running = true;
    try {
      await build();
    } catch (error) {
      console.error(error.message);
    } finally {
      running = false;
      if (queued) {
        queued = false;
        rebuild();
      }
    }
  };
  fs.watch(path.join(root, "src"), { recursive: true }, () => {
    clearTimeout(timer);
    timer = setTimeout(rebuild, 100);
  });
  console.log("Watching src/ for changes. Run npx wrangler dev in another terminal.");
}
