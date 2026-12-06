import { spawn } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import zlib from "node:zlib";
import * as esbuild from "esbuild";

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

async function buildUi() {
  fs.mkdirSync(path.join(root, "public"), { recursive: true });
  fs.mkdirSync(path.join(root, "build"), { recursive: true });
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
    assets[entry.route] = {
      body: fs.readFileSync(path.join(root, entry.file), "utf8"),
      contentType: entry.contentType,
      cacheControl: entry.cacheControl,
    };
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
