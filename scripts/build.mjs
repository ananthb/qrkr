import { spawn } from "node:child_process";
import fs from "node:fs";
import path from "node:path";

const root = path.resolve(import.meta.dirname, "..");
const args = process.argv.slice(2);
const watch = args.includes("--watch");
const target = args.find((arg) => arg === "ui" || arg === "worker") ?? "all";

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
  await run("npx", [
    "elm",
    "make",
    "src/Ui/Main.elm",
    "--output=public/elm.js",
    "--optimize",
  ]);
  await run("npx", [
    "esbuild",
    "js/boot.js",
    "--bundle",
    "--format=esm",
    "--minify",
    "--outfile=public/app.js",
  ]);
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

async function build() {
  if (target === "ui" || target === "all") await buildUi();
  if (target === "worker" || target === "all") await buildWorker();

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
