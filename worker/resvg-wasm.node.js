import { readFile } from "node:fs/promises";
import { createRequire } from "node:module";

const require = createRequire(import.meta.url);

export default async function loadResvgWasm() {
  return readFile(require.resolve("@resvg/resvg-wasm/index_bg.wasm"));
}
