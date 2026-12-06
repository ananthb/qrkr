import wasmModule from "@resvg/resvg-wasm/index_bg.wasm";

export default async function loadResvgWasm() {
  return wasmModule;
}
