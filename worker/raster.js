import { initWasm, Resvg } from "@resvg/resvg-wasm";
import loadResvgWasm from "#resvg-wasm";

let initPromise = null;

function ensureInitialized() {
  if (!initPromise) {
    initPromise = Promise.resolve()
      .then(() => loadResvgWasm())
      .then((wasm) => initWasm(wasm))
      .catch((error) => {
        initPromise = null;
        throw error;
      });
  }
  return initPromise;
}

export async function rasterizeSvgToPng(svg, width) {
  await ensureInitialized();

  const options = {
    font: { loadSystemFonts: false },
  };
  if (Number.isFinite(width) && width > 0) {
    options.fitTo = { mode: "width", value: Math.round(width) };
  }

  const resvg = new Resvg(svg, options);
  try {
    const rendered = resvg.render();
    try {
      return rendered.asPng();
    } finally {
      rendered.free();
    }
  } finally {
    resvg.free();
  }
}
