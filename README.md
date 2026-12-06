# qrkr

A customizable QR code generator: an Elm web app and SVG/PNG image API served by one Cloudflare Worker.

## Features

- **Pure Elm QR encoder** (ISO/IEC 18004, versions 1–40, ECC L/M/Q/H, Numeric/Alphanumeric/Byte + UTF-8, 8-mask scoring).
- **11 content types**: URL, Text, Email, Phone, SMS, Wi-Fi, vCard, MeCard, Geo, Event, Bitcoin.
- **Customizable SVG renderer**: 11 dot shapes, 6 eye-frame shapes, 7 eye-ball shapes, solid/linear/radial gradients, custom eye colors, transparent backgrounds, logo embedding with excavation, and 4 frame styles.
- **Edge SVG & PNG API**:
  - `GET /api/qr.svg?data=...` / `GET /api/qr.png?data=...` (or `/api/qr?format=svg|png`)
  - `POST /api/qr.svg` / `POST /api/qr.png` with JSON `{ "data": "...", "design": { ... } }`
  - Server-side PNG rasterization via `@resvg/resvg-wasm`
  - Canonical `ETag` + `Cache-Control: public, max-age=31536000, immutable` edge caching (`If-None-Match` → `304`, shared cache entries across equivalent parameter orders and `?download=1`)

## Development

Use Node.js 26 and npm. Elm 0.19.2, Elm Test, Elm Format, esbuild, `@resvg/resvg-wasm`, and Wrangler are installed as project dependencies.

```sh
npm ci
npm test
npm run build
```

`npm run dev` watches `src/` and rebuilds the Elm outputs. After a build, run `npx wrangler dev` to serve the UI and Worker locally.

To deploy to Cloudflare Workers:

```sh
npm run deploy
```

## Licence

AGPL-3.0-only. Copyright (C) 2026 ananthb. See [LICENSE](LICENSE).
