# Kip Playground (WASM)

The playground runs the Rust `kip-playground` binary as a WASI command inside
its browser worker. Rust embeds the standard library and TRmorph dictionary.

## Build

```bash
rustup target add wasm32-wasip1
./playground/build-wasm.sh
```

Serve `playground/dist/` to use the built playground. The build uses `wasm-opt`
when it is available on `PATH`.

## Run locally

```bash
python3 -m http.server --directory playground/dist 8001
```

Open `http://localhost:8001` and use the Run button. Interactive `oku` input
requires cross-origin isolation. To enable it, serve the top-level document
with `Cross-Origin-Opener-Policy: same-origin` and
`Cross-Origin-Embedder-Policy: require-corp`.

## GitHub Pages

The bundled service worker enables cross-origin isolation on GitHub Pages.
Load the page once and let it reload before trying interactive input.
