# Portable actor from a WebAssembly host

The WebAssembly export `dispatch` uses the portable counter’s `Add`
handler and the same decoder as the three-wire test. Its `u64` input holds one tag byte
(`0xa5`) followed by a little-endian `u32` delta. The current count is a
separate scalar input and the updated count is the scalar result, so a host can
carry state between calls without importing Ethereum behavior. `host.mjs` uses
the repository's plain JavaScript Wasm host for Fe's `__fe_revert` import.

Run these commands from this directory with Fe and Node.js on the path.

```sh
fe build --backend wasm --emit wasm --out-dir /tmp/actor-wasm-host-out .
node host.mjs /tmp/actor-wasm-host-out/actor_wasm_host.wasm
```

The host checks two additions through the same exported function and verifies
that an unknown tag or an extra byte leaves the state unchanged. A separate
call checks all four bytes of the delta.
