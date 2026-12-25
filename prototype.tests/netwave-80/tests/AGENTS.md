# Netwave 80 Test Instructions

Run commands from the repository root.

- Install with `npm install --prefix prototype.tests/netwave-80`.
- Run with `npm test --prefix prototype.tests/netwave-80`.
- The tests need no internet and no fixtures.
- A local server gives endless 1 kHz tones: `/cors` permits audio processing, `/nocors` blocks it, and `/dead` returns 404.
- The server replaces the first three stations in the page manifest with these streams.
- The station directory is a mock in the spec.
- The tests do not check that the built-in stations are online.
- `netwave-80-3d.spec.js` tests the 3D view with software rendering, so it is slow.
- The tests serve three.js from the pinned `three` package in place of the CDN.
  Keep that version equal to the import map in the page.
