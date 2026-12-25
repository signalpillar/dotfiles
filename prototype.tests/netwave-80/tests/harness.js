// The local server, the mock directory and helpers for both spec files.
const { test, expect } = require("@playwright/test");
const fs = require("node:fs");
const http = require("node:http");
const path = require("node:path");

const root = path.resolve(__dirname, "../../../prototypes");
const chromeCandidates = [process.env.CHROME_PATH, "/opt/pw-browsers/chromium", "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"];
const executablePath = chromeCandidates.find((c) => c && fs.existsSync(c) && fs.statSync(c).isFile());

const BUNDLE_URL = "https://cdn.jsdelivr.net/npm/nostr-tools@2.25.2/lib/nostr.bundle.js";
const bundle = path.resolve(__dirname, "../../nostr/tests/fixtures/nostr.bundle.js");
const RATE = 44100;
const MANIFEST = /(<script type="application\/json" id="manifest">)([\s\S]*?)(<\/script>)/;
let server;
let base;    // the page origin
let streams; // a second origin, so CORS applies

// An endless stereo 1 kHz WAV stream.
// With an "Icy-MetaData" request header, it sends one block of silence and a title instead, as a radio station does.
function icy(response) {
  const text = Buffer.from("StreamTitle='It's Test - Song';StreamUrl='';"), block = Buffer.alloc(Math.ceil(text.length / 16) * 16);
  text.copy(block);
  response.writeHead(200, { "content-type": "audio/wav", "access-control-allow-origin": "*", "access-control-expose-headers": "icy-metaint", "icy-metaint": "4000" });
  response.write(Buffer.concat([Buffer.alloc(4000), Buffer.from([0]), Buffer.alloc(4000), Buffer.from([block.length / 16]), block])); // the first block is empty
}
function tone(response, cors) {
  const head = Buffer.alloc(44);
  head.write("RIFF"); head.writeUInt32LE(0x7fffffff, 4); head.write("WAVEfmt ", 8); head.writeUInt32LE(16, 16);
  head.writeUInt16LE(1, 20); head.writeUInt16LE(2, 22); head.writeUInt32LE(RATE, 24); head.writeUInt32LE(RATE * 4, 28);
  head.writeUInt16LE(4, 32); head.writeUInt16LE(16, 34); head.write("data", 36); head.writeUInt32LE(0x7fffff00, 40);
  response.writeHead(200, { "content-type": "audio/wav", ...(cors ? { "access-control-allow-origin": "*" } : {}) });
  response.write(head);
  let n = 0;
  const push = () => {
    const chunk = Buffer.alloc(RATE * 2);
    for (let i = 0; i < RATE / 2; i++, n++) { const v = Math.round(Math.sin(n * 2 * Math.PI * 1000 / RATE) * 8000); chunk.writeInt16LE(v, i * 4); chunk.writeInt16LE(v, i * 4 + 2); }
    response.write(chunk);
  };
  push(); push(); push();
  const timer = setInterval(push, 450);
  response.on("close", () => clearInterval(timer));
}

test.beforeAll(async () => {
  server = http.createServer((request, response) => {
    const name = new URL(request.url, "http://localhost").pathname.slice(1);
    if (name === "cors" && request.method === "OPTIONS") { response.writeHead(204, { "access-control-allow-origin": "*", "access-control-allow-headers": "icy-metadata" }); response.end(); return; }
    if (name === "cors" && request.headers["icy-metadata"]) { icy(response); return; }
    if (name === "cors" || name === "nocors") { tone(response, name === "cors"); return; }
    const file = path.resolve(root, name);
    if (!file.startsWith(root + path.sep) || !fs.existsSync(file)) { response.writeHead(404); response.end(); return; }
    let body = fs.readFileSync(file);
    if (name === "netwave-80.html") body = body.toString().replace(MANIFEST, (all, open, json, close) => {
      const manifest = JSON.parse(json);
      ["cors", "nocors", "dead"].forEach((s, i) => { manifest.stations[i].url = `${streams}/${s}`; });
      const service = new URL(request.url, "http://localhost").searchParams.get("nowPlaying"); // gives the first station a title service
      if (service) manifest.stations[0].nowPlaying = JSON.parse(service);
      return open + JSON.stringify(manifest) + close;
    });
    response.writeHead(200, { "content-type": { ".html": "text/html", ".css": "text/css", ".js": "text/javascript" }[path.extname(file)] });
    response.end(body);
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  base = `http://127.0.0.1:${server.address().port}`;
  streams = `http://localhost:${server.address().port}`;
});
test.afterAll(async () => { server.closeAllConnections(); await new Promise((resolve) => server.close(resolve)); });

async function open(page, { nostr = false, query = "" } = {}) {
  await page.route(BUNDLE_URL, (route) => (nostr ? route.fulfill({ contentType: "text/javascript", path: bundle }) : route.abort()));
  const errors = [];
  page.on("pageerror", (error) => errors.push(error.message));
  await page.route(/radio-browser\.info/, (route) => route.fulfill({
    headers: { "access-control-allow-origin": "*" },
    json: route.request().url().includes("/search")
      ? [{ name: "<b>Bold</b> station with a long name", url_resolved: "https://x.test/a", codec: "MP3", hls: 0, countrycode: "DE" }, { name: "HLS", url_resolved: "https://x.test/h.m3u8", codec: "AAC", hls: 1 }]
      : [{ name: "Germany", iso_3166_1: "DE" }]
  }));
  await page.goto(`${base}/netwave-80.html${query}`);
  await expect(status(page)).toHaveText("STANDBY");
  return errors;
}
const status = (page) => page.locator("#dispStatus");
const leds = (page, channel) => page.evaluate((c) => [...document.querySelectorAll("#meter i:not(.screw)")].filter((e, i) => i % 2 === c && e.classList.contains("on")).length, channel);
const key = (page, name) => page.getByRole("button", { name, exact: true });
async function start(page) {
  await page.locator("#power").click();
  await expect(status(page)).toHaveText("ON AIR");
  await expect.poll(() => leds(page, 0)).toBeGreaterThan(1);
}

const three = path.dirname(path.dirname(require.resolve("three")));
// Serves the pinned three.js package in place of the CDN.
const routeThree = (page) => page.route("https://cdn.jsdelivr.net/npm/three@0.187.0/**", (route) => route.fulfill({
  contentType: "text/javascript", headers: { "access-control-allow-origin": "*" }, path: path.join(three, route.request().url().split("three@0.187.0/")[1])
}));

module.exports = { test, expect, open, status, leds, key, start, routeThree, executablePath, url: () => `${base}/netwave-80.html`, origin: () => base };
