const { test, expect } = require("@playwright/test");
const fs = require("node:fs");
const http = require("node:http");
const path = require("node:path");

const root = path.resolve(__dirname, "../../../prototypes");
const chromeCandidates = [process.env.CHROME_PATH, "/opt/pw-browsers/chromium", "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"];
const executablePath = chromeCandidates.find((c) => c && fs.existsSync(c) && fs.statSync(c).isFile());
test.use({ viewport: { width: 1240, height: 1250 }, launchOptions: { ...(executablePath ? { executablePath } : {}), args: ["--autoplay-policy=no-user-gesture-required"] } });
test.describe.configure({ mode: "parallel" });

const RATE = 44100;
const MANIFEST = /(<script type="application\/json" id="manifest">)([\s\S]*?)(<\/script>)/;
let server;
let base;    // the page origin
let streams; // a second origin, so CORS applies

// An endless stereo 1 kHz WAV stream.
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
    if (name === "cors" || name === "nocors") { tone(response, name === "cors"); return; }
    const file = path.resolve(root, name);
    if (!file.startsWith(root + path.sep) || !fs.existsSync(file)) { response.writeHead(404); response.end(); return; }
    let body = fs.readFileSync(file);
    if (name === "netwave-80.html") body = body.toString().replace(MANIFEST, (all, open, json, close) => {
      const manifest = JSON.parse(json);
      ["cors", "nocors", "dead"].forEach((s, i) => { manifest.stations[i].url = `${streams}/${s}`; });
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

async function open(page) {
  const errors = [];
  page.on("pageerror", (error) => errors.push(error.message));
  await page.route(/radio-browser\.info/, (route) => route.fulfill({
    headers: { "access-control-allow-origin": "*" },
    json: route.request().url().includes("/search")
      ? [{ name: "<b>Bold</b> station with a long name", url_resolved: "https://x.test/a", codec: "MP3", hls: 0, countrycode: "DE" }, { name: "HLS", url_resolved: "https://x.test/h.m3u8", codec: "AAC", hls: 1 }]
      : [{ name: "Germany", iso_3166_1: "DE" }]
  }));
  await page.goto(`${base}/netwave-80.html`);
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

test("equalizer, balance and mute change the measured output", async ({ page }) => {
  const errors = await open(page);
  await start(page);
  const full = await leds(page, 0);
  await page.locator("#fL .slot").nth(3).focus();
  await page.keyboard.press("Home");
  await expect.poll(() => leds(page, 0)).toBeLessThan(full);
  await expect.poll(() => leds(page, 1)).toBeLessThan(full); // the channels are linked
  await page.locator("#eqOn").click();
  await expect.poll(() => leds(page, 0)).toBe(full);
  await page.locator("[data-k=balance]").focus();
  await page.keyboard.press("End");
  await expect.poll(() => leds(page, 0)).toBe(0);
  expect(await leds(page, 1)).toBeGreaterThan(0);
  await page.locator("#mute").click();
  await expect.poll(() => leds(page, 1)).toBe(0);
  await page.reload();
  await expect(page.locator("#eqOn")).toHaveAttribute("aria-pressed", "false");
  expect(errors).toEqual([]);
});

test("a station without CORS plays directly, and a dead station reports no signal", async ({ page }) => {
  const errors = await open(page);
  await start(page);
  await page.locator("#up").click();
  await expect(status(page)).toContainText("BLOCKS EQ");
  await page.locator("#rec").click();
  await expect(status(page)).toContainText("BLOCKS RECORDING");
  await page.locator("#up").click();
  await expect(status(page)).toContainText("NO SIGNAL");
  expect(errors).toEqual([]);
});

test("bands drop HLS stations, show names as text, and memories store a station", async ({ page }) => {
  const errors = await open(page);
  await start(page);
  await key(page, "Memory").click();
  await page.locator("#presets button").nth(2).click();
  await expect(status(page)).toContainText("STORED");
  await expect(page.locator("#presets button").nth(2)).toHaveAttribute("title", "Radio Paradise - Main Mix");
  await key(page, "Jazz").click();
  await expect(page.locator("#list li")).toHaveCount(1);
  await expect(page.locator("#list b")).toHaveCount(0);
  await expect(page.locator("#cc option")).toHaveCount(2);
  expect(errors).toEqual([]);
});

test("records with mute on, plays, saves, keeps and erases a tape", async ({ page }) => {
  const errors = await open(page);
  await page.locator("#rec").click();
  await expect(status(page)).toContainText("START A STATION");
  await start(page);
  await page.locator("#mute").click();
  await page.locator("#rec").click();
  await expect(status(page)).toHaveText("RECORDING 00:03");
  await page.locator("#rec").click();
  await expect(status(page)).toContainText("TAPE STORED");
  await expect(page.locator("prototype-shell .toast")).toContainText("Tape recorded: Radio Paradise");
  await expect(page.locator("#list li")).toHaveCount(1); // the deck opens the Tapes band
  const tape = await page.evaluate(async () => {
    const db = await new Promise((r) => { const q = indexedDB.open("netwave80"); q.onsuccess = () => r(q.result); });
    const rows = await new Promise((r) => { const q = db.transaction("tapes").objectStore("tapes").getAll(); q.onsuccess = () => r(q.result); });
    db.close();
    const audio = await new OfflineAudioContext(2, 1, 48000).decodeAudioData(await rows[0].blob.arrayBuffer());
    return { seconds: audio.duration, peak: audio.getChannelData(0).reduce((m, v) => Math.max(m, Math.abs(v)), 0) };
  });
  expect(tape.seconds).toBeGreaterThan(2.5);
  expect(tape.peak).toBeCloseTo(8000 / 32768, 1);
  await page.locator("#mute").click();
  await key(page, "Tapes").click();
  await page.locator("#list .pick").click();
  await expect(status(page)).toHaveText("TAPE PLAYING");
  await expect.poll(() => leds(page, 0)).toBeGreaterThan(0);
  await expect(status(page)).toHaveText("STOPPED", { timeout: 8000 });
  const [download] = await Promise.all([page.waitForEvent("download"), page.locator("#list .tool").first().click()]);
  expect(download.suggestedFilename()).toMatch(/^Radio Paradise.*\.webm$/);
  await page.reload();
  await expect(page.locator("#list li")).toHaveCount(1);
  await expect(page.locator("#dispInfo")).not.toContainText("TAPE");
  const erase = page.locator("#list .tool").nth(1);
  await erase.click();
  await expect(erase).toHaveText("Sure?");
  await erase.click();
  await expect(page.locator("#list li")).toHaveCount(0);
  expect(errors).toEqual([]);
});

test("shows the tape when browser storage never answers", async ({ page }) => {
  await page.addInitScript(() => { IDBFactory.prototype.open = () => ({}); });
  const errors = await open(page);
  await start(page);
  await page.locator("#rec").click();
  await expect(status(page)).toHaveText("RECORDING 00:01");
  await page.locator("#rec").click();
  await expect(page.locator("#list .tool")).toHaveCount(2);
  await expect(page.locator("prototype-shell .toast")).toContainText("did not store this tape");
  expect(errors).toEqual([]);
});

test("a station change ends the tape but keeps the current band", async ({ page }) => {
  const errors = await open(page);
  await start(page);
  await page.locator("#rec").click();
  await expect(status(page)).toHaveText("RECORDING 00:01");
  await page.locator("#up").click();
  await expect(page.locator("prototype-shell .toast")).toContainText("Tape recorded");
  await expect(key(page, "House")).toHaveAttribute("aria-pressed", "true");
  await key(page, "Tapes").click();
  await expect(page.locator("#list li")).toHaveCount(1);
  expect(errors).toEqual([]);
});

test("bad stored settings do not break the page, and About can delete the data", async ({ page, context }) => {
  await page.addInitScript(() => { if (!sessionStorage.seeded) { sessionStorage.seeded = 1; localStorage.setItem("netwave80.v1", JSON.stringify({ volume: "loud", bass: 99, eq: { L: [50] }, presets: [null, 4], station: { url: "javascript:1" }, band: "nope" })); } });
  const errors = await open(page);
  await expect(page.locator("[data-k=volume]")).toHaveAttribute("aria-valuenow", "5");
  await expect(page.locator("[data-k=bass]")).toHaveAttribute("aria-valuenow", "10");
  await expect(page.locator("#label")).toHaveText("Radio Paradise - Main Mix");
  await start(page);
  // The open radio page must not block the delete.
  const other = await context.newPage();
  await other.goto(`${base}/about.html`);
  const blocked = await other.evaluate(() => new Promise((r) => { const q = indexedDB.deleteDatabase("netwave80"); q.onsuccess = () => r(false); q.onblocked = () => r(true); }));
  expect(blocked).toBe(false);
  expect(errors).toEqual([]);
});

for (const width of [320, 390, 768, 1360]) test(`no horizontal page scroll at ${width}px, with the shared bar`, async ({ page }) => {
  await page.setViewportSize({ width, height: 850 });
  const errors = await open(page);
  await expect(page.locator("prototype-shell")).toHaveCount(1);
  expect(await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth)).toBe(0);
  expect(errors).toEqual([]);
});
