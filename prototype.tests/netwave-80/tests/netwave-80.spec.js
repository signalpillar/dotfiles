const { test, expect, open, status, leds, key, start, executablePath, origin } = require("./harness");

test.use({ viewport: { width: 1240, height: 1250 }, launchOptions: { ...(executablePath ? { executablePath } : {}), args: ["--autoplay-policy=no-user-gesture-required"] } });
test.describe.configure({ mode: "parallel" });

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

test("every key symbol is a drawn icon, not a font character", async ({ page }) => {
  const errors = await open(page);
  for (const id of ["power", "down", "up", "play", "stop", "rec"]) {
    await expect(page.locator(`#${id} svg path`)).toHaveCount(1);
    expect(await page.locator(`#${id}`).textContent()).toMatch(/^[ -~]+$/);
  }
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
  await other.goto(`${origin()}/about.html`);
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
