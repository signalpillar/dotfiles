const { test, expect, open, status, key, start, routeThree, executablePath, url } = require("./harness");

const args = ["--autoplay-policy=no-user-gesture-required", "--use-angle=swiftshader", "--enable-unsafe-swiftshader"];
test.use({ viewport: { width: 1240, height: 1250 }, launchOptions: { ...(executablePath ? { executablePath } : {}), args } });
test.describe.configure({ mode: "parallel" });

const pos = (page, id) => page.locator(`[data-meter=${id}]`).getAttribute("data-pos").then(Number);
async function gold(page) {
  const errors = await open(page);
  await key(page, "Gold").click();
  return errors;
}
async function play(page) {
  await page.locator("#power").click();
  await expect(status(page)).toHaveText("ON AIR");
  await expect.poll(() => pos(page, "left")).toBeGreaterThan(0.3);
}

test("needles show the level, the tone bands, the stereo width and the buffer", async ({ page }) => {
  const errors = await gold(page);
  expect(await pos(page, "left")).toBe(0);
  await play(page); // a 1 kHz tone, equal in both channels
  // The tone peaks at -12.2 dB, which is -15.3 dB RMS. The scale puts -15.3 dB at 0.62.
  await expect.poll(async () => Math.abs(await pos(page, "middle") - 0.62)).toBeLessThan(0.02);
  expect(await pos(page, "bass")).toBeLessThan(0.05);
  expect(await pos(page, "width")).toBeLessThan(0.02);
  expect(await pos(page, "buffer")).toBeGreaterThan(0);
  const tone = await pos(page, "middle"), left = await pos(page, "left");
  await page.locator("[data-k=volume]").focus();
  for (let i = 0; i < 10; i++) await page.keyboard.press("ArrowDown");
  await expect.poll(() => pos(page, "left")).toBeLessThan(left - 0.05);
  expect(Math.abs(await pos(page, "middle") - tone)).toBeLessThan(0.02); // the volume does not move a tone meter
  await page.locator("#power").click();
  await expect.poll(() => pos(page, "left")).toBeLessThan(0.01);
  expect(errors).toEqual([]);
});

test("a station that blocks its sound data moves only the buffer needle", async ({ page }) => {
  const errors = await gold(page);
  await play(page);
  await page.locator("#up").click();
  await expect(status(page)).toContainText("BLOCKS EQ");
  await expect.poll(() => pos(page, "left")).toBeLessThan(0.01);
  await expect.poll(() => pos(page, "buffer")).toBeGreaterThan(0);
  expect(errors).toEqual([]);
});

test("the band knob, the memories and the sound panel work, and the look stays after a reload", async ({ page }) => {
  const errors = await gold(page);
  const searches = [];
  page.on("request", (r) => { if (r.url().includes("/search")) searches.push(r.url()); });
  await play(page);
  await key(page, "Memory").click();
  await page.locator("#presets button").nth(3).click();
  await expect(status(page)).toContainText("STORED");
  await expect(page.locator("#presets button").nth(3)).toHaveAttribute("title", "Radio Paradise - Main Mix");

  const knob = page.locator("[data-k=band]");
  await knob.focus();
  for (let i = 0; i < 3; i++) await page.keyboard.press("ArrowUp");
  await expect(knob).toHaveAttribute("aria-valuetext", "Classic");
  await expect(page.locator("#list .pick")).toHaveCount(1);
  expect(searches.length).toBe(1); // one request for the full turn
  expect(searches[0]).toContain("tag=classical");

  await expect(page.locator("#eqUnit")).toBeHidden();
  await key(page, "Sound panel").click();
  await expect(page.locator("#eqUnit")).toBeVisible();
  await expect(page.locator("[data-k=treble]")).toBeVisible();
  await page.reload();
  await expect(key(page, "Gold")).toHaveAttribute("aria-pressed", "true");
  await expect(page.locator("#eqUnit")).toBeVisible();

  // Back to the silver rack: each control returns to its place.
  await key(page, "Silver rack").click();
  await expect(page.locator(".tuner #power")).toBeVisible();
  await expect(page.locator(".amp [data-k=volume]")).toBeVisible();
  await expect(page.locator(".tuner #calls")).toBeVisible();
  await start(page);
  expect(errors).toEqual([]);
});

test("only the silver rack offers the 3D view, and a direct 3D link selects it", async ({ page }) => {
  await routeThree(page);
  const errors = await gold(page);
  await expect(page.locator("#open3d")).toBeHidden();
  await key(page, "Silver rack").click();
  await expect(page.locator("#open3d")).toBeVisible();
  await key(page, "Gold").click();
  await page.goto(`${url()}#3d`);
  await page.reload();
  await expect(page.locator("#stage[data-ready]")).toBeVisible({ timeout: 20000 });
  await page.locator("#close3d").click();
  await expect(key(page, "Silver rack")).toHaveAttribute("aria-pressed", "true");
  await expect(page.locator("#open3d")).toBeVisible();
  expect(errors).toEqual([]);
});

for (const width of [320, 390, 768, 1360]) test(`the gold look has no horizontal page scroll at ${width}px`, async ({ page }) => {
  await page.setViewportSize({ width, height: 900 });
  await gold(page);
  await key(page, "Sound panel").click();
  expect(await page.evaluate(() => document.documentElement.scrollWidth - innerWidth)).toBeLessThanOrEqual(0);
});
