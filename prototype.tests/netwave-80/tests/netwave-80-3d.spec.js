const { test, expect, open, status, start, leds, routeThree, executablePath, url } = require("./harness");

test.use({ viewport: { width: 640, height: 620 }, launchOptions: { ...(executablePath ? { executablePath } : {}), args: ["--autoplay-policy=no-user-gesture-required", "--use-angle=swiftshader", "--enable-unsafe-swiftshader", "--ignore-gpu-blocklist"] } });
test.describe.configure({ mode: "parallel" });
test.slow(); // software rendering

const ready = (page) => expect(page.locator("#stage[data-ready]")).toBeVisible({ timeout: 30000 });
async function open3d(page) {
  await routeThree(page);
  const errors = await open(page);
  await page.locator("#open3d").click();
  await ready(page);
  return errors;
}
// Screen position of a 3D part, after the camera stops.
async function at(page, selector, turn) {
  await expect.poll(() => page.evaluate(() => netwaveStage.idle())).toBe(true);
  await page.waitForTimeout(300);
  return page.evaluate(([css, tip]) => netwaveStage.locate((c) => (css ? c.node === document.querySelector(css) : c.type === "turn" && c.tip().startsWith(tip))), [selector, turn]);
}
async function press(page, selector) { const p = await at(page, selector); await page.mouse.click(p.x, p.y); }
async function drag(page, turn, dy) { const p = await at(page, null, turn); await page.mouse.move(p.x, p.y); await page.mouse.down(); await page.mouse.move(p.x, p.y + dy, { steps: 4 }); await page.mouse.up(); }

test("3D keys, knobs and faders operate the radio", async ({ page }) => {
  const errors = await open3d(page);
  await press(page, "#power");
  await expect(status(page)).toHaveText("ON AIR");
  await expect.poll(() => leds(page, 0)).toBeGreaterThan(1);
  await page.getByRole("button", { name: "Amp", exact: true }).click();
  await drag(page, "Volume", 60);
  await expect.poll(async () => Number(await page.locator("[data-k=volume]").getAttribute("aria-valuenow"))).toBeLessThan(4);
  await press(page, "#mute");
  await expect(page.locator("#mute")).toHaveAttribute("aria-pressed", "true");
  await expect.poll(() => leds(page, 0)).toBe(0);
  await page.getByRole("button", { name: "EQ", exact: true }).click();
  await drag(page, "Left channel 60 Hz", -25);
  await expect.poll(async () => Number(await page.locator("#fL .slot").first().getAttribute("aria-valuenow"))).toBeGreaterThan(2);
  await expect(page.locator("#fR .slot").first()).toHaveAttribute("aria-valuenow", await page.locator("#fL .slot").first().getAttribute("aria-valuenow"));
  await page.locator("#close3d").click();
  await expect(page.locator("#rack")).toBeVisible();
  await expect(status(page)).toHaveText("ON AIR"); // the radio plays on
  expect(errors).toEqual([]);
});

test("the 3D deck records, and its list selects a station", async ({ page }) => {
  const errors = await open3d(page);
  await press(page, "#power");
  await expect(status(page)).toHaveText("ON AIR");
  await page.getByRole("button", { name: "Deck", exact: true }).click();
  await press(page, "#rec");
  await expect(status(page)).toContainText("RECORDING");
  await page.waitForTimeout(1200);
  await press(page, "#rec");
  await expect(page.locator("prototype-shell .toast")).toContainText("Tape recorded");
  await page.evaluate(() => document.querySelector("#bands button").click()); // back to the House band
  const list = await page.evaluate(() => netwaveStage.locate((c) => c.type === "list"));
  await page.mouse.click(list.x - 40, list.y); // the middle row of nine
  await expect(page.locator("#label")).toHaveText("FIP");
  expect(errors).toEqual([]);
});

test("search works in 3D, and #3d opens the view directly", async ({ page }) => {
  await routeThree(page);
  const errors = await open(page);
  await page.goto("about:blank");
  await page.goto(`${url()}#3d`);
  await ready(page);
  await page.locator("#search3d").click();
  await page.locator("#q").fill("bold");
  await page.locator("#q").press("Enter");
  await expect(page.locator("#find3d")).toBeHidden();
  await expect(page.locator("#list li")).toHaveCount(1);
  await page.locator("#close3d").click();
  await expect(page.locator(".lib #search")).toBeVisible();
  expect(new URL(page.url()).hash).toBe("");
  expect(errors).toEqual([]);
});

test("the picture stops when nothing moves", async ({ page }) => {
  const errors = await open3d(page);
  const frames = () => page.evaluate(() => Number(document.getElementById("stage").dataset.frames));
  await expect.poll(async () => { const n = await frames(); await page.waitForTimeout(700); return (await frames()) - n; }, { timeout: 20000 }).toBe(0);
  expect(errors).toEqual([]);
});

test("without the 3D library, the 2D radio stays usable", async ({ page }) => {
  await page.route("https://cdn.jsdelivr.net/**", (route) => route.abort());
  const errors = await open(page);
  await page.locator("#open3d").click();
  await expect(page.locator("prototype-shell .toast")).toContainText("3D view did not load");
  await expect(page.locator("#stage")).toBeHidden();
  await expect(page.locator(".lib #search")).toBeVisible();
  await start(page);
  expect(errors).toEqual([]);
});
