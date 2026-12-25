const { test, expect, open, status, start, executablePath, url } = require("./harness");

test.use({ viewport: { width: 1240, height: 1250 }, launchOptions: { ...(executablePath ? { executablePath } : {}), args: ["--autoplay-policy=no-user-gesture-required"] } });
test.describe.configure({ mode: "parallel" });

const ID = "9c62a188-6155-486c-adb9-6b1744b32cc0";
const name = (page) => page.locator("#dispName");
const station = (page) => new URL(page.url()).searchParams.get("station");
// Answers one directory id. Any other id does not exist.
const directory = (page) => page.route(/stations\/byuuid\//, (route) => route.fulfill({
  headers: { "access-control-allow-origin": "*" },
  json: route.request().url().endsWith(ID) ? [{ stationuuid: ID, name: "Café Jazz", url_resolved: "https://x.test/jazz", codec: "MP3", hls: 0, countrycode: "FR" }] : []
}));

test("the address follows the selected station, and the link opens it on another device", async ({ page, browser }) => {
  const errors = await open(page);
  expect(station(page)).toBe(null); // no station selected yet
  await start(page);
  expect(station(page)).toBe("radio-paradise-main-mix");
  await page.locator("#list .pick").nth(3).click();
  expect(station(page)).toBe("radio-paradise-global-mix");
  await expect(page).toHaveTitle("Radio Paradise - Global Mix - Netwave 80");

  const other = await browser.newPage();
  await other.goto(page.url());
  await expect(name(other)).toHaveText("Radio Paradise - Global Mix");
  await expect(other.locator("#power")).toHaveAttribute("aria-pressed", "false"); // a link never starts sound
  await other.close();
  expect(errors).toEqual([]);
});

test("a directory station has a link with its id", async ({ page }) => {
  const errors = await open(page);
  await directory(page);
  await page.goto(`${url()}?station=any-name.${ID}`);
  await expect(name(page)).toHaveText("Café Jazz");
  expect(station(page)).toBe(`cafe-jazz.${ID}`);
  await page.reload();
  await expect(name(page)).toHaveText("Café Jazz");
  expect(errors).toEqual([]);
});

test("a link that is not valid keeps the radio usable", async ({ page }) => {
  const errors = await open(page);
  await directory(page);
  for (const bad of ["no-such-station", `x.${ID.replace("9", "8")}`, "https://x.test/evil.mp3", "<img src=x onerror=alert(1)>"]) {
    await page.goto(`${url()}?station=${encodeURIComponent(bad)}`);
    await expect(page.getByText("The station in this link was not found.")).toBeVisible();
    await expect(name(page)).toHaveText("Radio Paradise - Main Mix");
  }
  await start(page);
  expect(station(page)).toBe("radio-paradise-main-mix");
  expect(errors).toEqual([]);
});
