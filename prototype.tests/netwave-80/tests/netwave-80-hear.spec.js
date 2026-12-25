const { test, expect, open, status, key, start, executablePath } = require("./harness");

test.use({ viewport: { width: 1240, height: 1250 }, launchOptions: { ...(executablePath ? { executablePath } : {}), args: ["--autoplay-policy=no-user-gesture-required"] } });
test.describe.configure({ mode: "parallel" });

const info = (page) => page.locator("#dispInfo");
const heard = (page) => page.locator("#dispHeard");
// Stands in for the MediaPipe module. It names a sound by its measured frequency, so the test checks the sound path too.
const stub = `
export const FilesetResolver = { forAudioTasks: async (p) => p };
export const AudioClassifier = { createFromOptions: async () => ({ classify(a, rate) {
  let n = 0; for (let i = 1; i < a.length; i++) if (a[i - 1] < 0 && a[i] >= 0) n++;
  const hz = n / (a.length / rate), hit = Math.abs(hz - 1000) < 20 && a.length >= rate;
  return [{ classifications: [{ categories: [{ categoryName: "Music", score: hit ? 0.9 : 0 }, { categoryName: "Speech", score: 0.1 }, { categoryName: "Whistling", score: hit ? 0.8 : 0 }, { categoryName: "Dog", score: 0.01 }] }] }];
} }) };`;
const routeModule = (page, answer) => page.route(/@mediapipe\/tasks-audio/, answer);
const good = (route) => route.fulfill({ contentType: "text/javascript", headers: { "access-control-allow-origin": "*" }, body: stub });

test("the display shows the song title from the stream", async ({ page }) => {
  const errors = await open(page);
  await start(page);
  await expect(info(page)).toHaveText("It's Test - Song");
  await page.locator("#up").click(); // a station that refuses the title request
  await expect(status(page)).toContainText("BLOCKS EQ");
  await expect(info(page)).toContainText("kbps");
  expect(errors).toEqual([]);
});

const now = Date.now() / 1000;
const step = (more) => ({ start: now - 60, end: now + 600, authors: null, ...more });
for (const [name, nowPlaying, api, json, title] of [
  ["KEXP", { type: "kexp" }, /api\.kexp\.org/, { results: [{ play_type: "trackplay", artist: "Band", song: "Tune" }] }, "Band - Tune"],
  ["Radio France", { type: "radiofrance", id: 7 }, /livemeta\/pull\/7$/, { steps: { a: step({ title: "Show", embedType: "expression", depth: 1 }), b: step({ title: "Chanson", authors: "Artiste", embedType: "song", depth: 3 }), c: step({ title: "Old", authors: "X", embedType: "song", depth: 3, end: now - 1 }) } }, "Artiste - Chanson"]
]) test(`the display shows the song title from the ${name} service`, async ({ page }) => {
  await page.route(api, (route) => route.fulfill({ json, headers: { "access-control-allow-origin": "*" } }));
  const errors = await open(page, { query: `?nowPlaying=${encodeURIComponent(JSON.stringify(nowPlaying))}` });
  await start(page);
  await expect(info(page)).toHaveText(title);
  expect(errors).toEqual([]);
});

test("Sound ID loads only on request, names the sound, and works in both looks", async ({ page }) => {
  let loads = 0;
  await routeModule(page, (route) => { loads++; return good(route); });
  const errors = await open(page);
  await start(page);
  await page.waitForTimeout(500);
  expect(loads).toBe(0);
  await expect(heard(page)).toBeHidden();
  await key(page, "Sound ID").click();
  await expect(heard(page)).toHaveText("HEARD: Whistling");
  await expect(page.locator("#lMusic")).toHaveClass(/on/);
  await expect(page.locator("#lSpeech")).not.toHaveClass(/on/);
  await key(page, "Gold").click();
  await expect(page.locator(".window #dispHeard")).toHaveText("HEARD: Whistling");
  await page.locator("#up").click();
  await expect(heard(page)).toContainText("BLOCKS IT");
  await expect(page.locator("#lMusic")).not.toHaveClass(/on/);
  await key(page, "Sound ID").click();
  await expect(heard(page)).toBeHidden();
  expect(loads).toBe(1);
  expect(errors).toEqual([]);
});

test("the radio plays when Sound ID does not load", async ({ page }) => {
  await routeModule(page, (route) => route.abort());
  const errors = await open(page);
  await key(page, "Sound ID").click();
  await expect(heard(page)).toContainText("START A STATION");
  await start(page);
  await expect(heard(page)).toContainText("DID NOT LOAD");
  await expect(status(page)).toHaveText("ON AIR");
  expect(errors).toEqual([]);
});
