const { test, expect, open, status, key, start, executablePath } = require("./harness");

test.use({ viewport: { width: 1240, height: 1250 }, launchOptions: { ...(executablePath ? { executablePath } : {}), args: ["--autoplay-policy=no-user-gesture-required"] } });
test.describe.configure({ mode: "parallel" });

const state = (page) => page.locator("#subsState");
const lines = (page) => page.locator("#subsLines li:not(.note) span");
const headers = { "access-control-allow-origin": "*" };
const js = (body) => (route) => route.fulfill({ contentType: "text/javascript", headers, body });
// Stands in for the sound detector: the 1 kHz tone counts as speech, or as music.
const detector = (speech) => js(`export const FilesetResolver = { forAudioTasks: async (p) => p };
export const AudioClassifier = { createFromOptions: async () => ({ classify: () => [{ classifications: [{ categories: [{ categoryName: "Speech", score: ${speech} }] }] }] }) };`);
// Stands in for Transformers.js. It reports what it receives: seconds, measured frequency, language and model.
const speechModel = js(`export class Tensor { constructor(type, data) { this.data = data; } }
export const pipeline = async (task, repo, o) => {
  o.progress_callback({ file: "a", loaded: 5e6, total: 9e6 });
  const asr = async (a, { language }) => { let n = 0; for (let i = 1; i < a.length; i++) if (a[i - 1] < 0 && a[i] >= 0) n++;
    return { text: " <b>" + Math.round(a.length / 16000) + "s</b> " + Math.round(n / (a.length / 16000) / 100) * 100 + " Hz " + language + " " + repo.split("-").pop() }; };
  asr.processor = async () => ({}); asr.model = async () => ({ logits: { data: [1, 9, 2] } }); asr.model.generation_config = { lang_to_id: { "<|en|>": 0, "<|es|>": 1, "<|de|>": 2 } };
  return asr; };`);
async function prepare(page, speech = 0.9) {
  await page.route(/@mediapipe\/tasks-audio/, detector(speech));
  await page.context().route(/@huggingface\/transformers/, speechModel);
  return open(page);
}

test("writes the words, detects the language, and keeps the choices", async ({ page }) => {
  const errors = await prepare(page);
  await start(page);
  await expect(page.locator("#subsUnit")).toBeHidden();
  await key(page, "Subtitles").click();
  await expect(lines(page).first()).toHaveText("<b>10s</b> 1000 Hz es base", { timeout: 20000 }); // text, not HTML
  await expect(lines(page).first()).toHaveAttribute("lang", "es");
  await page.locator("#subsLang").selectOption("de");
  await page.locator("#subsModel").selectOption("tiny");
  await expect(lines(page).last()).toHaveText(/ de tiny$/, { timeout: 20000 });
  await key(page, "Gold").click();
  await expect(page.locator("#subsUnit")).toBeVisible();
  await page.reload();
  await expect(page.locator("#subsUnit")).toBeVisible();
  await expect(page.locator("#subsLang")).toHaveValue("de");
  await expect(page.locator("#subsModel")).toHaveValue("tiny");
  await key(page, "Subtitles").click();
  await expect(page.locator("#subsUnit")).toBeHidden();
  expect(errors).toEqual([]);
});

test("writes nothing while no one speaks, and explains a station that blocks its sound", async ({ page }) => {
  const errors = await prepare(page, 0);
  await key(page, "Subtitles").click();
  await expect(state(page)).toHaveText("START A STATION");
  await start(page);
  await expect(state(page)).toHaveText("LISTENING FOR SPEECH");
  await page.waitForTimeout(11500); // longer than the longest line
  await expect(lines(page)).toHaveCount(0);
  await page.locator("#up").click();
  await expect(state(page)).toContainText("BLOCKS SUBTITLES");
  expect(errors).toEqual([]);
});

test("the radio plays when the speech model does not load", async ({ page }) => {
  await page.route(/@mediapipe\/tasks-audio/, detector(0.9));
  await page.clock.install();
  let loads = 0;
  await page.context().route(/@huggingface\/transformers/, (route) => { loads++; return route.abort(); });
  const errors = await open(page);
  await key(page, "Subtitles").click();
  await start(page);
  for (let i = 1; i < 4; i++) { // three new tries, then it stops
    await expect(state(page)).toContainText("NEW TRY SOON");
    await expect.poll(() => loads).toBe(i);
    await page.clock.runFor(15000);
  }
  await expect(state(page)).toHaveText("SUBTITLES DID NOT LOAD");
  await expect(status(page)).toHaveText("ON AIR");
  expect(errors).toEqual([]);
});

for (const width of [320, 390, 768]) test(`the subtitle unit has no horizontal page scroll at ${width}px`, async ({ page }) => {
  await page.setViewportSize({ width, height: 900 });
  await prepare(page);
  await key(page, "Subtitles").click();
  for (const look of ["Gold", "Silver rack"]) {
    await key(page, look).click();
    expect(await page.evaluate(() => document.documentElement.scrollWidth - innerWidth)).toBeLessThanOrEqual(0);
  }
});
