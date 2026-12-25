const { test, expect, open, status, key, start, executablePath, url } = require("./harness");
const { startFakeRelay, NostrTools } = require("../../nostr/tests/fake-relay");

const args = ["--autoplay-policy=no-user-gesture-required"];
test.use({ launchOptions: { ...(executablePath ? { executablePath } : {}), args } });
test.describe.configure({ mode: "parallel" });

const SK = NostrTools.generateSecretKey();
const NSEC = NostrTools.nip19.nsecEncode(SK);
let relay;
test.beforeEach(async () => { relay = await startFakeRelay(); });
test.afterEach(async () => { await relay.close(); });

// One browser context is one device. The fake relay replaces the public relays.
async function device(browser, before) {
  const context = await browser.newContext({ viewport: { width: 1240, height: 1000 } });
  await context.addInitScript((url) => { window.NOSTR_PROTOTYPES_CONFIG = { defaultRelays: [url], retryBaseMs: 300, retryMaxMs: 1000, queryWaitMs: 2000, publishTimeoutMs: 2000, publishGapMs: 5 }; }, relay.url);
  if (before) await context.addInitScript(before);
  const page = await context.newPage();
  const errors = await open(page, { nostr: true });
  await expect(page.locator("html[data-sync=ready]")).toHaveCount(1);
  return { context, page, errors };
}
async function signIn(page) {
  await page.evaluate(() => scrollTo(0, 0)); // the bar scrolls away with the page
  await page.locator("nostr-account .badge").click();
  await page.locator("nostr-account #na-secret").fill(NSEC);
  await page.locator("nostr-account form button[type=submit]").first().click();
  await expect(page.locator("nostr-account code.npub")).toBeVisible();
  await page.locator("nostr-account").getByRole("button", { name: "Close" }).click();
}
const presetName = (page, n) => page.locator("#presets button").nth(n - 1).getAttribute("title");
async function storeIn(page, n) { await key(page, "Memory").click(); await page.locator("#presets button").nth(n - 1).click(); await expect(status(page)).toContainText("STORED"); }
const label = (name) => relay.eventsFor(`netwave-80/${name}`);

test("memories and the last station reach a second device, encrypted", async ({ browser }) => {
  const a = await device(browser);
  await start(a.page);
  await storeIn(a.page, 3);
  await signIn(a.page); // anonymous data moves to the key and uploads
  await expect.poll(() => [label("memory").length, label("played").length]).toEqual([1, 1]);
  expect(JSON.stringify(relay.events)).not.toContain("Radio Paradise");

  const b = await device(browser);
  await b.page.locator("#list .pick").nth(1).click(); // this device has played another station
  await expect(status(b.page)).toContainText("ON AIR");
  await signIn(b.page);
  await expect.poll(() => presetName(b.page, 3)).toBe("Radio Paradise - Main Mix");
  await expect(b.page.locator("#label")).toHaveText("Radio Paradise - Mellow Mix"); // no change while you listen
  await key(b.page, "Recent").click();
  await expect(b.page.locator("#list .pick span:nth-child(2)")).toHaveText(["Radio Paradise - Mellow Mix", "Radio Paradise - Main Mix"]);

  // The plain address starts on the newest station of any device. An address with a station keeps that station.
  await expect.poll(() => label("played").length).toBe(2);
  await a.page.reload();
  await expect(a.page.locator("html[data-sync=ready]")).toHaveCount(1);
  await expect(a.page.locator("#label")).toHaveText("Radio Paradise - Main Mix");
  await a.page.goto(url());
  await expect(a.page.locator("#label")).toHaveText("Radio Paradise - Mellow Mix");
  expect([...a.errors, ...b.errors]).toEqual([]);
  await a.context.close(); await b.context.close();
});

test("every device of one account shows the same Recent list, also after a sign-out", async ({ browser }) => {
  const [a, b] = await Promise.all([device(browser), device(browser)]);
  const recent = (page) => page.locator("#list .pick span:nth-child(2)");
  await signIn(a.page); await signIn(b.page);
  await start(a.page);
  await expect.poll(() => label("played").length).toBe(1);
  await a.page.evaluate(() => window.NostrPrototypes.account.signOut());
  await key(a.page, "Recent").click();
  await expect(recent(a.page)).toHaveCount(0); // signed out: the account history is not visible
  await key(a.page, "House").click();
  await a.page.locator("#list .pick").nth(1).click();
  await expect(a.page.locator("#label")).toHaveText("Radio Paradise - Mellow Mix");
  await expect(status(a.page)).toContainText("ON AIR");
  await signIn(a.page);
  for (const { page } of [a, b]) {
    await expect(async () => {
      await key(page, "House").click(); await key(page, "Recent").click();
      await expect(recent(page)).toHaveText(["Radio Paradise - Mellow Mix", "Radio Paradise - Main Mix"], { timeout: 500 });
    }).toPass({ timeout: 10000 });
  }
  expect([...a.errors, ...b.errors]).toEqual([]);
  await a.context.close(); await b.context.close();
});

test("two devices change different keys, and both changes stay", async ({ browser }) => {
  const [a, b] = await Promise.all([device(browser), device(browser)]);
  await signIn(a.page); await signIn(b.page);
  await start(a.page); await start(b.page);
  await Promise.all([storeIn(a.page, 2), storeIn(b.page, 5)]);
  for (const { page } of [a, b]) for (const n of [2, 5]) await expect.poll(() => presetName(page, n)).toBe("Radio Paradise - Main Mix");
  expect([...a.errors, ...b.errors]).toEqual([]);
  await a.context.close(); await b.context.close();
});

test("memories from before the sync feature stay, without a key", async ({ browser }) => {
  const { context, page, errors } = await device(browser, () => { if (!sessionStorage.seeded) { sessionStorage.seeded = 1; localStorage.setItem("netwave80.v1", JSON.stringify({ presets: [null, { name: "Old Favourite", url: "https://x.test/old" }] })); } });
  await expect.poll(() => presetName(page, 2)).toBe("Old Favourite");
  await page.reload();
  await expect(page.locator("html[data-sync=ready]")).toHaveCount(1);
  expect(await presetName(page, 2)).toBe("Old Favourite");
  expect(relay.events).toEqual([]);
  expect(errors).toEqual([]);
  await context.close();
});
