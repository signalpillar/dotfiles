// Loads the real unpacked extension. Every github.com request gets a local page
// with GitHub's commit markup, so the tests need no network.
// Branded Chrome ignores --load-extension: use Playwright's Chromium, or set
// CHROME_PATH to another Chromium build.
const { test: base, expect, chromium } = require("@playwright/test");
const path = require("node:path");

const extension = path.resolve(__dirname, "../../../proj/github-pr-viewed-tree");
const URL_COMMIT = "https://github.com/o/r/commit/abc";

const test = base.extend({
  page: async ({}, use) => {
    const context = await chromium.launchPersistentContext("", {
      ...(process.env.CHROME_PATH ? { executablePath: process.env.CHROME_PATH } : { channel: "chromium" }),
      args: [`--disable-extensions-except=${extension}`, `--load-extension=${extension}`],
    });
    await use(await context.newPage());
    await context.close();
  },
});

const escapeHtml = (s) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;");

// `body` and `title` are HTML, as GitHub sends them.
async function openCommit(page, { title = "Plain title", body = "", ready = true }) {
  await page.route("https://github.com/**", (route) =>
    route.fulfill({
      contentType: "text/html",
      body: `<!doctype html><body><react-app><div class="commitMessageContainer__x"><span class="ws-pre-wrap" id="title"><div>${title}</div></span>${
        body && `<span class="ws-pre-wrap extended-commit-description-container" id="body">${body}</span>`
      }</div></react-app></body>`,
    }),
  );
  await page.goto(URL_COMMIT);
  if (ready) await hydrate(page);
}

// React adds this key to each node that it hydrates.
const hydrate = (page) =>
  page.evaluate(() => document.querySelectorAll("span").forEach((el) => (el["__reactFiber$test"] = {})));

const rendered = (page) => page.locator(".prv-commit-md");

test("renders the title and the body as Markdown", async ({ page }) => {
  await openCommit(page, {
    title: "## Title",
    body: escapeHtml("### Part\n**a:** one\n**b:** two\n\n```\nx <--- y\n```\n\n| f | m |\n|---|---|\n| `k` | v |\n\n- item"),
  });
  await expect(rendered(page)).toHaveCount(2);
  await expect(rendered(page).first().locator("h2")).toHaveText("Title");
  const body = rendered(page).last();
  await expect(body.locator("h3")).toHaveText("Part");
  await expect(body.locator("p br")).toHaveCount(1);
  await expect(body.locator("pre code")).toHaveText("x <--- y\n");
  await expect(body.locator("td code")).toHaveText("k");
  await expect(body.locator("li")).toHaveText("item");
  await expect(page.locator("#title")).toBeHidden();
  await expect(page.locator("#body")).toBeHidden();
});

test("leaves a title without a heading marker to GitHub", async ({ page }) => {
  await openCommit(page, { title: "1. Plain", body: "text" });
  await expect(rendered(page)).toHaveCount(1);
  await expect(page.locator("#title")).toBeVisible();
});

test("shows raw HTML as text and makes no unsafe link or image", async ({ page }) => {
  await openCommit(page, {
    body: escapeHtml(
      '<img src=x onerror="window.hit=1"> [bad](javascript:alert(1)) [data](data:text/html,x) [rel](docs/a.md) ![pic](https://example.com/a.png)',
    ),
  });
  const body = rendered(page);
  await expect(body).toContainText('<img src=x onerror="window.hit=1">');
  await expect(body).toContainText("rel (docs/a.md)");
  await expect(body.locator("img")).toHaveCount(0);
  expect(await body.locator("a").evaluateAll((links) => links.map((a) => a.getAttribute("href")))).toEqual([
    "https://example.com/a.png",
  ]);
  expect(await page.evaluate(() => window.hit)).toBeUndefined();
});

test("keeps the links that GitHub adds", async ({ page }) => {
  const link = (text, href) => `<a href="${href}">${text}</a>`;
  await openCommit(page, {
    body: [
      `Fix ${link("#12", "https://github.com/o/r/pull/12")}`,
      `[why](${link("abc123", "https://github.com/o/r/commit/abc123")})`,
      `&lt;${link("https://a.test/x_y_z", "https://a.test/x_y_z")}&gt;`,
      `\`&lt;${link("https://a.test/", "https://a.test/")}&gt;\``,
    ].join("\n\n"),
  });
  const body = rendered(page);
  await expect(body.locator("p")).toHaveText(["Fix #12", "why", "https://a.test/x_y_z", "<https://a.test/>"]);
  expect(await body.locator("a").evaluateAll((links) => links.map((a) => a.href))).toEqual([
    "https://github.com/o/r/pull/12",
    "https://github.com/o/r/commit/abc123",
    "https://a.test/x_y_z",
  ]);
});

for (const [signal, send] of [
  ["React's node key", hydrate],
  ["GitHub's loaded class", (page) => page.evaluate(() => document.querySelector("react-app").classList.add("loaded"))],
]) {
  test(`does not touch the page before ${signal}`, async ({ page }) => {
    await openCommit(page, { body: "**x**", ready: false });
    await page.waitForTimeout(500); // several render ticks
    await expect(rendered(page)).toHaveCount(0);
    await send(page);
    await expect(rendered(page).locator("strong")).toHaveText("x");
  });
}

for (const [reason, body] of [
  ["is too long to parse safely", "**x** ".repeat(2000)],
  ["makes the parser fail", "&gt;".repeat(9000)],
]) {
  test(`keeps GitHub's text when a message ${reason}`, async ({ page }) => {
    const next = '</span><span class="extended-commit-description-container">**next**';
    await openCommit(page, { body: body + next });
    await expect(rendered(page)).toHaveText("next"); // one bad message does not stop the others
    await expect(page.locator("#body")).toBeVisible();
  });
}

test("follows GitHub when it reuses or removes the message node", async ({ page }) => {
  await openCommit(page, { body: "**old**" });
  await expect(rendered(page).locator("strong")).toHaveText("old");
  await page.evaluate(() => (document.querySelector("#body").firstChild.data = "**new**"));
  await expect(rendered(page).locator("strong")).toHaveText("new");
  await page.evaluate(() => document.querySelector("#body").remove());
  await expect(rendered(page)).toHaveCount(0);
});
