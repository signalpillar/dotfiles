# GitHub PR Viewed Tree

Brave/Chrome MV3 extension. Marks files you ticked as **Viewed** in the GitHub pull request file tree (dimmed row + green check). No API token, no extra requests.

It also renders commit messages as Markdown, on commit pages and in the commits list.

## Install (dev mode)
1. `brave://extensions` / `chrome://extensions` -> enable **Developer mode**
2. **Load unpacked** -> select this folder
3. Reload the extension after edits.

## How it works
- `page-hook.js` (page world): reads viewed state from GitHub's embedded page JSON and the page's own fetch/XHR responses.
- `content.js`: merges that with Viewed toggles rendered in the diff list and `chrome.storage.local` (per PR, pruned after 90 days); newest observation wins.
- Tree rows and diffs are matched by GitHub's anchor id `diff-<sha256(path)>`.
- Folders dim when all their files are viewed, also while collapsed (state remembered from page data paths and the files seen while expanded).

- Bottom-right pill: reviewed % by changed lines, viewed/total files, and +/− lines reviewed vs. left. Click to collapse. Line counts come from page data or the diff header's screen-reader text.

### Commit messages
- `commit-markdown.js` renders the message body, and the title when it starts with `#`.
- It waits until React has hydrated the message (signal from `page-hook.js`), and leaves GitHub's own node in place.
- Single newlines stay line breaks, as in GitHub comments.
- GitHub's links (`#123`, `@user`, commit ids, URLs) stay links.
- Raw HTML shows as text, and an image shows as a link.
- A message longer than 10,000 characters stays plain text, because a crafted one can freeze the tab.
- `vendor/marked.umd.js` is [marked](https://github.com/markedjs/marked) 18.0.11 (MIT), without its source map line.

## Debug
`localStorage.prvDebug = 1` in the page console, reload, watch `[prv]` logs.

## Test
The tests load the unpacked extension against local pages, without network access.
They need Playwright's Chromium, or `CHROME_PATH` set to another Chromium build.

```bash
npm --prefix prototype.tests/github-pr-viewed-tree test
```
