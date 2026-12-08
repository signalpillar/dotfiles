// Isolated-world content script. Merges viewed state from three sources,
// newest observation wins, and marks matching File Tree rows:
//   1. page JSON (embedded data + the page's own fetch/XHR), via page-hook.js
//   2. Viewed toggles currently rendered in the diff list
//   3. chrome.storage.local, so marks survive reloads / unloaded diffs
// Files are keyed by GitHub's anchor id: diff-<sha256(path)>.
(() => {
  const HEX64 = /^[0-9a-f]{64}$/;
  const DIFF_ID = /diff-([0-9a-f]{64})/;
  const TOGGLES = 'button[aria-label="Viewed"], button[aria-label="Not Viewed"], input.js-reviewed-checkbox';
  const MAX_AGE_MS = 90 * 24 * 3600 * 1000;

  let pr = prKey();
  let map = new Map(); // hash -> { v: boolean, t: number }
  let paths = new Map(); // hash -> file path (from page data / tree labels)
  let folders = new Map(); // folder path -> Set of leaf hashes seen while expanded
  let stats = new Map(); // hash -> [additions, deletions]
  let live = new Set(); // hashes whose Viewed toggle is rendered: the DOM is the truth for them
  let folderFiles = new WeakMap(); // folder row element -> Set of leaf hashes last seen expanded
  const hashCache = new Map();

  const debug = (...a) => {
    try {
      if (localStorage.prvDebug) console.debug("[prv]", ...a);
    } catch {}
  };

  function prKey() {
    const m = location.pathname.match(/^\/([^/]+)\/([^/]+)\/pull\/(\d+)/);
    return m ? `${m[1]}/${m[2]}#${m[3]}` : null;
  }

  async function hashPath(path) {
    let h = hashCache.get(path);
    if (h) return h;
    const buf = await crypto.subtle.digest("SHA-256", new TextEncoder().encode(path));
    h = [...new Uint8Array(buf)].map((b) => b.toString(16).padStart(2, "0")).join("");
    hashCache.set(path, h);
    return h;
  }

  function set(hash, v, t = Date.now()) {
    const cur = map.get(hash);
    if (t === Infinity) t = Date.now(); // rendered toggle: always wins
    else if (cur && cur.t > t) return false;
    if (cur && cur.v === v) return false;
    map.set(hash, { v, t });
    return true;
  }

  let saveTimer = 0;
  function save() {
    clearTimeout(saveTimer);
    const key = pr;
    const snapshot = {};
    for (const h of new Set([...map.keys(), ...stats.keys()])) {
      const m = map.get(h);
      const s = stats.get(h);
      snapshot[h] = [m ? m.v : null, m ? m.t : 0, paths.get(h) || "", s ? s[0] : null, s ? s[1] : null];
    }
    saveTimer = setTimeout(() => {
      if (key) chrome.storage.local.set({ ["prv:" + key]: { u: Date.now(), e: snapshot } });
    }, 300);
  }

  async function load(key) {
    const k = "prv:" + key;
    const all = await chrome.storage.local.get(null);
    const stale = Object.keys(all).filter((x) => x.startsWith("prv:") && Date.now() - (all[x]?.u || 0) > MAX_AGE_MS);
    if (stale.length) chrome.storage.local.remove(stale);
    if (key !== pr) return;
    for (const [h, [v, t, path, add, del]] of Object.entries(all[k]?.e || {})) {
      if (typeof v === "boolean") set(h, v, t);
      if (path && !paths.has(h)) paths.set(h, path);
      if (Number.isInteger(add) && Number.isInteger(del) && !stats.has(h)) stats.set(h, [add, del]);
    }
    debug("loaded", map.size, "from storage");
    render();
  }

  function hashFromNode(el) {
    const own = el.id && el.id.match(DIFF_ID);
    if (own) return own[1];
    const a = el.querySelector('a[href*="#diff-"]');
    const m = a && a.getAttribute("href").match(DIFF_ID);
    return m ? m[1] : null;
  }

  async function rowHash(row) {
    const h = hashFromNode(row);
    if (h) return h;
    // React tree fallback: path carried on the row itself.
    const path = row.getAttribute("data-path") || row.getAttribute("data-file-path") || row.id;
    return path && /[./]/.test(path) && !path.startsWith("file-tree") ? hashPath(path) : null;
  }

  // "12 additions & 3 deletions" from screen-reader text / aria-labels of a diff header.
  const STAT_TEXT = /(\d[\d,]*)\s+additions?\b\D{0,20}?(\d[\d,]*)\s+deletions?\b/i;
  function domStats(box) {
    for (const el of box.querySelectorAll('.sr-only, [aria-label], [class*="VisuallyHidden"], [class*="visually-hidden"]')) {
      const m = (el.getAttribute("aria-label") || el.textContent || "").match(STAT_TEXT);
      if (m) return [+m[1].replace(/,/g, ""), +m[2].replace(/,/g, "")];
    }
    return null;
  }

  function setStats(hash, s) {
    const cur = stats.get(hash);
    if (cur && cur[0] === s[0] && cur[1] === s[1]) return false;
    stats.set(hash, s);
    return true;
  }

  async function scanToggles() {
    let changed = false;
    const seen = new Set();
    for (const t of document.querySelectorAll(TOGGLES)) {
      const box = t.closest('[id^="diff-"]');
      let hash = box && box.id.match(DIFF_ID)?.[1];
      const p = t.closest("[data-tagsearch-path], [data-file-path]");
      if (!hash) {
        const path = p && (p.getAttribute("data-tagsearch-path") || p.getAttribute("data-file-path"));
        if (path) hash = await hashPath(path);
      }
      if (!hash) continue;
      const v = t instanceof HTMLInputElement ? t.checked : t.getAttribute("aria-pressed") === "true";
      seen.add(hash);
      changed = set(hash, v, Infinity) || changed;
      const s = domStats(box || p || t.parentElement);
      if (s) changed = setStats(hash, s) || changed;
    }
    live = seen;
    if (changed) save();
  }

  function label(row) {
    const ids = row.getAttribute("aria-labelledby");
    const el = (ids && document.getElementById(ids.split(" ")[0])) || row.firstElementChild || row;
    return (el.textContent || "").trim().split("\n")[0].trim();
  }

  const parentRow = (row) => row.parentElement && row.parentElement.closest('[role="treeitem"]');

  // Path built from the labels of the row and its ancestor folders.
  function treePath(row) {
    const parts = [];
    for (let r = row; r; r = parentRow(r)) parts.unshift(label(r));
    return parts.filter(Boolean).join("/");
  }

  // Collapsed folders render no children in GitHub's React tree, so folder
  // state is computed here, not with CSS :has(). An expanded folder uses
  // exactly its rendered leaves; a collapsed one reuses what was seen on the
  // same row element (or same path) while expanded, plus known paths under it.
  function renderFolders() {
    let dimmed = 0;
    for (const row of document.querySelectorAll('[role="treeitem"][aria-expanded]')) {
      const key = treePath(row);
      let files;
      if (row.getAttribute("aria-expanded") === "true") {
        files = new Set();
        for (const leaf of row.querySelectorAll('[role="treeitem"]:not([aria-expanded])')) {
          const h = leaf.getAttribute("data-prv-hash");
          if (h) files.add(h);
        }
        folderFiles.set(row, files);
        if (key) folders.set(key, files);
      } else {
        files = new Set(folderFiles.get(row) || (key && folders.get(key)) || []);
        if (key) for (const [h, path] of paths) if (path.startsWith(key + "/")) files.add(h);
      }
      const viewed = files.size > 0 && [...files].every((h) => map.get(h)?.v);
      if (viewed) dimmed++;
      if (viewed && row.getAttribute("data-prv-folder") !== "viewed") row.setAttribute("data-prv-folder", "viewed");
      else if (!viewed && row.hasAttribute("data-prv-folder")) row.removeAttribute("data-prv-folder");
    }
    return dimmed;
  }

  const fmt = (n) => n.toLocaleString("en-US");

  // Floating summary: lines (+/-) in viewed files vs. the rest. Built with
  // textContent only; lives outside GitHub's React roots.
  function renderProgress() {
    let box = document.getElementById("prv-progress");
    const onFiles = /\/pull\/\d+\/(files|changes)/.test(location.pathname);
    if (!onFiles || stats.size === 0) {
      if (box) box.remove();
      return;
    }
    let ra = 0, rd = 0, la = 0, ld = 0, rf = 0, nostat = 0;
    const files = new Set([...stats.keys()]);
    for (const [h, m] of map) if (m.v) files.add(h);
    for (const h of files) {
      const viewed = !!map.get(h)?.v;
      const s = stats.get(h);
      if (viewed) rf++;
      if (!s) {
        nostat++;
        continue;
      }
      if (viewed) (ra += s[0]), (rd += s[1]);
      else (la += s[0]), (ld += s[1]);
    }
    const total = ra + rd + la + ld;
    const pct = total ? Math.round(((ra + rd) / total) * 100) : 0;
    if (!box) {
      box = document.createElement("div");
      box.id = "prv-progress";
      box.title = "GitHub PR Viewed Tree: click to collapse";
      box.addEventListener("click", () => box.classList.toggle("prv-min"));
      for (const c of ["prv-head", "prv-bar", "prv-rows"]) {
        const d = document.createElement("div");
        d.className = c;
        box.appendChild(d);
      }
      box.querySelector(".prv-bar").appendChild(document.createElement("span"));
      document.body.appendChild(box);
    }
    box.querySelector(".prv-head").textContent = `Reviewed ${pct}% · ${rf}/${files.size} files`;
    box.querySelector(".prv-bar > span").style.width = pct + "%";
    const rows = box.querySelector(".prv-rows");
    rows.replaceChildren(
      ...[
        ["Reviewed", ra, rd],
        ["Left", la, ld],
      ].map(([name, a, d]) => {
        const row = document.createElement("div");
        const n = document.createElement("span");
        n.textContent = name;
        const add = document.createElement("span");
        add.className = "prv-add";
        add.textContent = "+" + fmt(a);
        const del = document.createElement("span");
        del.className = "prv-del";
        del.textContent = "\u2212" + fmt(d);
        row.append(n, add, del);
        return row;
      }),
    );
    if (nostat) {
      const note = document.createElement("div");
      note.className = "prv-note";
      note.textContent = `${nostat} file${nostat > 1 ? "s" : ""} without line counts yet`;
      rows.appendChild(note);
    }
  }

  async function render() {
    if (!pr) return;
    const rows = document.querySelectorAll('[role="treeitem"]:not([aria-expanded])');
    let marked = 0;
    for (const row of rows) {
      const hash = await rowHash(row);
      if (hash) {
        if (row.getAttribute("data-prv-hash") !== hash) row.setAttribute("data-prv-hash", hash);
        if (!paths.has(hash)) paths.set(hash, treePath(row));
      }
      const viewed = !!(hash && map.get(hash)?.v);
      if (viewed) marked++;
      if (viewed && row.getAttribute("data-prv") !== "viewed") row.setAttribute("data-prv", "viewed");
      else if (!viewed && row.hasAttribute("data-prv")) row.removeAttribute("data-prv");
    }
    const dimmed = renderFolders();
    renderProgress();
    debug("render", { rows: rows.length, marked, known: map.size, withLines: stats.size, dimmedFolders: dimmed });
  }

  let tick = 0;
  function schedule() {
    clearTimeout(tick);
    tick = setTimeout(async () => {
      const key = prKey();
      if (key !== pr) {
        pr = key;
        map = new Map();
        paths = new Map();
        folders = new Map();
        stats = new Map();
        live = new Set();
        folderFiles = new WeakMap();
        if (!pr) {
          renderProgress();
          return;
        }
        window.postMessage({ __prvScan: true }, location.origin);
        load(pr);
      }
      if (!pr) return;
      await scanToggles();
      await render();
    }, 150);
  }

  window.addEventListener("message", async (e) => {
    if (e.source !== window || e.origin !== location.origin || !e.data || !e.data.__prv || !Array.isArray(e.data.entries)) return;
    if (!pr) return;
    const t = Date.now();
    let changed = false;
    for (const { hash, path, viewed, add, del } of e.data.entries) {
      const h = typeof hash === "string" && HEX64.test(hash) ? hash : typeof path === "string" ? await hashPath(path) : null;
      if (h && typeof path === "string" && path) paths.set(h, path);
      if (h && typeof viewed === "boolean" && !live.has(h)) changed = set(h, viewed, t) || changed;
      if (h && Number.isInteger(add) && Number.isInteger(del)) changed = setStats(h, [add, del]) || changed;
    }
    debug(e.data.source, e.data.entries.length, "entries");
    if (changed) save();
    schedule(); // rescan rendered toggles so stale page data never sticks
  });

  if (pr) load(pr);
  document.addEventListener("click", schedule, true);
  document.addEventListener("change", schedule, true);

  function start() {
    new MutationObserver(schedule).observe(document.body, {
      childList: true,
      subtree: true,
      attributes: true,
      attributeFilter: ["aria-pressed", "checked", "aria-expanded"],
    });
    schedule();
  }
  if (document.body) start();
  else document.addEventListener("DOMContentLoaded", start);
})();
