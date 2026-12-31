// Isolated-world content script. Renders commit messages as Markdown on commit
// pages and in the expanded descriptions of the commits list.
// GitHub's own node stays in place, hidden by CSS, because React manages it.
// The rendered copy is a sibling. Makes no requests.
(() => {
  const BODY = ".extended-commit-description-container";
  const TITLE = `[class*="commitMessageContainer"] > .ws-pre-wrap:not(${BODY})`;
  const HEADING = /^#{1,6}\s+\S/;
  // marked needs quadratic time for input such as "*a *a *a". At this length the
  // worst case blocks the tab for about 1.6 s; 60,000 characters freeze it.
  const MAX_LENGTH = 10_000;
  const TAGS = new Set(
    "A BLOCKQUOTE BR CODE DEL EM H1 H2 H3 H4 H5 H6 HR INPUT LI OL P PRE STRONG TABLE TBODY TD TH THEAD TR UL".split(" "),
  );
  const ATTRS = new Set(["align", "checked", "disabled", "href", "start", "type"]);

  const escape = (s) => s.replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);

  // breaks: commit messages use single newlines on purpose, as GitHub comments do.
  const md = new marked.Marked({
    gfm: true,
    breaks: true,
    // No raw HTML: `undefined` makes the lexer read "<tag>" as text, so the
    // reader sees it. toDom() is the security boundary, not this option.
    tokenizer: { html: () => undefined, tag: () => undefined },
    renderer: {
      // Remote images can track the reader, so show a link.
      image: ({ href, text }) => `<a href="${escape(href)}">${escape(text || href)}</a>`,
    },
  });

  // Back to Markdown source. GitHub already links URLs, #123, @user and commit
  // ids; each link becomes a token, so that the parser cannot split it.
  function toSource(node) {
    const links = [];
    let nonce;
    do nonce = "prvlink" + Math.random().toString(36).slice(2, 10);
    while (node.textContent.includes(nonce));
    const walk = (n) => {
      if (n.nodeType === Node.TEXT_NODE) return n.data;
      if (n.nodeName === "A") return `${nonce}x${links.push(n) - 1}x`;
      const inner = [...n.childNodes].map(walk).join("");
      return n.nodeName === "CODE" ? "`" + inner + "`" : inner;
    };
    const token = new RegExp(`${nonce}x(\\d+)x`, "g");
    const autolink = new RegExp(`<(${nonce}x\\d+x)>`, "g");
    return { text: walk(node), links, token, autolink };
  }

  function safeHref(href) {
    if (/^\/(?!\/)/.test(href)) return href;
    try {
      return /^(https?|mailto):$/.test(new URL(href).protocol) ? href : null;
    } catch {
      return null; // relative path: it would resolve against the commit URL
    }
  }

  // Anyone can write a commit message: only listed tags, attributes and URL
  // schemes pass. DOMParser documents are inert, so nothing loads or runs here.
  function toDom({ text, links, token, autolink }) {
    const root = new DOMParser().parseFromString(md.parse(text), "text/html").body;

    for (const el of [...root.querySelectorAll("*")]) {
      if (!TAGS.has(el.nodeName)) {
        el.replaceWith(...el.childNodes);
        continue;
      }
      for (const { name } of [...el.attributes]) if (!ATTRS.has(name)) el.removeAttribute(name);
      if (el.nodeName !== "A") continue;
      const raw = (el.getAttribute("href") || "").replace(token, (_, i) => links[i].href);
      const href = safeHref(raw);
      if (href) {
        el.setAttribute("href", href);
        el.rel = "nofollow noreferrer";
      } else {
        el.replaceWith(...el.childNodes, ` (${raw})`);
      }
    }

    const texts = [];
    const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
    while (walker.nextNode()) texts.push(walker.currentNode);
    for (const t of texts) {
      const code = t.parentElement.closest("code");
      // <https://...> loses its brackets, but not in code.
      const parts = (code ? t.data : t.data.replace(autolink, "$1")).split(token); // text, link index, text, ...
      if (parts.length === 1) continue;
      const plain = code || t.parentElement.closest("a"); // no link in code or in a link
      t.replaceWith(
        ...parts.map((p, i) => (i % 2 === 0 ? p : plain ? links[p].textContent : links[p].cloneNode(true))),
      );
    }
    return [...root.childNodes];
  }

  // GitHub's node -> { key, out }. `out` is null when the message did not parse:
  // GitHub's plain text stays visible, and the same text is not parsed again.
  const rendered = new Map();

  function drop(src) {
    rendered.get(src)?.out?.remove();
    rendered.delete(src);
    src.removeAttribute("data-prv-md");
  }

  function render(src) {
    const key = [src.textContent, ...[...src.querySelectorAll("a")].map((a) => a.href)].join("\n");
    const cur = rendered.get(src);
    if (cur && cur.key === key && (!cur.out || cur.out.previousSibling === src)) return;
    drop(src);
    let nodes;
    try {
      nodes = toDom(toSource(src));
    } catch (e) {
      rendered.set(src, { key, out: null });
      console.warn("[prv] commit message not rendered", e);
      return;
    }
    const out = document.createElement("div");
    out.className = "markdown-body prv-commit-md";
    out.append(...nodes);
    src.after(out);
    src.setAttribute("data-prv-md", "source");
    rendered.set(src, { key, out });
  }

  const canRender = ({ textContent }) => /\S/.test(textContent) && textContent.length <= MAX_LENGTH;

  function run() {
    // GitHub hydrates server HTML; a change before that breaks hydration.
    if (document.querySelector("react-app:not(.loaded, [data-prv-hydrated])")) return;
    const titles = [...document.querySelectorAll(TITLE)].filter((t) => HEADING.test(t.textContent));
    const wanted = new Set([...titles, ...document.querySelectorAll(BODY)].filter(canRender));
    for (const src of [...rendered.keys()]) if (!wanted.has(src)) drop(src);
    for (const src of wanted) render(src);
  }

  let timer = 0;
  const schedule = () => {
    // Not a debounce: a busy page must not delay the first render.
    if (!timer) timer = setTimeout(() => ((timer = 0), run()), 100);
  };

  function start() {
    new MutationObserver(schedule).observe(document.body, {
      childList: true,
      subtree: true,
      characterData: true,
      attributes: true,
      attributeFilter: ["class", "data-prv-hydrated"], // react-app is ready
    });
    schedule();
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start);
  else start();
})();
