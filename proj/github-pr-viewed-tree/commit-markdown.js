// Isolated-world content script. Renders commit messages as Markdown on commit
// pages and in the expanded descriptions of the commits list.
// GitHub's own node stays in place, hidden by CSS, because React manages it.
// The rendered copy is a sibling. Makes no requests.
(() => {
  const BODY = ".extended-commit-description-container";
  const TITLE = `[class*="commitMessageContainer"] > .ws-pre-wrap:not(${BODY})`;
  const HEADING = /^#{1,6}\s+\S/;
  const TAGS = new Set(
    "A BLOCKQUOTE BR CODE DEL EM H1 H2 H3 H4 H5 H6 HR INPUT LI OL P PRE STRONG TABLE TBODY TD TH THEAD TR UL".split(" "),
  );

  const escape = (s) => s.replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);

  // breaks: commit messages use single newlines on purpose, as GitHub comments do.
  const md = new marked.Marked({
    gfm: true,
    breaks: true,
    // No raw HTML: `undefined` makes the lexer read "<tag>" as text.
    tokenizer: { html: () => undefined, tag: () => undefined },
    renderer: {
      html: ({ text }) => escape(text),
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
    const text = walk(node).replace(new RegExp(`<(${nonce}x\\d+x)>`, "g"), "$1");
    return { text, links, token };
  }

  function safeHref(href) {
    if (/^\/(?!\/)/.test(href)) return href;
    try {
      return /^(https?|mailto):$/.test(new URL(href).protocol) ? href : null;
    } catch {
      return null; // relative path: it would resolve against the commit URL
    }
  }

  function toDom({ text, links, token }) {
    const root = new DOMParser().parseFromString(md.parse(text), "text/html").body;

    for (const el of [...root.querySelectorAll("*")]) {
      if (!TAGS.has(el.nodeName)) {
        el.replaceWith(...el.childNodes);
        continue;
      }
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
      const parts = t.data.split(token); // text, link index, text, ...
      if (parts.length === 1) continue;
      const plain = t.parentElement.closest("a, code");
      t.replaceWith(
        ...parts.map((p, i) => (i % 2 === 0 ? p : plain ? links[p].textContent : links[p].cloneNode(true))),
      );
    }
    return [...root.childNodes];
  }

  const rendered = new Map(); // GitHub's node -> { key, out }

  function drop(src) {
    rendered.get(src)?.out.remove();
    rendered.delete(src);
    src.removeAttribute("data-prv-md");
  }

  function render(src) {
    const key = [src.textContent, ...[...src.querySelectorAll("a")].map((a) => a.href)].join("\n");
    const cur = rendered.get(src);
    if (cur && cur.key === key && cur.out.previousSibling === src) return;
    const out = cur?.out || document.createElement("div");
    out.className = "markdown-body prv-commit-md";
    out.replaceChildren(...toDom(toSource(src)));
    src.after(out);
    src.setAttribute("data-prv-md", "source");
    rendered.set(src, { key, out });
  }

  function run() {
    for (const src of [...rendered.keys()]) if (!src.isConnected) drop(src);
    // GitHub hydrates server HTML; a change before that breaks hydration.
    if (document.querySelector("react-app:not(.loaded, [data-prv-hydrated])")) return;
    const wanted = new Set(document.querySelectorAll(BODY));
    for (const t of document.querySelectorAll(TITLE)) if (HEADING.test(t.textContent)) wanted.add(t);
    for (const src of [...rendered.keys()]) if (!wanted.has(src)) drop(src);
    for (const src of wanted) {
      try {
        if (src.textContent.trim()) render(src);
        else drop(src);
      } catch (e) {
        drop(src); // GitHub's plain text stays visible
        console.warn("[prv] commit message not rendered", e);
      }
    }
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
