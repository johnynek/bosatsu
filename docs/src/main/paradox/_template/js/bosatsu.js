// The guide's topic links double as destinations for old single-page bookmarks.
// Replace the entry so Back returns to the page that linked to the guide.
function followGuideBookmark() {
  const topic = document.getElementById(location.hash.slice(1));
  if (topic?.matches(".guide-chapters a[href]")) location.replace(topic.href);
}
followGuideBookmark();
window.addEventListener("hashchange", followGuideBookmark);

// Keep both menus available without JavaScript. On small screens start
// collapsed and let the native disclosure controls handle keyboard input.
const desktop = window.matchMedia("(min-width: 64rem)");
function setMenus() {
  document.querySelectorAll(".layout > nav > details").forEach(menu => {
    menu.open = desktop.matches;
  });
}
setMenus();
desktop.addEventListener("change", setMenus);

// Paradox emits empty permalink anchors and marks the current page with a class.
document.querySelectorAll("article a.anchor").forEach(link => {
  link.setAttribute("aria-label", "Link to " + link.parentElement.textContent);
});
document.querySelector(".sections a.active")?.setAttribute("aria-current", "page");

// Paradox puts snippet controls inside <pre>. Keep them outside the source
// so they don't get highlighted or scroll away with a long line.
document.querySelectorAll("pre > .copy-snippet").forEach(button => {
  const pre = button.parentElement;
  const code = pre.querySelector("code");
  const source = pre.querySelector(".go-to-source");
  const tools = document.createElement("div");
  tools.className = "snippet-tools";
  pre.before(tools);
  if (source) {
    source.textContent = source.pathname.split("/").pop();
    tools.append(source);
  }
  tools.append(button);
  button.hidden = !navigator.clipboard;
  button.textContent = "Copy";
  button.setAttribute("aria-live", "polite");
  button.addEventListener("click", async () => {
    try {
      await navigator.clipboard.writeText(code.textContent);
      button.textContent = "Copied";
    } catch {
      button.textContent = "Copy failed";
    }
    setTimeout(() => { button.textContent = "Copy"; }, 2000);
  });
});

// Extend Paradox's bundled highlighter for Bosatsu's Python-like syntax.
PR.registerLangHandler(PR.sourceDecorator({
  keywords: "as case def elif else enum exists export exposes external for " +
    "forall from if import in loop match matches operator package recur struct type",
  hashComments: true,
  multiLineStrings: true,
  types: /^[A-Z]\w*/
}), ["bosatsu"]);

// These fence languages otherwise use Prettify's generic code lexer,
// which reads e.g. // in an unquoted YAML URL as a comment.
PR.registerLangHandler(PR.sourceDecorator({
  keywords: "true false null",
  types: /^[\w-]+:(?!\S)/,
  hashComments: true
}), ["yaml"]);
PR.registerLangHandler(PR.sourceDecorator({
  keywords: "and break continue def elif else for if in load not or pass return False None True",
  hashComments: true,
  tripleQuotedStrings: true
}), ["starlark"]);
PR.registerLangHandler(PR.sourceDecorator({
  keywords: "syntax package import message enum oneof optional repeated reserved map " +
    "bool bytes double float int32 int64 string uint32 uint64",
  cStyleComments: true
}), ["proto"]);
PR.registerLangHandler(PR.sourceDecorator({
  keywords: "def defn do fn if let nil true false"
}), ["clojure"]);
prettyPrint();
