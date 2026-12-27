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

// Extend Paradox's bundled highlighter for Bosatsu's Python-like syntax.
PR.registerLangHandler(PR.sourceDecorator({
  keywords: "as case def elif else enum export external for from if import in " +
    "loop match matches operator package recur struct type",
  hashComments: true,
  multiLineStrings: true,
  types: /^[A-Z]\w*/
}), ["bosatsu"]);
prettyPrint();
