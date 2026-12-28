// Match all terms in one section. Preserve punctuation in identifiers,
// command-line options and operators, including the left-apply arrow.
function searchDocs(index, query) {
  const phrase = query.toLowerCase().replace(/::/g, " ").trim();
  if (!phrase) return [];
  const terms = phrase.replace(/\s+vs\.?\s+/g, " ").split(/\s+/);
  const matches = [];
  for (const entry of index) {
    const title = entry.title.toLowerCase();
    const page = entry.page.toLowerCase();
    const text = entry.text.toLowerCase();
    // Also match short page names such as "faq" and "cli".
    if (entry.url === phrase + ".html") {
      matches.push({ entry, score: 200 });
      continue;
    }
    // A package name alone should lead to the package.
    if (!terms.some(term => title.includes(term) || text.includes(term))) continue;
    if (!terms.every(term => title.includes(term) || page.includes(term) || text.includes(term))) continue;

    // Prefer exact symbols, then headings, then mentions in prose or examples.
    // Put design proposals after the user documentation.
    let score = entry.url.startsWith("design-docs/") ? -500 : 0;
    const name = entry.title.split("[")[0]; // Match List as well as List[a].
    const qualified = entry.page + "::" + name;
    // A package can export both a type (Platform) and a value (platform).
    if (name === query || qualified === query) score += 220;
    else if (name.toLowerCase() === phrase || page + " " + name.toLowerCase() === phrase) score += 200;
    if (title.endsWith("/" + phrase)) score += 100;
    if (title.replace(/[_-]/g, " ") === phrase) score += 80;
    if (title.startsWith(terms[0])) score += 10;
    if (title === page) score += 12;
    if (title.includes(phrase)) score += 40;
    const words = title.split(/[^a-z0-9_]+/);
    for (const term of terms) {
      if (words.includes(term)) score += 30;
      else if (title.includes(term)) score += 10;
      else if (page.includes(term)) score += 5;
    }
    if (text.includes(phrase)) score += text.indexOf(phrase) < 100 ? 10 : 5;
    matches.push({ entry, score });
  }
  return matches.sort((a, b) => b.score - a.score).map(match => match.entry);
}

function enableSearch() {
  const dialog = document.getElementById("search");
  if (!dialog.showModal) return;
  const open = document.getElementById("search-open");
  const input = dialog.querySelector("input");
  const examples = dialog.querySelector(".search-examples");
  const status = dialog.querySelector("[role=status]");
  const results = dialog.querySelector("ul");
  const base = new URL("../", document.currentScript.src);
  let loading = false;

  function resultLink(entry, query) {
    const link = document.createElement("a");
    link.href = new URL(entry.url, base);
    const context = document.createElement("small");
    const group = entry.url.startsWith("design-docs/") ? "Design docs" :
      entry.url.startsWith("generated/") ? "Core API" : "Documentation";
    context.textContent = entry.page === entry.title ? group : group + " / " + entry.page;
    const title = document.createElement("strong");
    title.textContent = entry.title;
    link.append(context, title);

    // Use text nodes throughout, including for source code and query matches.
    const text = entry.text.toLowerCase();
    const phrase = query.toLowerCase();
    const word = [phrase, ...phrase.split(/\s+|::/)].find(term => term && text.includes(term));
    const position = word ? text.indexOf(word) : -1;
    const start = Math.max(0, position - 44);
    const end = start + 142;
    const excerpt = document.createElement("span");
    if (position >= 0) {
      const mark = document.createElement("mark");
      mark.textContent = entry.text.slice(position, position + word.length);
      excerpt.append(start ? "…" : "", entry.text.slice(start, position), mark,
        entry.text.slice(position + word.length, end));
    } else {
      excerpt.textContent = entry.text.slice(start, end);
    }
    if (text.length > end) excerpt.append("…");
    if (text) link.append(excerpt);
    return link;
  }

  function render() {
    const query = input.value.trim();
    results.replaceChildren();
    examples.hidden = !!query;
    if (!window.bosatsuSearchIndex) {
      status.textContent = loading ? "Loading search…" : "Search could not load. Close and reopen to retry.";
      return;
    }
    status.textContent = "";
    if (!query) return;
    const matches = searchDocs(window.bosatsuSearchIndex, query);
    if (!matches.length) {
      status.textContent = "No matches. Try a shorter name or fewer words.";
      return;
    }
    status.textContent = matches.length === 1 ? "1 result" : `${matches.length} results`;
    function appendResults() {
      const start = results.childElementCount;
      for (const entry of matches.slice(start, start + 15)) {
        const item = document.createElement("li");
        item.append(resultLink(entry, query));
        results.append(item);
      }
      if (results.childElementCount < matches.length) {
        const item = document.createElement("li");
        const more = document.createElement("button");
        more.textContent = "Show more results";
        more.addEventListener("click", () => {
          const next = results.childElementCount - 1;
          item.remove();
          appendResults();
          results.children[next].firstElementChild.focus();
        });
        item.append(more);
        results.append(item);
      }
    }
    appendResults();
    results.scrollTop = 0;
  }

  function show() {
    if (!window.bosatsuSearchIndex && !loading) {
      loading = true;
      const script = document.createElement("script");
      script.src = new URL("js/search-index.js", base);
      script.onload = script.onerror = () => {
        loading = false;
        render();
      };
      document.head.append(script);
    }
    render();
    dialog.showModal();
    input.select();
  }

  open.hidden = false;
  open.addEventListener("click", show);
  document.addEventListener("keydown", event => {
    if (event.key === "/" && !dialog.open && !event.ctrlKey && !event.altKey && !event.metaKey &&
        !event.target.matches("input, textarea, select") && !event.target.isContentEditable) {
      event.preventDefault();
      show();
    }
  });
  dialog.querySelector(".search-box button").addEventListener("click", () => dialog.close());
  dialog.addEventListener("click", event => {
    if (event.target === dialog || event.target.closest("a")) dialog.close();
  });
  examples.addEventListener("click", event => {
    if (event.target.matches("button")) {
      input.value = event.target.textContent;
      input.focus();
      render();
    }
  });
  input.addEventListener("input", render);
  dialog.addEventListener("keydown", event => {
    if (event.isComposing) return;
    if (event.key === "Escape") {
      event.preventDefault();
      dialog.close();
    } else if (event.key === "Enter" && event.target === input) {
      results.querySelector("a")?.click();
    } else if (event.key === "ArrowDown" || event.key === "ArrowUp") {
      const links = [input, ...results.querySelectorAll("a, button")];
      const current = links.indexOf(event.target);
      if (current < 0) return;
      event.preventDefault();
      links[current + (event.key === "ArrowDown" ? 1 : -1)]?.focus();
    }
  });
}

if (typeof module !== "undefined") module.exports = searchDocs;
else enableSearch();
