<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>$page.title$$if(!page.home.active)$ · $page.home.title$$endif$</title>
<meta name="description" content="$page.properties.("project.description")$">
<link rel="canonical" href="$page.properties.("canonical.base_url")$$page.self.absolute.href$">
<link rel="stylesheet" href="$page.base$css/bosatsu.css">
<script defer src="$page.base$lib/prettify/prettify.js"></script>
<script defer src="$page.base$lib/prettify/lang-scala.js"></script>
<script defer src="$page.base$js/bosatsu.js"></script>
</head>
<body>
<a class="skip" href="#docs">Skip to content</a>
<header>
  <div class="masthead">
    <a class="brand" href="$page.home.href$">
      <svg width="36" height="32" viewBox="0 0 36 32" fill="currentColor" aria-hidden="true">
        <path d="M18 1Q8 12 18 24Q28 12 18 1Z"/>
        <path d="M2 9Q3 27 18 30Q15 14 2 9M34 9Q33 27 18 30Q21 14 34 9Z"/>
      </svg>
      Bosatsu
    </a>
    <span class="version">$page.properties.("project.version.short")$</span>
    <nav aria-label="Quick links">
      <a href="$page.base$generated/core_alpha/index.html">Core API</a>
      <a class="github" href="https://github.com/johnynek/bosatsu">GitHub</a>
      <a class="try" href="https://johnynek.github.io/bosatsu/compiler/">Try Bosatsu</a>
    </nav>
  </div>
</header>
<div class="layout">
  <nav class="sections" aria-label="Documentation">
    <details open>
      <summary>Documentation</summary>
      $page.navigation$
    </details>
  </nav>
  $if(page.subheaders)$
  <nav class="outline" aria-label="On this page">
    <details open>
      <summary>On this page</summary>
      $page.toc$
    </details>
  </nav>
  $endif$
  <main id="docs" tabindex="-1"$if(page.home.active)$ class="home"$endif$>
    $if(!page.home.active)$
    <nav class="breadcrumbs" aria-label="Breadcrumb">$page.breadcrumbs$</nav>
    $endif$
    <article>
      $page.content$
    </article>
    <footer>
      $if(page.source_url)$<a href="$page.source_url$">Page source</a>$endif$
      $if(page.next.html)$<span>Next $page.next.html$</span>$endif$
    </footer>
  </main>
</div>
</body>
</html>
