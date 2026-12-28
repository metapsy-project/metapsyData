# Builds the website: run source("pkgdown/build.R") from the package folder.
# It writes the list of functions shown on the left of the reference pages (from
# the "reference" part of _pkgdown.yml), then calls pkgdown::build_site().
# A plain build_site() also works, but does not update that list.

mt_functions <- function(pkg = ".") {
  pkg <- pkgdown::as_pkgdown(pkg)
  root <- "{{#site}}{{root}}{{/site}}"
  groups <- list()
  for (row in pkgdown:::data_reference_index(pkg)$rows) {
    if (!is.null(row$title)) groups[[length(groups) + 1]] <- list(title = row$title)
    groups[[length(groups)]]$topics <- c(groups[[length(groups)]]$topics, row$topics)
  }
  parts <- vapply(seq_along(groups), function(i) {
    links <- vapply(groups[[i]]$topics, function(topic) {
      name <- sub("[.]html$", "", topic$path)
      name <- gsub(".", ".<wbr>", name, fixed = TRUE)
      sprintf('<li><a href="%sreference/%s">%s</a></li>', root, topic$path, name)
    }, "")
    c(sprintf(paste0(
        '<li><button class="mt-fold" type="button" aria-controls="mt-part-%d" aria-expanded="true">%s',
        '<svg width="12" height="12" viewBox="0 0 16 16" aria-hidden="true" focusable="false"><path d="M6 3.5 10.5 8 6 12.5" ',
        'fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"/></svg></button>'),
        i, groups[[i]]$title),
      sprintf('<ul id="mt-part-%d">', i), links, "</ul></li>") |> paste(collapse = "\n")
  }, "")
  html <- c(
    '<nav class="mt-side" aria-label="Functions"><div class="mt-side-inner">',
    '<div class="mt-side-head"><button class="mt-side-toggle" type="button" aria-controls="mt-functions" aria-expanded="true" aria-label="Function list" title="Hide function list">',
    '<svg width="16" height="16" viewBox="0 0 16 16" aria-hidden="true" focusable="false"><path d="M10 3.5 5.5 8l4.5 4.5" fill="none" stroke="currentColor" stroke-width="1.25" stroke-linecap="round" stroke-linejoin="round"/></svg></button>',
    sprintf('<a class="mt-side-title" href="%sreference/index.html">Function Reference</a></div>', root),
    '<ul class="mt-tree" id="mt-functions">', parts, "</ul>", "</div></nav>", "<script>mtFunctions();</script>"
  )
  for (page in c("topic", "index")) {
    writeLines(html, file.path(pkg$src_path, "pkgdown", "templates", paste0("before-body-reference-", page, ".html")), useBytes = TRUE)
  }
}

mt_functions()
if (!isTRUE(getOption("mt.list.only"))) pkgdown::build_site(devel = FALSE, preview = FALSE)
