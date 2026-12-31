# These tests replace all requests, so they run without an internet connection.

response = function(status, body = ""){
  structure(list(status_code = as.integer(status), content = charToRaw(body),
                 headers = structure(list(), class = c("insensitive", "list"))),
            class = "response")
}

record = function(id, version, submitted = TRUE, doi = "10.5281/zenodo.1"){
  sprintf(paste0('{"id": %d, "conceptdoi": "%s", "doi": "10.5281/zenodo.%d", ',
                 '"title": "Version %s", "modified": "2026-01-02T00:00:00", "submitted": %s, ',
                 '"metadata": {"version": "%s", "license": "odc-by", ',
                 '"related_identifiers": [{"identifier": "https://github.com/x/%s"}]}, ',
                 '"files": [{"filename": "a/x-%s.zip", "links": {"self": "s", "download": "d/draft"}}]}'),
          id, doi, id, version, tolower(submitted), version, version, version)
}

copy = paste0("[", paste(
  record(11, "24.0.0"), record(12, "24.0.1"), record(13, "25.0.0", submitted = FALSE),
  record(14, "26.0.0", doi = "10.5281/zenodo.2"), sep = ","), "]")

# Answer requests to Zenodo with `zenodo()`, and those to the docs with `docs`
mockRequests = function(zenodo, docs = response(200, copy), env = parent.frame()){
  local_mocked_bindings(
    GET = function(url, ...) if (grepl("zenodo.org/api", url, fixed = TRUE)) zenodo() else docs,
    .package = "httr", .env = env)
  local_mocked_bindings(
    getURL = function(url, ...){
      if (grepl("data-index.csv", url)) return("shorthand;repo;url;doi\nx;data-x;x;10.5281/zenodo.1")
      if (grepl("last_search", url)) return("2025-01-01")
      if (grepl("variable_description", url)) return('{"study": "Study"}')
      "\"\";study;n\n1;A;2,5\n"
    }, .package = "RCurl", .env = env)
  home = withr::local_tempdir(.local_envir = env)
  withr::local_envvar(HOME = home, ZENODO_ACCESS_TOKEN = NA, .local_envir = env)
  withr::local_options(browser = function(url) invisible(), .local_envir = env)
}

quietly = function(expr) { utils::capture.output(res <- suppressMessages(expr)); res }

test_that("drafts and other databases are left out, and file links are public", {
  mockRequests(function() response(403))
  m = getMetadataCopy("10.5281/zenodo.1")
  expect_equal(m$metadata$version, c("24.0.0", "24.0.1"))
  expect_equal(m$files[[2]]$links$self,
               "https://zenodo.org/api/records/12/files/a/x-24.0.1.zip/content")
})

test_that("getData() uses the copy whenever Zenodo is of no use", {
  answers = list(function() response(403, '{"message": "Forbidden"}'),
                 function() response(503),
                 function() response(200, "<html>Checking your browser</html>"),
                 function() response(200, '{"hits": {"hits": [], "total": 0}}'),
                 function() stop("Timeout was reached"))
  for (zenodo in answers){
    mockRequests(zenodo)
    utils::capture.output(expect_message(d <- getData("x"), "Using the copy"))
    expect_equal(d$version, "24.0.1")
    expect_equal(d$version.doi, "10.5281/zenodo.12")
    expect_match(d$repository.download.url, "records/12/files")
    expect_equal(d$data$n, 2.5)
    expect_equal(d$license, "odc-by")
  }
  expect_equal(quietly(getData("x", version = "24.0.0", include.metadata = FALSE))$study, "A")
  expect_error(quietly(getData("x", version = "25.0.0")), "very recent release may be missing")
})

test_that("a clear error names both sources, without the token", {
  mockRequests(function() stop("Timeout: https://zenodo.org/api/records?access_token=SECRET&page=1"),
               docs = response(500))
  withr::local_envvar(ZENODO_ACCESS_TOKEN = "SECRET")
  err = tryCatch(quietly(getData("x")), error = conditionMessage)
  expect_match(err, "Zenodo: Timeout.*docs.metapsy.org: HTTP status 500")
  expect_no_match(err, "SECRET")
})

test_that("a saved token is kept if Zenodo does not answer, and removed if rejected", {
  mockRequests(function() stop("Timeout was reached"))
  file = file.path(Sys.getenv("HOME"), ".Renviron")
  writeLines("ZENODO_ACCESS_TOKEN=abc", file)
  quietly(getData("x"))
  expect_equal(readLines(file), "ZENODO_ACCESS_TOKEN=abc")
  Sys.unsetenv("ZENODO_ACCESS_TOKEN")
  mockRequests(function() response(401))
  file = file.path(Sys.getenv("HOME"), ".Renviron")
  writeLines("ZENODO_ACCESS_TOKEN=abc", file)
  quietly(getData("x"))
  expect_length(readLines(file), 0)
})
