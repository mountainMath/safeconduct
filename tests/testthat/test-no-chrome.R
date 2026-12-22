# A machine with no Chrome or Chromium at all (#5). The other tests replace
# the browser finder; these leave it alone, so that what chromote really
# finds on such a machine is what safeconduct answers to. They run only where
# SAFECONDUCT_NO_CHROME is "true", as in the no-chrome GitHub workflow, whose
# container has no browser installed. The probe is the one thing replaced:
# the server's refusal is what makes a browser needed, and that should not
# depend on how Cloudflare treats a CI runner on the day.

skip_if_not(identical(Sys.getenv("SAFECONDUCT_NO_CHROME"), "true"),
            "only on a machine with no browser (SAFECONDUCT_NO_CHROME)")

# Every route that may open a browser, called as a caller would, with the
# conditions it signals collected: the error, and any message or warning
# that came before it.
routes <- function(url) {
  list(
    fetch = function() fetch(url, file.path(tempdir(), "x.zip"), quiet = TRUE),
    read_page = function() read_page(url, quiet = TRUE),
    page_html = function() page_html(url),
    clearance = function() clearance(url, quiet = TRUE),
    download_in_browser = function()
      download_in_browser(url, file.path(tempdir(), "x.zip"), quiet = TRUE),
    browser_session = function() browser_session(url, quiet = TRUE))
}

conditions_of <- function(f) {
  seen <- list()
  err <- tryCatch(
    withCallingHandlers(f(),
      message = function(m) { seen[[length(seen) + 1L]] <<- m; invokeRestart("muffleMessage") },
      warning = function(w) { seen[[length(seen) + 1L]] <<- w; invokeRestart("muffleWarning") }),
    error = function(e) e)
  list(error = err, before = seen)
}

check_every_route <- function(advice_pattern) {
  url <- "https://example.org/data/x.zip"
  local_mocked_bindings(sc_probe = function(url, clearance = NULL)
    list(reachable = TRUE, status = 403L, challenged = TRUE, blocked = FALSE,
         type = "text/html", size = NA_real_, headers = list()))
  for (name in names(routes(url))) {
    reset_cache()
    got <- conditions_of(routes(url)[[name]])
    expect_s3_class(got$error, "safeconduct_unavailable")
    expect_match(conditionMessage(got$error), advice_pattern, info = name)
    expect_match(conditionMessage(got$error), "^'example.org' needs a browser",
                 info = name)
    # Nothing of chromote's, or anyone's, comes out before the error.
    expect_length(got$before, 0L)
  }
}

test_that("there is no browser here, and the package says so", {
  withr::local_envvar(CHROMOTE_CHROME = NA)
  expect_null(suppressMessages(chromote::find_chrome()))
  expect_false(isTRUE(browser_available()))
  expect_match(attr(browser_available(), "reason"), "no Chrome or Chromium")
  expect_match(browser_advice(), "Install Google Chrome")
})

test_that("every route that needs a browser fails with the install advice", {
  withr::local_envvar(CHROMOTE_CHROME = NA)
  check_every_route("Install Google Chrome")
})

test_that("CHROMOTE_CHROME pointing nowhere gives advice, not a failed start", {
  withr::local_envvar(CHROMOTE_CHROME = file.path(tempdir(), "no-such-chrome"))
  check_every_route("does not exist")
})

test_that("an empty CHROMOTE_CHROME is no browser either", {
  withr::local_envvar(CHROMOTE_CHROME = "")
  expect_false(isTRUE(browser_available()))
  check_every_route("Install Google Chrome|does not exist")
})

test_that("a request the server does not refuse needs no browser", {
  withr::local_envvar(CHROMOTE_CHROME = NA)
  local_mocked_bindings(
    sc_probe = function(url, clearance = NULL)
      list(reachable = TRUE, status = 200L, challenged = FALSE, blocked = FALSE,
           type = "text/plain", size = 3, headers = list()),
    sc_curl_download = function(url, destfile, ...) {
      writeLines("ok", destfile)
      invisible(destfile)
    })
  dest <- withr::local_tempfile()
  expect_no_error(fetch("https://example.org/x.txt", dest, quiet = TRUE))
  expect_true(file.exists(dest))
})
