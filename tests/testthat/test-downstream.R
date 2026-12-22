# What the packages that use safeconduct rely on.
#
# cancensus, canivt and canpumf each test their use of safeconduct with
# safeconduct mocked out, so a change here in what a function returns or
# raises goes unnoticed by their tests and shows only when their users hit
# it. The tests below write down, one package at a time, the behaviour each
# relies on, with the place in its code that relies on it. They use neither
# the packages themselves nor the network: the packages depend on
# safeconduct, and loading them here would make each one's release part of
# safeconduct's check.
#
# A test here that has to change means a change downstream: update the
# package named in the test, and the comment, along with it. This file was
# started when `read_page()` stopped returning a refused read as a 403
# response (#6), which canivt's retry loop counted on and no test caught.

# A host that wants a browser, and a browser that is let through on its root
# and then reads `answer` (a value of `read_result()`). `...` goes to
# `fake_session()`: the documents and bodies opening the page meets, or
# `downloads` for URLs that cannot be opened as a page.
local_escort <- function(answer, ..., env = parent.frame()) {
  reset_cache()
  local_mocked_bindings(
    sc_probe = function(url, clearance = NULL)
      list(reachable = TRUE, status = 403L, challenged = TRUE, blocked = FALSE,
           type = "text/html", size = NA_real_, headers = list()),
    sc_headed_mode = function(headed = "auto") "headless",
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed)
      fake_chrome(fake_session(read = answer, ...), headed = headed),
    sc_wait_pass = function(session, url, timeout) a_clearance(url),
    .env = env)
  withr::defer(reset_cache(), envir = env)
}

refused_read <- function() read_result(403, "<title>Just a moment...</title>",
                                       headers = challenge_headers)

# --- shared by all three --------------------------------------------------

test_that("downstream: browser_available() is TRUE or FALSE with a reason", {
  # cancensus statcan_browser_status() reads attr(, "reason");
  # canpumf .statcan_browser_ok() and canivt test it with isTRUE().
  local_mocked_bindings(sc_browser_unavailable_reason = function() NULL)
  expect_true(isTRUE(browser_available()))
  local_mocked_bindings(sc_browser_unavailable_reason = function() "no Chrome here")
  a <- browser_available()
  expect_false(isTRUE(a))
  expect_type(attr(a, "reason"), "character")
})

test_that("downstream: errors are classed under safeconduct_error", {
  # cancensus statcan_browser_fetch() catches safeconduct_error and nothing
  # else; canivt ivt_transport_abort() singles out safeconduct_unavailable.
  withr::local_options(safeconduct.browser = FALSE)
  local_mocked_bindings(sc_probe = function(url, clearance = NULL)
    list(reachable = TRUE, status = 403L, challenged = TRUE, blocked = FALSE,
         type = "text/html", size = NA_real_, headers = list()))
  reset_cache()
  e <- expect_error(fetch("https://example.org/x.zip", withr::local_tempfile(),
                          quiet = TRUE, timeout = 60),
                    class = "safeconduct_unavailable")
  expect_s3_class(e, "safeconduct_error")
  expect_type(conditionMessage(e), "character")
  e <- expect_error(read_page("https://example.org/x.cfm", quiet = TRUE),
                    class = "safeconduct_unavailable")
  expect_s3_class(e, "safeconduct_error")
})

test_that("downstream: a transfer that fails is a safeconduct_error, not a bare curl error", {
  # cancensus statcan_browser_fetch() would let anything else through.
  e <- expect_error(fetch("file:///no/such/file.zip", withr::local_tempfile(), quiet = TRUE),
                    class = "safeconduct_download_error")
  expect_s3_class(e, "safeconduct_error")
})

# --- cancensus (R/statcan_downloads.R) -----------------------------------

test_that("downstream cancensus: browser_advice(url) is one string, or NULL with a browser", {
  # statcan_browser_status() puts it in its warning; it looks the function
  # up by name, so renaming it would silently drop the advice.
  local_mocked_bindings(sc_browser_unavailable_reason = function() "no Chrome here")
  adv <- browser_advice("https://www12.statcan.gc.ca/x.zip")
  expect_type(adv, "character")
  expect_length(adv, 1L)
  local_mocked_bindings(sc_browser_unavailable_reason = function() NULL)
  expect_null(browser_advice("https://www12.statcan.gc.ca/x.zip"))
})

test_that("downstream cancensus: fetch(url, destfile, quiet, timeout) writes destfile", {
  # statcan_browser_fetch() then checks destfile for a zip signature.
  src <- withr::local_tempfile(lines = "payload")
  dest <- withr::local_tempfile()
  expect_identical(fetch(paste0("file://", normalizePath(src)), dest,
                         quiet = TRUE, timeout = 60), dest)
  expect_identical(readLines(dest), "payload")
})

# --- canivt (R/net.R) ----------------------------------------------------

test_that("downstream canivt: read_page() returns a curl-shaped list", {
  # ivt_fetch_file() checks status_code and type and writes content;
  # ivt_fetch_final_url() reads url and headers[["location"]].
  local_escort(read_result(200, "<html></html>",
                           headers = list(`Content-Type` = "text/html; charset=UTF-8",
                                          Location = "https://example.org/b")))
  r <- read_page("https://example.org/a.cfm", quiet = TRUE)
  expect_named(r, c("url", "status_code", "type", "headers", "content"),
               ignore.order = TRUE)
  expect_type(r$url, "character")
  expect_identical(r$status_code, 200L)
  expect_identical(r$type, "text/html; charset=utf-8")
  expect_identical(r$headers[["location"]], "https://example.org/b")
  expect_type(r$content, "raw")
})

test_that("downstream canivt: a host's own HTTP error status is returned, not raised", {
  # ivt_fetch_file() reports "answered HTTP status ..." from status_code.
  local_escort(read_result(404, "not here", headers = list(`content-type` = "text/plain")))
  r <- read_page("https://example.org/gone.cfm", quiet = TRUE)
  expect_identical(r$status_code, 404L)
})

test_that("downstream canivt: a refused read is safeconduct_not_passed, reason challenged, with its status", {
  # ivt_read_page() retries in a fresh browser on this, as it does on a
  # returned 403 or 429 (safeconduct 0.1.1 returned the refusal as a 403),
  # and passes e$status on to the escorted download's message. It must not
  # open a window: ivt_read_page() reads up to six times.
  # Opening the page is no way in either: Chrome would download the URL.
  local_escort(function(expr) refused_read(), downloads = "a\\.cfm")
  e <- expect_error(read_page("https://example.org/a.cfm", quiet = TRUE),
                    class = "safeconduct_not_passed")
  expect_identical(e$reason, "challenged")
  expect_identical(e$status, 403L)
})

test_that("downstream canivt: a read served by opening the page is shaped like any other", {
  # The page's own request is answered with the check, opening the page is
  # served (www12, #6); ivt_fetch_file() and ivt_fetch_final_url() read the
  # result as they read a curl response.
  local_escort(function(expr) refused_read(),
               events = list(doc_event(200, list(`Content-Type` = "text/html; charset=UTF-8"),
                                       requestId = "p1", url = "https://example.org/a.cfm")),
               bodies = list(p1 = "<html></html>"))
  r <- read_page("https://example.org/a.cfm", quiet = TRUE)
  expect_named(r, c("url", "status_code", "type", "headers", "content"),
               ignore.order = TRUE)
  expect_identical(r$url, "https://example.org/a.cfm")
  expect_identical(r$status_code, 200L)
  expect_identical(r$type, "text/html; charset=utf-8")
  expect_identical(r$headers[["content-type"]], "text/html; charset=utf-8")
  expect_identical(rawToChar(r$content), "<html></html>")
  expect_null(attr(r, "browser"))
})

test_that("downstream canivt: page_html() raises safeconduct_http_error on a non-2xx status", {
  # ivt_fetch_html() leaves the status check to page_html().
  skip_if_not_installed("xml2")
  r <- list(url = "https://example.org/a", status_code = 403L,
            type = "text/html", headers = list(), content = charToRaw("<html></html>"))
  e <- expect_error(page_html(r), class = "safeconduct_http_error")
  expect_s3_class(e, "safeconduct_error")
})

# --- canpumf (R/statcan_fetch.R, R/helpers.R) ----------------------------

test_that("downstream canpumf: read_page(session = NULL) reads without a session", {
  # .statcan_read_html() passes .statcan_browser_state$session, which is
  # NULL outside a crawl, along with headed = "auto" or FALSE.
  local_escort(read_result(200, "<html><title>t</title></html>",
                           headers = list(`content-type` = "text/html")))
  r <- read_page("https://example.org/a.cfm", session = NULL, quiet = TRUE,
                 headed = FALSE)
  expect_identical(r$status_code, 200L)
  skip_if_not_installed("xml2")
  expect_s3_class(page_html(r), "xml_document")
})

test_that("downstream canpumf: a session reads, and a refused read raises", {
  # .statcan_with_browser() opens one session for a crawl and closes it;
  # .statcan_read_html() turns an error or a non-2xx status into its own
  # network error, so a refusal must not come back as a 2xx.
  local_escort(read_result(200, "<html></html>", headers = list(`content-type` = "text/html")))
  s <- browser_session("https://example.org/", quiet = TRUE, headed = FALSE)
  expect_s3_class(s, "safeconduct_session")
  r <- read_page("https://example.org/a.cfm", session = s, quiet = TRUE, headed = FALSE)
  expect_identical(r$status_code, 200L)
  close(s)

  local_escort(function(expr) refused_read(), downloads = "a\\.cfm")
  s <- browser_session("https://example.org/", quiet = TRUE, headed = FALSE)
  expect_error(read_page("https://example.org/a.cfm", session = s, quiet = TRUE),
               class = "safeconduct_error")
  close(s)
})

test_that("downstream canpumf: fetch() takes headed", {
  # .pumf_download() passes quiet, timeout and headed.
  src <- withr::local_tempfile(lines = "payload")
  dest <- withr::local_tempfile()
  fetch(paste0("file://", normalizePath(src)), dest, quiet = TRUE,
        timeout = 3600, headed = FALSE)
  expect_identical(readLines(dest), "payload")
})
