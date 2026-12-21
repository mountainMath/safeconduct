# Nothing here reaches the network: probes and the browser are mocked, and the
# curl path is exercised on `file://` URLs.

unchallenged <- function(url, clearance = NULL)
  list(reachable = TRUE, status = 206L, challenged = FALSE, blocked = FALSE,
       type = "application/zip", size = 10, headers = list())
challenged <- function(url, clearance = NULL)
  list(reachable = TRUE, status = 403L, challenged = TRUE, blocked = FALSE,
       type = "text/html", size = NA_real_, headers = list())
blocked <- function(url, clearance = NULL)
  list(reachable = TRUE, status = 403L, challenged = FALSE, blocked = TRUE,
       type = "text/html", size = NA_real_, headers = list())
# Challenged for a plain client, served to one carrying a clearance.
challenged_plain <- function(url, clearance = NULL)
  if (is.null(clearance)) challenged(url) else unchallenged(url)

local_source <- function(env = parent.frame()) {
  src <- withr::local_tempfile(lines = "payload", .local_envir = env)
  paste0("file://", normalizePath(src))
}

# A browser that is there and passes at once.
local_passing_browser <- function(chrome = fake_chrome(), env = parent.frame()) {
  local_mocked_bindings(
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) chrome,
    sc_wait_pass = function(session, url, timeout) a_clearance(url),
    .env = env)
  chrome
}

test_that("curl downloads a file, and fails cleanly", {
  dest <- withr::local_tempfile()
  expect_identical(sc_curl_download(local_source(), dest, quiet = TRUE), dest)
  expect_identical(readLines(dest), "payload")

  dest2 <- withr::local_tempfile()
  expect_error(sc_curl_download("file:///no/such/file.zip", dest2, quiet = TRUE),
               class = "safeconduct_download_error")
  expect_false(file.exists(dest2))
})

test_that("an unchallenged URL is fetched without a browser", {
  local_mocked_bindings(sc_probe = unchallenged,
                        sc_open_browser = function(...) stop("no browser wanted"))
  dest <- withr::local_tempfile()
  expect_identical(fetch(local_source(), dest, quiet = TRUE), dest)
  expect_identical(readLines(dest), "payload")
})

test_that("without a browser, a challenged URL is a classed error", {
  reset_cache()
  withr::local_options(safeconduct.browser = FALSE)
  local_mocked_bindings(sc_probe = challenged)
  err <- expect_error(fetch("https://example.org/x.zip", withr::local_tempfile(),
                            quiet = TRUE),
                      class = "safeconduct_unavailable")
  expect_s3_class(err, "safeconduct_error")
  expect_match(conditionMessage(err), "safeconduct.browser")
})

# Pin how the browser is run, for tests whose subject is not that.
local_headed <- function(headed, env = parent.frame()) {
  local_mocked_bindings(sc_headed_mode = function(headed = "auto") {
    if (isTRUE(headed)) "headed" else if (isFALSE(headed)) "headless" else mode
  }, .env = env)
  mode <- if (isTRUE(headed)) "headed" else "headless"
  invisible(mode)
}

test_that("a clearance that carries over is used by curl and kept", {
  reset_cache()
  local_headed(TRUE)
  chrome <- local_passing_browser()
  local_mocked_bindings(
    sc_probe = challenged_plain,
    sc_browser_download = function(...) stop("should not download in browser"))
  dest <- withr::local_tempfile()
  downloaded <- NULL
  local_mocked_bindings(sc_curl_download = function(url, destfile, quiet, clearance = NULL) {
    downloaded <<- list(url = url, clearance = clearance)
    writeLines("x", destfile)
    invisible(destfile)
  })
  msgs <- capture_messages(fetch("https://example.org/x.zip", dest))
  expect_match(paste(msgs, collapse = ""), "browser check")
  expect_match(paste(msgs, collapse = ""), "Passed; downloading")
  expect_s3_class(downloaded$clearance, "safeconduct_clearance")
  expect_true(chrome$is_closed())
  expect_s3_class(sc_clearance_cache[["example.org"]], "safeconduct_clearance")

  # The next file from the host reuses the clearance without a browser.
  local_mocked_bindings(sc_launch_chrome = function(headed) stop("no second window"))
  fetch("https://example.org/y.zip", dest, quiet = TRUE)
  expect_identical(downloaded$url, "https://example.org/y.zip")

  # A lapsed clearance is replaced.
  reopened <- FALSE
  local_mocked_bindings(
    sc_probe = challenged,
    sc_launch_chrome = function(headed) { reopened <<- TRUE; fake_chrome() },
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      writeLines("x", destfile); invisible(destfile)
    })
  fetch("https://example.org/z.zip", dest, quiet = TRUE)
  expect_true(reopened)
  expect_null(sc_clearance_cache[["example.org"]])
})

test_that("when the clearance does not carry over, the browser downloads", {
  reset_cache()
  local_headed(TRUE)
  chrome <- local_passing_browser()
  got <- NULL
  local_mocked_bindings(
    sc_probe = challenged,
    sc_curl_download = function(...) stop("curl should not be used"),
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      got <<- url; writeLines("x", destfile); invisible(destfile)
    })
  dest <- withr::local_tempfile()
  msgs <- capture_messages(fetch("https://example.org/x.zip", dest))
  expect_match(paste(msgs, collapse = ""), "under escort")
  expect_match(paste(msgs, collapse = ""), "window, which stays open")
  expect_identical(got, "https://example.org/x.zip")
  expect_true(chrome$is_closed())
  expect_null(sc_clearance_cache[["example.org"]])
})

test_that("a blocked URL is downloaded in the browser", {
  reset_cache()
  local_headed(FALSE)
  chrome <- local_passing_browser(fake_chrome(headed = FALSE))
  got <- NULL
  local_mocked_bindings(
    sc_probe = blocked,
    sc_curl_download = function(...) stop("curl should not be used"),
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      got <<- url; writeLines("x", destfile); invisible(destfile)
    })
  dest <- withr::local_tempfile()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest)), collapse = "")
  expect_match(msgs, "turns plain requests away")
  expect_match(msgs, "headless")
  expect_match(msgs, "downloading under escort, in the browser\\.")
  expect_identical(got, "https://example.org/x.zip")
  expect_true(chrome$is_closed())
})

test_that("a check that is not passed is a classed error, and the window closes", {
  reset_cache()
  local_headed(TRUE)
  chrome <- fake_chrome()
  local_mocked_bindings(
    sc_probe = challenged,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) chrome,
    sc_wait_pass = function(session, url, timeout)
      stop(sc_error("safeconduct_not_passed", "not passed", reason = "timeout")))
  expect_error(fetch("https://example.org/x.zip", withr::local_tempfile(), quiet = TRUE),
               "not passed", class = "safeconduct_not_passed")
  expect_true(chrome$is_closed())
})

test_that("by default a headless run that does not get through is retried in a window", {
  reset_cache()
  launched <- logical()
  chromes <- list()
  local_mocked_bindings(
    sc_display_available = function() TRUE,
    sc_probe = challenged,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) {
      launched <<- c(launched, headed)
      ch <- fake_chrome(headed = headed)
      chromes[[length(chromes) + 1L]] <<- ch
      ch
    },
    sc_wait_pass = function(session, url, timeout) {
      if (!session$headed)
        stop(sc_error("safeconduct_not_passed", "blocked", reason = "blocked"))
      a_clearance(url)
    },
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      writeLines("x", destfile); invisible(destfile)
    })
  dest <- withr::local_tempfile()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest)), collapse = "")
  expect_identical(launched, c(FALSE, TRUE))
  expect_match(msgs, "Trying headless Chrome first")
  expect_match(msgs, "did not get through; opening a window")
  expect_true(chromes[[1]]$is_closed())
  expect_true(chromes[[2]]$is_closed())

  # Headless by choice is not retried.
  launched <- logical()
  expect_error(fetch("https://example.org/x.zip", dest, quiet = TRUE, headed = FALSE),
               class = "safeconduct_not_passed")
  expect_identical(launched, FALSE)
})

test_that("by default a check at the file's URL that headless Chrome does not pass is retried in a window", {
  reset_cache()
  reset_hints()
  launched <- logical()
  chromes <- list()
  downloads <- list()
  local_mocked_bindings(
    sc_display_available = function() TRUE,
    sc_probe = challenged,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) {
      launched <<- c(launched, headed)
      ch <- fake_chrome(headed = headed)
      chromes[[length(chromes) + 1L]] <<- ch
      ch
    },
    sc_wait_pass = function(session, url, timeout) a_clearance(url),
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      downloads[[length(downloads) + 1L]] <<- list(headed = headed, ...)
      if (!headed) stop(sc_error("safeconduct_not_passed", "still checking",
                                 reason = "timeout"))
      writeLines("x", destfile); invisible(destfile)
    })
  dest <- withr::local_tempfile()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest)), collapse = "")
  expect_identical(launched, c(FALSE, TRUE))
  expect_true(downloads[[1]]$fallback)
  expect_false(isTRUE(downloads[[2]]$fallback))
  expect_match(msgs, "did not get through the check at the file's URL; opening a window")
  expect_true(chromes[[1]]$is_closed())
  expect_true(chromes[[2]]$is_closed())
  expect_identical(readLines(dest), "x")

  # Headless by choice is told the download fails, and not retried.
  launched <- logical(); downloads <- list()
  expect_error(fetch("https://example.org/x.zip", dest, quiet = TRUE, headed = FALSE),
               class = "safeconduct_not_passed")
  expect_identical(launched, FALSE)
  expect_false(downloads[[1]]$fallback)
})

test_that("a Chrome that will not start is reported as unavailable", {
  reset_cache()
  local_mocked_bindings(
    sc_probe = challenged,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) stop("no DevTools"))
  expect_error(fetch("https://example.org/x.zip", withr::local_tempfile(), quiet = TRUE),
               "no DevTools", class = "safeconduct_unavailable")
})

test_that("clearance() caches per host and refreshes on request", {
  reset_cache()
  opened <- 0L
  local_mocked_bindings(
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) { opened <<- opened + 1L; fake_chrome() },
    sc_wait_pass = function(session, url, timeout) a_clearance(url))
  cl <- clearance("https://example.org/", quiet = TRUE)
  expect_s3_class(cl, "safeconduct_clearance")
  expect_identical(clearance("https://example.org/some/page", quiet = TRUE), cl)
  expect_identical(opened, 1L)
  clearance("https://example.org/", refresh = TRUE, quiet = TRUE)
  expect_identical(opened, 2L)
  reset_cache()
})

test_that("download_in_browser() goes straight to the browser", {
  chrome <- local_passing_browser()
  got <- NULL
  local_mocked_bindings(
    sc_probe = function(...) stop("no probe wanted"),
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      got <<- url; invisible(destfile)
    })
  download_in_browser("https://example.org/x.zip", withr::local_tempfile(), quiet = TRUE)
  expect_identical(got, "https://example.org/x.zip")
  expect_true(chrome$is_closed())
})

test_that("read_page() reads with curl where it can", {
  local_mocked_bindings(sc_probe = unchallenged,
                        sc_open_browser = function(...) stop("no browser wanted"))
  r <- read_page(local_source())
  expect_identical(r$status_code, 0L)
  expect_identical(rawToChar(r$content), "payload\n")
  expect_error(read_page("file:///no/such/file.json"),
               class = "safeconduct_download_error")
})

test_that("read_page() reads in the browser where it must", {
  reset_cache()
  local_headed(TRUE)
  chrome <- local_passing_browser(fake_chrome(fake_session(read = read_result())))
  local_mocked_bindings(sc_probe = blocked)
  r <- read_page("https://example.org/feed.json", quiet = TRUE)
  expect_identical(r$status_code, 200L)
  expect_identical(rawToChar(r$content), '{"a":1}')
  expect_true(chrome$is_closed())

  # With a clearance curl can use, curl reads and the clearance is kept.
  reset_cache()
  chrome <- local_passing_browser()
  local_mocked_bindings(
    sc_probe = challenged_plain,
    sc_curl_fetch = function(url, clearance = NULL) list(url = url, clearance = clearance))
  r <- read_page("https://example.org/feed.json", quiet = TRUE)
  expect_s3_class(r$clearance, "safeconduct_clearance")
  expect_s3_class(sc_clearance_cache[["example.org"]], "safeconduct_clearance")
  r <- read_page("https://example.org/other.json", quiet = TRUE)
  expect_identical(r$url, "https://example.org/other.json")
  reset_cache()
})

# What a read in the browser gets when the host answers the page's request
# with the check again (www12.statcan.gc.ca, issue #6), or with a block page.
check_read <- function(expr) read_result(403, "<title>Just a moment...</title>",
                                         headers = challenge_headers)
block_read <- function(expr) read_result(403, block_page, headers = cf_headers)

# What opening the page meets: the check, then the page once it is passed.
check_then_page <- function(type = "text/html; charset=ISO-8859-1") list(
  doc_event(403, challenge_headers, requestId = "c1",
            url = "https://example.org/page.cfm?__cf_chl_rt_tk=x"),
  doc_event(200, list(`content-type` = type), requestId = "p1",
            url = "https://example.org/page.cfm"))

test_that("read_page() opens the page when the browser's read is answered with the check", {
  # www12 answered the page's fetch() with the check and served the same
  # URL opened in the tab once the check had run there (#6).
  reset_cache()
  local_headed(FALSE)
  launched <- logical()
  ses <- NULL
  local_mocked_bindings(
    sc_probe = challenged,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) {
      launched <<- c(launched, headed)
      ses <<- fake_session(read = check_read, events = check_then_page(),
                           bodies = list(p1 = "<html>caf\u00e9</html>"))
      fake_chrome(ses, headed = headed)
    },
    sc_wait_pass = function(session, url, timeout) a_clearance(url))
  msgs <- capture_messages(r <- read_page("https://example.org/page.cfm"))
  expect_match(paste(msgs, collapse = ""),
               "page's own request with the browser check; opening the page")
  expect_match(paste(msgs, collapse = ""), "browser check at the page's URL first")
  expect_identical(r$status_code, 200L)
  # Cloudflare's own parameters are not the page's address.
  expect_identical(r$url, "https://example.org/page.cfm")
  # Chrome hands the text over decoded; it is kept as UTF-8 and says so.
  expect_identical(r$type, "text/html; charset=utf-8")
  expect_identical(r$headers[["content-type"]], "text/html; charset=utf-8")
  expect_identical(page_text(r), "<html>caf\u00e9</html>")
  expect_true("navigate:https://example.org/page.cfm" %in% ses$calls)
  expect_true("deny" %in% ses$calls)
  # Headless by choice: no window, and the headless browser is not raised.
  expect_identical(launched, FALSE)
  expect_false("front" %in% ses$calls)
  reset_cache()
})

test_that("a page opened in the browser keeps a binary body's bytes", {
  doc <- list(requestId = "p1", status = 200, url = "https://example.org/a.pdf",
              headers = list(`content-type` = "application/pdf"),
              type = "application/pdf")
  bytes <- as.raw(c(0x25, 0x50, 0x44, 0x46, 0x00, 0xff))
  r <- sc_document_response(doc, list(body = jsonlite::base64_enc(bytes),
                                      base64Encoded = TRUE), doc$url)
  expect_identical(r$content, bytes)
  expect_identical(r$type, "application/pdf")
  expect_identical(r$headers[["content-type"]], "application/pdf")
})

test_that("read_page() raises a refusal that opening the page does not get past", {
  reset_cache()
  local_headed(FALSE)
  ses <- NULL
  session <- function(...) local_mocked_bindings(
    sc_probe = challenged,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) {
      ses <<- fake_session(...)
      fake_chrome(ses, headed = headed)
    },
    sc_wait_pass = function(session, url, timeout) a_clearance(url),
    .env = parent.frame())

  # A URL Chrome would download cannot be opened as a page.
  session(read = check_read, downloads = "page\\.cfm")
  err <- expect_error(read_page("https://example.org/page.cfm", quiet = TRUE),
                      "check again \\(status 403\\)", class = "safeconduct_not_passed")
  expect_identical(err$reason, "challenged")
  expect_identical(err$status, 403L)

  # Opening the page is met with the block page.
  session(read = check_read, events = list(doc_event(403, cf_headers, requestId = "b1")),
          bodies = list(b1 = block_page))
  err <- expect_error(read_page("https://example.org/page.cfm", quiet = TRUE),
                      "block page", class = "safeconduct_not_passed")
  expect_identical(err$reason, "blocked")

  # A block on the page's own request is not tried again by opening the page:
  # it is a rule about the client.
  session(read = block_read)
  err <- expect_error(read_page("https://example.org/page.cfm", quiet = TRUE),
                      "block page", class = "safeconduct_not_passed")
  expect_identical(err$reason, "blocked")
  expect_false(any(grepl("^navigate:.*page\\.cfm", ses$calls)))

  # The page opened, but no answer came in time.
  session(read = check_read)
  err <- expect_error(read_page("https://example.org/page.cfm", quiet = TRUE, timeout = 0),
                      "no answer within 0 seconds", class = "safeconduct_download_error")
  reset_cache()
})

test_that("a refused read opens no window unless opening the page needs one", {
  # The refusal of the page's own request is not about headless Chrome
  # (www12, #6): a window would only cost the person a wait, once per try
  # for a caller that retries.
  reset_cache()
  launched <- logical()
  local_mocked_bindings(
    sc_display_available = function() TRUE,
    sc_probe = challenged,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) {
      launched <<- c(launched, headed)
      fake_chrome(fake_session(read = check_read, downloads = "page\\.cfm"),
                  headed = headed)
    },
    sc_wait_pass = function(session, url, timeout) a_clearance(url))
  err <- expect_error(read_page("https://example.org/page.cfm", quiet = TRUE),
                      class = "safeconduct_not_passed")
  expect_identical(err$reason, "challenged")
  expect_identical(launched, FALSE)

  # Headless Chrome held at the check opening the page runs: a window is
  # opened for it, by default, and the page read there.
  launched <- logical()
  sessions <- list()
  local_mocked_bindings(
    sc_check_wait = function(headed) if (headed) 120 else 0,
    sc_launch_chrome = function(headed) {
      launched <<- c(launched, headed)
      events <- if (headed) check_then_page("text/html")
                else rep(list(doc_event(403, challenge_headers, requestId = "c1")), 5)
      ses <- fake_session(read = check_read, events = events,
                          bodies = list(p1 = "<html></html>"))
      sessions[[length(sessions) + 1L]] <<- ses
      fake_chrome(ses, headed = headed)
    })
  msgs <- capture_messages(r <- read_page("https://example.org/page.cfm"))
  expect_match(paste(msgs, collapse = ""),
               "did not get through the check at the page's URL; opening a window")
  expect_identical(launched, c(FALSE, TRUE))
  expect_identical(r$status_code, 200L)
  expect_identical(rawToChar(r$content), "<html></html>")
  # The window is raised for its check.
  expect_true("front" %in% sessions[[2]]$calls)
  reset_cache()
})

test_that("read_page() brings the browser onto the URL's origin when the root sends it elsewhere", {
  # The host's root redirects to another host (www150.statcan.gc.ca ->
  # www.statcan.gc.ca, issue #1); a read made from there is cross-origin.
  reset_cache()
  local_headed(TRUE)
  ck <- list(list(name = "__cf_bm", value = "host"))
  ses <- fake_session(read = read_result(), origin = "https://www.example.org",
                      cookies = ck)
  chrome <- local_passing_browser(fake_chrome(ses))
  local_mocked_bindings(sc_probe = blocked)
  r <- read_page("https://example.org/feed.json", quiet = TRUE)
  expect_true(all(c("deny", "navigate:https://example.org/feed.json") %in% ses$calls))
  expect_identical(ses$origin, "https://example.org")
  expect_identical(r$status_code, 200L)

  # The clearance is the one taken on the host, not on the other host.
  reset_cache()
  ses <- fake_session(origin = "https://www.example.org", cookies = ck)
  local_passing_browser(fake_chrome(ses))
  probed <- NULL
  local_mocked_bindings(
    sc_probe = function(url, clearance = NULL) {
      if (!is.null(clearance)) probed <<- clearance
      if (is.null(clearance)) blocked(url) else unchallenged(url)
    },
    sc_curl_fetch = function(url, clearance = NULL) list(url = url))
  read_page("https://example.org/feed.json", quiet = TRUE)
  expect_identical(probed$cookie, "__cf_bm=host")
  reset_cache()

  # A URL that does not open as a page leaves the tab on the other host, and
  # the read says so instead of passing on "Failed to fetch".
  ses <- fake_session(read = read_result(), origin = "https://www.example.org",
                      follow = FALSE)
  local_passing_browser(fake_chrome(ses))
  local_mocked_bindings(sc_probe = blocked, sc_page_grace = function() 0.3)
  expect_error(read_page("https://example.org/feed.json", quiet = TRUE),
               "on 'https://www.example.org', not 'https://example.org'",
               class = "safeconduct_download_error")
  expect_false("evaluate" %in% ses$calls)

  # A block page on the host is a block: headless gives way to a window.
  reset_cache()
  local_mocked_bindings(sc_headed_mode = function(headed = "auto") "auto")
  blk <- list(doc_event(403, cf_headers, requestId = "b1",
                        url = "https://example.org/feed.json"))
  first <- fake_session(origin = "https://www.example.org", events = blk,
                        bodies = list(b1 = block_page))
  second <- fake_session(read = read_result(), origin = "https://example.org")
  opened <- list()
  local_mocked_bindings(
    sc_probe = blocked,
    sc_launch_chrome = function(headed) {
      opened <<- c(opened, headed)
      fake_chrome(if (headed) second else first, headed = headed)
    })
  r <- read_page("https://example.org/feed.json", quiet = TRUE)
  expect_identical(opened, list(FALSE, TRUE))
  expect_identical(r$status_code, 200L)

  # A tab already on the origin is left alone.
  reset_cache()
  local_headed(TRUE)
  ses <- fake_session(read = read_result(), origin = "https://example.org")
  local_passing_browser(fake_chrome(ses))
  local_mocked_bindings(sc_probe = blocked)
  read_page("https://example.org/feed.json", quiet = TRUE)
  expect_false(any(grepl("^navigate|^deny", ses$calls)))
  reset_cache()
})


test_that("read_page() reads a file URL from the host's robots.txt when the root sends it elsewhere", {
  # A CSV opens as a download, not a page, so navigating to it leaves the
  # tab on the other host; the host's robots.txt is a page on its origin.
  reset_cache()
  local_headed(TRUE)
  ses <- fake_session(read = read_result(), origin = "https://www.example.org",
                      downloads = "[.]csv$")
  local_passing_browser(fake_chrome(ses))
  local_mocked_bindings(sc_probe = blocked)
  r <- read_page("https://example.org/data.csv", quiet = TRUE)
  expect_identical(grep("^navigate:", ses$calls, value = TRUE),
                   c("navigate:https://example.org/data.csv",
                     "navigate:https://example.org/robots.txt"))
  expect_identical(ses$origin, "https://example.org")
  expect_identical(r$status_code, 200L)
  reset_cache()
})

test_that("read_page() reads an http URL over https when the host moves the browser there", {
  # A page served over https cannot fetch plain http, and its origin never
  # matches the http URL's, so the read is made from the https URL.
  reset_cache()
  local_headed(TRUE)
  read <- NULL
  ses <- fake_session(origin = "https://example.org",
                      read = function(expr) { read <<- expr; read_result() })
  local_passing_browser(fake_chrome(ses))
  local_mocked_bindings(sc_probe = blocked)
  r <- read_page("http://example.org/feed.json", quiet = TRUE)
  expect_false(any(grepl("^navigate", ses$calls)))
  expect_match(read, "\"https://example.org/feed.json\"", fixed = TRUE)
  expect_identical(r$status_code, 200L)

  # From another host: the http URL is loaded, the host upgrades it, and
  # the tab counts as being on the URL's origin.
  reset_cache()
  ses <- fake_session(origin = "https://www.example.org", upgrade = TRUE,
                      read = function(expr) { read <<- expr; read_result() })
  local_passing_browser(fake_chrome(ses))
  r <- read_page("http://example.org/feed.json", quiet = TRUE)
  expect_identical(grep("^navigate:", ses$calls, value = TRUE),
                   "navigate:http://example.org/feed.json")
  expect_match(read, "\"https://example.org/feed.json\"", fixed = TRUE)
  expect_identical(r$status_code, 200L)
  reset_cache()

  # A host that serves plain http is read over plain http.
  expect_identical(sc_read_url("http://example.org", "http://example.org/a"),
                   "http://example.org/a")
  expect_false(sc_on_origin("http://example.org", "https://example.org/a"))
})

test_that("a browser is closed when opening it fails or is interrupted", {
  # Anything but a check that was not passed escapes before the caller's
  # on.exit() is set, so the attempt closes the browser itself.
  chrome <- fake_chrome(fake_session())
  local_mocked_bindings(
    sc_launch_chrome = function(headed) chrome,
    sc_wait_pass = function(session, url, timeout) stop("protocol trouble"))
  expect_error(sc_open_attempt("https://example.org/x", headed = TRUE),
               "protocol trouble")
  expect_true(chrome$is_closed())

  chrome <- fake_chrome(fake_session())
  local_mocked_bindings(
    sc_wait_pass = function(session, url, timeout)
      signalCondition(structure(class = c("interrupt", "condition"), list())))
  # The interrupt is passed on to whoever is listening, after the close.
  got <- tryCatch(sc_open_attempt("https://example.org/x", headed = TRUE),
                  interrupt = function(e) chrome$is_closed())
  expect_true(got)
})

test_that("a call counts as the console unless a package other than this one is on the stack", {
  ours <- topenv(environment(fetch))
  expect_true(sc_user_call(list(globalenv())))
  expect_true(sc_user_call(list(globalenv(), .BaseNamespaceEnv, ours, NULL)))
  f <- function() NULL
  environment(f) <- new.env(parent = globalenv())
  expect_true(sc_user_call(list(environment(f))))
  expect_false(sc_user_call(list(globalenv(), asNamespace("stats"), ours)))
  expect_false(sc_user_call(list(asNamespace("testthat"))))
  # Called from within testthat, the real stack has testthat on it.
  expect_false(sc_user_call())
})

test_that("tips are shown once per host, at the console, interactively, unless quiet", {
  reset_hints()
  local_mocked_bindings(sc_interactive = function() TRUE,
                        sc_stack_envs = function() list(globalenv()))
  expect_true(sc_hints_on(FALSE))
  expect_false(sc_hints_on(TRUE))
  msgs <- capture_messages(sc_hint(TRUE, "k:a", "do this for 'a'"))
  expect_match(msgs, "Tip: do this for 'a'")
  expect_identical(capture_messages(sc_hint(TRUE, "k:a", "do this for 'a'")), character())
  msgs <- capture_messages(sc_hint(TRUE, "k:b", "do this for 'b'"))
  expect_match(msgs, "Tip: do this for 'b'")
  expect_identical(capture_messages(sc_hint(FALSE, "k:c", "x")), character())

  local_mocked_bindings(sc_interactive = function() FALSE)
  expect_false(sc_hints_on(FALSE))
  local_mocked_bindings(sc_interactive = function() TRUE,
                        sc_stack_envs = function() list(asNamespace("stats")))
  expect_false(sc_hints_on(FALSE))

  # The tip is a classed message a caller can muffle on its own.
  reset_hints()
  seen <- NULL
  msgs <- capture_messages(withCallingHandlers(
    sc_hint(TRUE, "k:a", "x"),
    safeconduct_hint = function(c) { seen <<- c; invokeRestart("muffleMessage") }))
  expect_identical(msgs, character())
  expect_s3_class(seen, "safeconduct_hint")
  reset_hints()
})

test_that("a browser download and an auto fallback each leave a tip", {
  reset_cache(); reset_hints()
  local_mocked_bindings(
    sc_interactive = function() TRUE,
    sc_stack_envs = function() list(globalenv()),
    sc_display_available = function() TRUE,
    sc_probe = blocked,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) fake_chrome(headed = headed),
    sc_wait_pass = function(session, url, timeout) {
      if (!session$headed) stop(sc_error("safeconduct_not_passed", "blocked", reason = "blocked"))
      a_clearance(url)
    },
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      writeLines("x", destfile); invisible(destfile)
    })
  dest <- withr::local_tempfile()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest, headed = "auto")),
                collapse = "")
  expect_match(msgs, "headed = TRUE goes straight to one next time")
  expect_no_match(msgs, "useragent")
  expect_match(msgs, 'browser_session\\("https://example.org/", headed = TRUE\\)')
  expect_match(msgs, "fetch\\(url, destfile, session = s\\)")
  # Headless under its own name and blocked: the tips name useragent.
  reset_hints()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest, useragent = NULL)),
                collapse = "")
  expect_match(msgs, "useragent = TRUE drops the word")
  expect_match(msgs, 'browser_session\\("https://example.org/", headed = TRUE, useragent = NULL\\)')
  reset_hints()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest, headed = "auto")),
                collapse = "")
  # Second file from the host: no tips again, and none at all when quiet.
  msgs <- paste(capture_messages(fetch("https://example.org/y.zip", dest, headed = "auto")),
                collapse = "")
  expect_no_match(msgs, "Tip")
  reset_hints()
  expect_identical(capture_messages(fetch("https://example.org/y.zip", dest, quiet = TRUE,
                                          headed = "auto")), character())
  # Nor from inside another package.
  reset_hints()
  local_mocked_bindings(sc_stack_envs = function() list(asNamespace("stats")))
  msgs <- paste(capture_messages(fetch("https://example.org/y.zip", dest, headed = "auto")),
                collapse = "")
  expect_match(msgs, "opening a window")
  expect_no_match(msgs, "Tip")

  reset_hints()
  local_mocked_bindings(sc_stack_envs = function() list(globalenv()),
                        sc_browser_download = function(...) stop("no download"))
  chrome <- fake_chrome(fake_session(read = read_result()))
  local_mocked_bindings(sc_launch_chrome = function(headed) chrome,
                        sc_wait_pass = function(session, url, timeout) a_clearance(url))
  msgs <- paste(capture_messages(read_page("https://example.org/feed.json", headed = TRUE)),
                collapse = "")
  expect_match(msgs, 'browser_session\\("https://example.org/"\\)')
  expect_match(msgs, "read_page\\(url, session = s\\)")
  expect_no_match(msgs, "headed = TRUE goes")
  reset_hints(); reset_cache()
})

test_that("a bad headed argument is refused before a browser is launched", {
  local_mocked_bindings(sc_browser_unavailable_reason = function() NULL,
                        sc_probe = blocked,
                        sc_launch_chrome = function(headed) stop("should not launch"))
  expect_error(fetch("https://example.org/x.zip", withr::local_tempfile(), headed = "yes"),
               "auto")
})

test_that("useragent reaches the browser before the check and the session tip", {
  reset_cache(); reset_hints()
  chrome <- fake_chrome(fake_session(ua = "Mozilla/5.0 (fake) HeadlessChrome/1"), headed = FALSE)
  local_mocked_bindings(
    sc_interactive = function() TRUE,
    sc_stack_envs = function() list(globalenv()),
    sc_probe = blocked,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) chrome,
    sc_wait_pass = function(session, url, timeout) {
      expect_identical(session$ua, "Mozilla/5.0 (fake) Chrome/1")
      sc_clearance(url, session$ua, "")
    },
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      writeLines("x", destfile); invisible(destfile)
    })
  dest <- withr::local_tempfile()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest, headed = FALSE)),
                collapse = "")
  expect_match(msgs, 'browser_session\\("https://example.org/"\\)')
  expect_identical(chrome$session$calls[[1]], "ua:Mozilla/5.0 (fake) Chrome/1")
  # The clearance reports the string the browser announced.
  reset_cache()
  cl <- clearance("https://example.org/", quiet = TRUE, headed = FALSE, useragent = TRUE)
  expect_identical(cl$useragent, "Mozilla/5.0 (fake) Chrome/1")
  expect_error(read_page("https://example.org/x.json", useragent = NA), "one string")
  reset_cache(); reset_hints()
})
