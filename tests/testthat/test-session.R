local_session <- function(session = fake_session(read = read_result()),
                          headed = TRUE, env = parent.frame(), ...) {
  chrome <- fake_chrome(session, headed = headed)
  local_mocked_bindings(
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) chrome,
    sc_wait_pass = function(session, url, timeout) a_clearance(url),
    .env = env)
  list(chrome = chrome,
       s = browser_session("https://example.org/", quiet = TRUE, headed = headed, ...))
}

test_that("a session is a browser kept open on a host, until closed", {
  x <- local_session()
  s <- x$s
  expect_s3_class(s, "safeconduct_session")
  expect_identical(s$host, "example.org")
  expect_s3_class(s$clearance, "safeconduct_clearance")
  expect_output(print(s), "example.org': a Chrome window escorting")
  expect_false(x$chrome$is_closed())
  close(s)
  expect_true(x$chrome$is_closed())
  expect_output(print(s), "closed")
  close(s)
  expect_error(fetch("https://example.org/x.zip", withr::local_tempfile(), session = s),
               "has been closed", class = "safeconduct_unavailable")
  expect_error(read_page("https://example.org/x.json", session = s),
               class = "safeconduct_unavailable")
  expect_error(read_page("https://example.org/x.json", session = "nope"),
               "browser_session")
})

test_that("a session downloads and reads in its browser without probing", {
  x <- local_session(headed = FALSE)
  local_mocked_bindings(sc_probe = function(...) stop("no probe wanted"))
  got <- NULL
  local_mocked_bindings(sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
    got <<- list(session = session, url = url); invisible(destfile)
  })
  fetch("https://example.org/x.zip", withr::local_tempfile(), session = x$s, quiet = TRUE)
  expect_identical(got$session, x$chrome$session)
  expect_identical(got$url, "https://example.org/x.zip")

  r <- read_page("https://example.org/feed.json", session = x$s)
  expect_identical(rawToChar(r$content), '{"a":1}')
  expect_output(print(x$s), "headless")
  expect_false(x$chrome$is_closed())

  expect_error(read_page("https://other.example/feed.json", session = x$s),
               "own host")
  close(x$s)
})

test_that("a session whose host refused a read opens its later pages straight away", {
  # At www12 every fetch() after a browser's first was refused, and each
  # refused read sent the next page opened through the check again (#6).
  check <- function(expr) read_result(403, "<title>Just a moment...</title>",
                                      headers = challenge_headers)
  page <- function(id) doc_event(200, list(`content-type` = "text/html"), requestId = id,
                                 url = "https://example.org/page.cfm")
  # Each read's first protocol call is the session's check that its browser
  # is still there, which takes an event before anything listens for one.
  ses <- fake_session(read = check, cookies = list(list(name = "cf_clearance", value = "new")),
                      bodies = list(p1 = "<html>1</html>", p2 = "<html>2</html>"),
                      events = list(list(), doc_event(403, challenge_headers, requestId = "c1"),
                                    page("p1"), list(), page("p2")))
  x <- local_session(ses)
  r <- read_page("https://example.org/page.cfm", session = x$s, quiet = TRUE)
  expect_identical(rawToChar(r$content), "<html>1</html>")
  expect_identical(names(attributes(r)), "names")
  expect_identical(sum(ses$calls == "evaluate"), 1L)
  expect_true(isTRUE(x$s$open_pages))
  # The clearance is taken again after the check passed where the page opened.
  expect_identical(x$s$clearance$cookie, "cf_clearance=new")

  r <- read_page("https://example.org/page.cfm?x=2", session = x$s, quiet = TRUE)
  expect_identical(rawToChar(r$content), "<html>2</html>")
  # No request was tried first this time.
  expect_identical(sum(ses$calls == "evaluate"), 1L)
  expect_identical(sum(grepl("^navigate:", ses$calls)), 2L)
  close(x$s)
})

test_that("a session that opens pages still reads a URL Chrome would download", {
  ses <- fake_session(read = read_result(), downloads = "feed\\.json")
  x <- local_session(ses)
  x$s$open_pages <- TRUE
  r <- read_page("https://example.org/feed.json", session = x$s, quiet = TRUE)
  expect_identical(r$status_code, 200L)
  expect_identical(sum(ses$calls == "evaluate"), 1L)
  close(x$s)
})

test_that("a session read answered with the check opens the page instead", {
  # The window went through the check for every read, and each read came
  # back as a 403 the caller retried, for ever (www12.statcan.gc.ca, #6);
  # the same URL opened in the tab was served.
  check <- function(expr) read_result(403, "<title>Just a moment...</title>",
                                      headers = challenge_headers)
  # The first event goes to the session's check that its browser is there.
  ses <- fake_session(read = check, bodies = list(p1 = "<html></html>"), events = list(
    list(), doc_event(403, challenge_headers, requestId = "c1"),
    doc_event(200, list(`content-type` = "text/html"), requestId = "p1",
              url = "https://example.org/page.cfm")))
  x <- local_session(ses)
  passed <- 0L
  local_mocked_bindings(sc_wait_pass = function(session, url, timeout) {
    passed <<- passed + 1L
    a_clearance(url)
  })
  r <- read_page("https://example.org/page.cfm", session = x$s, quiet = TRUE)
  expect_identical(r$status_code, 200L)
  expect_identical(rawToChar(r$content), "<html></html>")
  # The check runs where the page is opened, not again at the root.
  expect_identical(passed, 0L)
  # The window is raised for its check.
  expect_true("front" %in% ses$calls)
  close(x$s)
})

test_that("a session says whether its host asked for a check at the root", {
  # A session open in three seconds on www12.statcan.gc.ca, whose root asks
  # for no check, looked as if it had passed one (#6).
  for (checked in c(FALSE, TRUE)) {
    chrome <- fake_chrome(fake_session(read = read_result()))
    local_mocked_bindings(
      sc_browser_unavailable_reason = function() NULL,
      sc_launch_chrome = function(headed) chrome,
      sc_wait_pass = function(session, url, timeout)
        structure(a_clearance(url), checked = checked))
    msgs <- capture_messages(s <- browser_session("https://example.org/", headed = TRUE))
    expect_match(paste(msgs, collapse = ""),
                 if (checked) "Passed; the session is open"
                 else "asked for no browser check at its root")
    expect_identical(capture_messages(close(s)), character())
  }
})

test_that("a session read behind a check says the host checks every page", {
  reset_hints()
  local_mocked_bindings(sc_interactive = function() TRUE,
                        sc_stack_envs = function() list(globalenv()))
  check <- function(expr) read_result(403, "<title>Just a moment...</title>",
                                      headers = challenge_headers)
  page <- function(id) doc_event(200, list(`content-type` = "text/html"),
                                 requestId = id, url = "https://example.org/page.cfm")
  ses <- fake_session(read = check, bodies = list(p1 = "<html></html>", p2 = "<html></html>"),
    events = list(list(), doc_event(403, challenge_headers, requestId = "c1"), page("p1"),
                  list(), doc_event(403, challenge_headers, requestId = "c2"), page("p2")))
  x <- local_session(ses)
  msgs <- paste(capture_messages(
    read_page("https://example.org/page.cfm", session = x$s)), collapse = "")
  expect_match(msgs, "Tip: 'example.org' checks every page the browser opens")
  # Once per host.
  msgs <- paste(capture_messages(
    read_page("https://example.org/page.cfm", session = x$s)), collapse = "")
  expect_no_match(msgs, "checks every page")
  close(x$s)
  reset_hints()
})

test_that("a session read refused after opening the page too is an error", {
  answer <- read_result(403, "<title>Just a moment...</title>",
                        headers = challenge_headers)
  x <- local_session(fake_session(read = function(expr) answer,
                                  downloads = "page\\.cfm"))
  err <- expect_error(read_page("https://example.org/page.cfm", session = x$s, quiet = TRUE),
                      "check again", class = "safeconduct_not_passed")
  expect_identical(err$reason, "challenged")
  # The session stays open for the next read.
  expect_true(isTRUE(x$s$open))
  expect_false(x$chrome$is_closed())

  answer <- read_result(403, block_page, headers = cf_headers)
  err <- expect_error(read_page("https://example.org/page.cfm", session = x$s, quiet = TRUE),
                      class = "safeconduct_not_passed")
  expect_identical(err$reason, "blocked")
  close(x$s)
})

test_that("a headless session opens a window only for a check opening the page runs", {
  check <- function(expr) read_result(403, "<title>Just a moment...</title>",
                                      headers = challenge_headers)
  launched <- logical()
  local_mocked_bindings(
    sc_display_available = function() TRUE,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) {
      launched <<- c(launched, headed)
      fake_chrome(fake_session(read = check, downloads = "page\\.cfm"), headed = headed)
    },
    sc_wait_pass = function(session, url, timeout) a_clearance(url))
  s <- browser_session("https://example.org/", quiet = TRUE)
  err <- expect_error(read_page("https://example.org/page.cfm", session = s, quiet = TRUE),
                      class = "safeconduct_not_passed")
  expect_identical(err$reason, "challenged")
  expect_identical(launched, FALSE)
  expect_false(s$headed)
  close(s)

  # Held at the check where the page is opened: the session goes to a window.
  launched <- logical()
  local_mocked_bindings(
    sc_check_wait = function(headed) if (headed) 120 else 0,
    sc_launch_chrome = function(headed) {
      launched <<- c(launched, headed)
      events <- list(doc_event(403, challenge_headers, requestId = "c1"))
      events <- if (headed) c(events, list(doc_event(200, list(`content-type` = "text/html"),
                                                     requestId = "p1")))
                else rep(events, 5)
      fake_chrome(fake_session(read = check, events = events,
                               bodies = list(p1 = "<html></html>")), headed = headed)
    })
  s <- browser_session("https://example.org/", quiet = TRUE)
  msgs <- capture_messages(r <- read_page("https://example.org/page.cfm", session = s))
  expect_match(paste(msgs, collapse = ""), "check at the page's URL on 'example.org'; opening a window")
  expect_identical(launched, c(FALSE, TRUE))
  expect_true(s$headed)
  expect_identical(r$status_code, 200L)
  close(s)
})

test_that("a session opens its browser again when it has gone away", {
  x <- local_session()
  x$chrome$session$active <- FALSE
  fresh <- fake_chrome(fake_session(read = read_result()), headed = TRUE)
  opened <- list()
  local_mocked_bindings(sc_launch_chrome = function(headed) {
    opened <<- c(opened, headed); fresh
  })
  msgs <- capture_messages(r <- read_page("https://example.org/feed.json", session = x$s))
  expect_match(paste(msgs, collapse = ""), "gone away.*window closed.*opening another")
  expect_identical(opened, list(TRUE))
  expect_true(x$chrome$is_closed())
  expect_identical(x$s$chrome$session, fresh$session)
  expect_identical(r$status_code, 200L)
  expect_true(isTRUE(x$s$open))
  # Quietly, when asked.
  fresh$session$active <- FALSE
  expect_silent(read_page("https://example.org/feed.json", session = x$s, quiet = TRUE))
  close(x$s)
})

test_that("a session opens its browser again when it goes away mid-read", {
  first <- fake_session(read = function(expr) {
    first$active <- FALSE
    stop("Session and underlying target have been closed.")
  })
  x <- local_session(first, headed = FALSE)
  fresh <- fake_chrome(fake_session(read = read_result()), headed = FALSE)
  local_mocked_bindings(sc_launch_chrome = function(headed) fresh)
  msgs <- capture_messages(r <- read_page("https://example.org/feed.json", session = x$s))
  expect_match(paste(msgs, collapse = ""), "gone away; opening another")
  expect_false(grepl("window", paste(msgs, collapse = "")))
  expect_identical(r$status_code, 200L)
  expect_identical(x$s$chrome$session, fresh$session)
  # Gone again during the retry: the error is reported, not retried for ever.
  fresh$session$active <- FALSE
  again <- fake_chrome(fake_session(read = function(expr) {
    again$session$active <- FALSE
    stop("Session has been closed.")
  }), headed = FALSE)
  local_mocked_bindings(sc_launch_chrome = function(headed) again)
  expect_error(read_page("https://example.org/feed.json", session = x$s, quiet = TRUE),
               "browser went away", class = "safeconduct_download_error")
  close(x$s)
})

test_that("a session that cannot open its browser again says why", {
  x <- local_session()
  x$chrome$session$active <- FALSE
  local_mocked_bindings(sc_browser_unavailable_reason = function() "no Chrome here")
  expect_error(read_page("https://example.org/feed.json", session = x$s, quiet = TRUE),
               "no Chrome or Chromium was found", class = "safeconduct_unavailable")
  local_mocked_bindings(sc_browser_unavailable_reason = function() NULL,
                        sc_wait_pass = function(session, url, timeout)
                          stop(sc_error("safeconduct_not_passed", "nope", reason = "blocked")))
  expect_error(read_page("https://example.org/feed.json", session = x$s, quiet = TRUE),
               class = "safeconduct_not_passed")
  # A session the user closed is not reopened.
  close(x$s)
  expect_error(read_page("https://example.org/feed.json", session = x$s),
               "has been closed", class = "safeconduct_unavailable")
})

test_that("a session downloads in a browser opened again", {
  x <- local_session(headed = FALSE)
  x$chrome$session$active <- FALSE
  fresh <- fake_chrome(fake_session(events = list(dl_event("completed", "g1", 4, 4))),
                       headed = FALSE)
  local_mocked_bindings(sc_launch_chrome = function(headed) fresh)
  dest <- withr::local_tempfile()
  msgs <- capture_messages(fetch("https://example.org/x.zip", dest, session = x$s))
  expect_match(paste(msgs, collapse = ""), "opening another")
  expect_identical(readLines(dest), "data")
  close(x$s)
})

test_that("a session's user agent is set before the check and kept through a reopen", {
  first <- fake_session(read = read_result(), ua = "Mozilla/5.0 (fake) HeadlessChrome/1")
  x <- local_session(first, headed = FALSE, useragent = TRUE)
  expect_identical(first$calls, "ua:Mozilla/5.0 (fake) Chrome/1")
  expect_true(x$s$useragent)
  first$active <- FALSE
  fresh <- fake_chrome(fake_session(read = read_result(),
                                    ua = "Mozilla/5.0 (fake) HeadlessChrome/1"), headed = FALSE)
  local_mocked_bindings(sc_launch_chrome = function(headed) fresh)
  r <- read_page("https://example.org/feed.json", session = x$s, quiet = TRUE)
  expect_identical(r$status_code, 200L)
  expect_identical(fresh$session$calls[[1]], "ua:Mozilla/5.0 (fake) Chrome/1")
  close(x$s)

  x <- local_session(fake_session(read = read_result()), headed = FALSE, useragent = "Mine/2")
  expect_identical(x$chrome$session$calls, "ua:Mine/2")
  expect_identical(x$s$useragent, "Mine/2")
  close(x$s)
  expect_error(browser_session("https://example.org/", useragent = 3), "one string")
})

test_that("a session's headless download that does not pass its check moves to a window", {
  chromes <- list()
  local_mocked_bindings(
    sc_display_available = function() TRUE,
    sc_browser_unavailable_reason = function() NULL,
    sc_launch_chrome = function(headed) {
      ch <- fake_chrome(headed = headed)
      chromes[[length(chromes) + 1L]] <<- ch
      ch
    },
    sc_wait_pass = function(session, url, timeout) a_clearance(url),
    sc_browser_download = function(session, url, destfile, quiet, timeout, headed, ...) {
      if (!headed) stop(sc_error("safeconduct_not_passed", "still checking",
                                 reason = "timeout"))
      writeLines("x", destfile); invisible(destfile)
    })
  s <- browser_session("https://example.org/", quiet = TRUE)
  expect_false(s$headed)
  expect_identical(s$mode, "auto")
  dest <- withr::local_tempfile()
  msgs <- paste(capture_messages(fetch("https://example.org/x.zip", dest, session = s)),
                collapse = "")
  expect_match(msgs, "did not get through the check at the file's URL on 'example.org'; opening a window for the session")
  expect_true(s$headed)
  expect_true(chromes[[1]]$is_closed())
  expect_false(chromes[[2]]$is_closed())
  expect_identical(readLines(dest), "x")

  # From then on the session's window is used, and reopened as a window.
  fetch("https://example.org/y.zip", dest, quiet = TRUE, session = s)
  expect_length(chromes, 2)
  close(s)
  expect_true(chromes[[2]]$is_closed())

  # A session headless by choice is not moved to a window.
  s <- browser_session("https://example.org/", quiet = TRUE, headed = FALSE)
  expect_error(fetch("https://example.org/x.zip", dest, quiet = TRUE, session = s),
               class = "safeconduct_not_passed")
  expect_false(s$headed)
  close(s)
})

test_that("a session brings its tab onto the URL's origin before reading", {
  ses <- fake_session(read = read_result(), origin = "https://www.example.org",
                      cookies = list(list(name = "__cf_bm", value = "host")))
  x <- local_session(ses)
  r <- read_page("https://example.org/feed.json", session = x$s)
  expect_identical(sum(grepl("^navigate:", ses$calls)), 1L)
  expect_identical(x$s$clearance$cookie, "__cf_bm=host")
  expect_identical(r$status_code, 200L)
  # Once there, the next read goes straight ahead.
  read_page("https://example.org/other.json", session = x$s)
  expect_identical(sum(grepl("^navigate:", ses$calls)), 1L)
  close(x$s)
})
