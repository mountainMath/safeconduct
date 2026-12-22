# The public flow.
#
# A plain request first; only a refusal that a browser gets past -- a browser
# check or a block page, see `R/probe.R` -- brings a browser into it, so a
# server that stops refusing is simply fetched. The browser is opened on the
# host's root and the host's answer to it watched (`sc_wait_pass()`). Once
# the host has answered, one ranged probe asks whether curl, carrying the
# browser's user agent and cookies, is served the resource. After a check it
# often is: the clearance is tied to the address and the user-agent string,
# and the handoff works -- until the vendor escalates, after which the same
# handoff is answered with the check again. After a block it is not: the
# rule is about the client, not a cookie. So when the handoff fails the
# browser downloads the file itself: it is the one client whose clearance is
# never in doubt. The handoff is kept because it is the lighter path when it
# works -- no window for the length of a transfer -- and because its
# clearance is reused for the next file from the same host without opening
# a browser at all.

# One clearance per host, kept for the session. Cloudflare's cookie lasts
# about half an hour; rather than track that, a cached clearance is probed
# and dropped when the probe says it has lapsed.
sc_clearance_cache <- new.env(parent = emptyenv())

#' Download a file, through a browser if the server insists on one
#'
#' Fetches `url` to `destfile`. A plain request is made first, and if the
#' file comes no browser is involved. If the server answers with a browser
#' check ([is_challenge()]) or a block page ([is_block()]), a Chrome with a
#' throwaway profile is opened on the host, any check runs, and the file is
#' downloaded: through curl carrying the browser's clearance where the server
#' accepts that, and in the browser itself where it does not. A clearance
#' curl can use is kept for the rest of the R session, so later files from
#' the host need no browser.
#'
#' Nothing is simulated. A check that shows a "Verify you are human" box
#' waits in a window, for up to two minutes, for a person to click it. The
#' window is brought to the front when a check shows in it, and wants to be
#' left there until it is through: a check run with the window behind
#' something else is reissued on every click. A
#' file downloaded in the browser lands under [tempdir()] and is moved to
#' `destfile` when complete.
#'
#' A URL may be a page rather than a file. Where the browser is served a
#' page to show instead of a download, the page is saved when the URL names
#' a page (`.html`, `.cfm`, `.php` and the like) or `destfile` ends in
#' `.html` or `.htm`; a page at a URL that names a file of another kind, or
#' one the browser was redirected to, is an error, since it is not the file.
#' A document Chrome would show rather than download, such as JSON or plain
#' text, is saved as it was sent, and a PDF is downloaded rather than shown.
#'
#' @section Requirements:
#' The package installs and loads without a browser, and a request the
#' server does not refuse is made with curl and never needs one; only a
#' request that does need one fails without it, with `safeconduct_unavailable`
#' (see "Errors"). The browser is Chrome or Chromium, found by
#' [chromote::find_chrome()]; the `CHROMOTE_CHROME` environment variable
#' points at one somewhere unusual,
#' and [browser_available()] says whether one can be opened here.
#' `options(safeconduct.browser = FALSE)` never opens a browser; the window's
#' size and the other options are described in [safeconduct-package].
#'
#' @section Errors:
#' Every error raised here is of class `safeconduct_error`, and one of the
#' classes below. They are a stable interface: a calling package can catch
#' them to fall back, to a manual download or a message of its own, without
#' matching the message text, which may change.
#'
#' * `safeconduct_unavailable`: no browser can be opened here. No Chrome or
#'   Chromium was found, `options(safeconduct.browser = FALSE)` is set,
#'   Chrome would not start, or a [browser_session()] passed in has been
#'   closed. [browser_available()] says beforehand whether a browser can be
#'   opened, and [browser_advice()] gives a line to show the person when it
#'   cannot.
#' * `safeconduct_not_passed`: a browser was opened but did not get
#'   through. Its `reason` field is `"timeout"` when the check was not passed
#'   in time, `"blocked"` when the server blocks the browser too, and
#'   `"challenged"` when the browser was let through but a read it then made
#'   was answered with the check again; a refused read also carries its HTTP
#'   status in `status`.
#' * `safeconduct_download_error`: the browser got through, but the transfer
#'   or the read failed.
#'
#' For example:
#'
#' ```r
#' tryCatch(
#'   fetch(url, destfile),
#'   safeconduct_unavailable = function(e) message(browser_advice()),
#'   safeconduct_not_passed = function(e) message("Download it by hand from ", url))
#' ```
#'
#' @section When a host tightens its check:
#' A host behind Cloudflare judges the address a request comes from, not
#' only the browser: every request from the same address counts, the
#' browser's and the caller's own alike. After a burst of requests -- some
#' forty ranged requests in parallel to one host, in one case -- the host
#' may tighten its check for the address, so that a headless browser which
#' got through a minute ago times out, or a window wants a click it did not
#' need before. Keep plain requests to such a host to one or two at a time,
#' make several reads through one [browser_session()] rather than a browser
#' each, and when a check is not passed, try again in a while, or with
#' `headed = TRUE` so that a person can click it.
#'
#' @section Tips:
#' At the console, once a host has been found to need a window or the browser
#' for the transfer, a tip says how to skip the finding out next time:
#' `headed = TRUE`, or a [browser_session()]. Tips come once per host and R
#' session, not when `quiet`, and not for calls made from another package.
#' They are messages of class `safeconduct_hint`.
#'
#' @param url The file's URL.
#' @param destfile Where to write it. A failed transfer leaves nothing there.
#' @param quiet Suppress progress messages.
#' @param headed How to run the browser when one is needed. `"auto"`, the
#'   default, runs headless and opens a window only when the headless run
#'   ends on a check or a block and there is a display to show it on; `TRUE`
#'   opens a window at once; `FALSE` never does. A second check, at the
#'   file's URL, takes headless Chrome about two minutes to pass unclicked,
#'   where a window is through as soon as its box is clicked: `"auto"` waits
#'   those minutes before opening a window, `TRUE` skips the wait.
#' @param useragent The browser's user-agent string. `TRUE`, the default,
#'   drops the word `Headless` from Chrome's own string, which some hosts
#'   refuse on that word alone, and changes nothing else; `NULL` leaves
#'   Chrome's own; a string is used as given.
#' @param timeout Seconds a transfer in the browser may take.
#' @param session A [browser_session()]. The file is then downloaded in that
#'   browser without probing, with the session's `headed` and `useragent`,
#'   and the browser stays open; one that has gone away is reopened first.
#' @return `destfile`, invisibly. For the errors raised, see "Errors" below.
#' @examples
#' \dontrun{
#' url <- paste0("https://www12.statcan.gc.ca/census-recensement/2021/",
#'               "geo/sip-pis/rnf-frr/files-fichiers/lrnf000r21a_e.zip")
#' fetch(url, "lrnf000r21a_e.zip")
#' }
#' @export
fetch <- function(url, destfile, quiet = FALSE, timeout = 3600, session = NULL,
                  headed = "auto", useragent = TRUE) {
  if (!is.null(session)) {
    s <- sc_session_check(session)
    return(sc_session_do(s, quiet = quiet, function(chrome) {
      fallback <- !chrome$headed && identical(s$mode, "auto")
      tryCatch(
        sc_browser_download(chrome$session, url, destfile, quiet = quiet,
                            timeout = timeout, headed = chrome$headed,
                            fallback = fallback),
        safeconduct_not_passed = function(e) {
          if (!fallback || !identical(e$reason, "timeout")) stop(e)
          s$headed <- TRUE
          sc_session_reopen(s, quiet, why = paste0(
            "Headless Chrome did not get through the check at the file's URL ",
            "on '", s$host, "'; opening a window for the session."))
          sc_browser_download(s$chrome$session, url, destfile, quiet = quiet,
                              timeout = timeout, headed = TRUE)
        })
    }))
  }
  hints <- sc_hints_on(quiet)
  p <- sc_probe(url)
  if (!sc_needs_browser(p)) return(sc_curl_download(url, destfile, quiet = quiet))

  host <- sc_url_host(url)
  cached <- sc_clearance_cache[[host]]
  if (!is.null(cached)) {
    if (!sc_needs_browser(sc_probe(url, cached))) {
      return(sc_curl_download(url, destfile, quiet = quiet, clearance = cached))
    }
    rm(list = host, envir = sc_clearance_cache)
  }

  sc_with_browser(url, quiet = quiet, what = p, headed = headed,
                  useragent = useragent, hints = hints, function(chrome) {
    if (!sc_needs_browser(sc_probe(url, chrome$clearance))) {
      sc_message(quiet, "  Passed; downloading with curl under the browser's clearance.")
      assign(host, chrome$clearance, envir = sc_clearance_cache)
      chrome$close()
      return(sc_curl_download(url, destfile, quiet = quiet,
                              clearance = chrome$clearance))
    }
    sc_message(quiet, "  Passed, but the clearance does not transfer to curl; ",
               "downloading under escort, in the browser",
               if (chrome$headed) " window, which stays open until it is done."
               else ".")
    used <- sc_escorted_download(chrome, url, destfile, quiet, timeout, hints)
    sc_hint_session(hints, url, "fetch", used)
    invisible(destfile)
  })
}

# Download in the browser the host let through. In auto mode, should
# headless Chrome not get through a check the host runs at the file's URL
# within its wait, a window is opened and the download made there: the box
# such a check shows can be clicked by the person at the window, which
# headless Chrome has no one to do. Returns the browser the download was
# made in, for the tips; a window opened here is closed before returning.
sc_escorted_download <- function(chrome, url, destfile, quiet = FALSE,
                                 timeout = 3600, hints = FALSE) {
  fallback <- !chrome$headed && identical(chrome$mode, "auto")
  tryCatch({
    sc_browser_download(chrome$session, url, destfile, quiet = quiet,
                        timeout = timeout, headed = chrome$headed,
                        fallback = fallback, hints = hints)
    chrome
  }, safeconduct_not_passed = function(e) {
    if (!fallback || !identical(e$reason, "timeout")) stop(e)
    host <- sc_url_host(url)
    sc_message(quiet, "  Headless Chrome did not get through the check at the ",
               "file's URL; opening a window.", sc_window_note())
    chrome$close()
    window <- sc_open_attempt(url, TRUE, NULL, chrome$useragent)
    if (inherits(window, "error")) stop(window)
    on.exit(window$close(), add = TRUE)
    window$fell_back <- TRUE
    window$mode <- chrome$mode
    window$useragent <- chrome$useragent
    sc_hint(hints, paste0("headed:", host),
      "a window is what gets through at '", host, "'; ",
      "headed = TRUE goes straight to one next time.")
    sc_browser_download(window$session, url, destfile, quiet = quiet,
                        timeout = timeout, headed = TRUE)
    window
  })
}

# Read in the browser the host let through, and make sure the read was
# served. Passing the check on the host's root does not always mean the
# host serves the browser's reads: www12.statcan.gc.ca answered the page's
# `fetch()` with the check again, a 403 carrying `cf-mitigated: challenge`,
# right after headless Chrome had passed it (December 2026, issue #6). That
# answer used to be handed back as the response, a 403 whose body was the
# check page, for the caller to take for the host's own.
#
# A `fetch()` cannot run a check; opening the page can, and www12 served the
# same URL, opened in the tab, with a 200 after a check that passed with
# nothing clicked. So a read answered with the check is made again by
# opening the page (`sc_navigate_read()`). A read answered with a block page
# is not: a block is a rule about the client, which the browser opening the
# page would not change. Only when opening the page is no way in either --
# a URL Chrome would download rather than show -- is the refusal raised, as
# `safeconduct_not_passed` with `reason` "challenged" or "blocked" and the
# status the refusal came with.
#
# No window is opened for a refused `fetch()` read itself, even in auto
# mode: the refusal is not about headless Chrome. canivt measured on www12
# (November 2026) that a fresh browser's first `fetch()` read there gets
# through about half the time and every later one from the same browser is
# challenged, headed or not, and the headed session in issue #6 was refused
# the same way. A window is opened only, as for a download, when headless
# Chrome does not get through the check that opening the page runs
# (`fallback`, which `sc_escorted_read()` acts on).
sc_checked_read <- function(session, url, timeout = 120, headed = FALSE,
                            quiet = FALSE, fallback = FALSE) {
  r <- sc_browser_read(session, url, timeout = timeout)
  refusal <- sc_read_refusal(r)
  if (is.null(refusal)) return(r)
  if (identical(refusal, "challenged")) {
    sc_message(quiet, "  '", sc_url_host(url), "' answered the page's own ",
               "request with the browser check; opening the page instead.")
    opened <- sc_navigate_read(session, url, timeout = timeout,
                               headed = headed, quiet = quiet,
                               fallback = fallback)
    # Marked, so that a session knows to open its later pages straight away
    # (see `sc_session_read()`); the session takes the mark off.
    if (!is.null(opened)) return(structure(opened, opened = TRUE))
  }
  stop(sc_read_refused(url, refusal, r$status_code))
}

# `sc_checked_read()` in the browser `sc_open_browser()` opened. In auto
# mode, should headless Chrome not get through the check that opening the
# page runs within its wait, a window is opened on the host and the read
# made there, as `sc_escorted_download()` does for a file. Returns the
# response, with the browser it was read in as its "browser" attribute, for
# the tips; a window opened here is closed before returning.
sc_escorted_read <- function(chrome, url, quiet = FALSE, timeout = 120,
                             hints = FALSE) {
  fallback <- !chrome$headed && identical(chrome$mode, "auto")
  tryCatch({
    out <- sc_checked_read(chrome$session, url, timeout = timeout,
                           headed = chrome$headed, quiet = quiet,
                           fallback = fallback)
    structure(out, browser = chrome)
  }, safeconduct_not_passed = function(e) {
    if (!fallback || !identical(e$reason, "timeout")) stop(e)
    host <- sc_url_host(url)
    sc_message(quiet, "  Headless Chrome did not get through the check at the ",
               "page's URL; opening a window.", sc_window_note())
    chrome$close()
    window <- sc_open_attempt(url, TRUE, NULL, chrome$useragent, anchor = TRUE)
    if (inherits(window, "error")) stop(window)
    on.exit(window$close(), add = TRUE)
    window$fell_back <- TRUE
    window$mode <- chrome$mode
    window$useragent <- chrome$useragent
    sc_hint(hints, paste0("headed:", host),
      "a window is what gets through at '", host, "'; ",
      "headed = TRUE goes straight to one next time.")
    out <- sc_checked_read(window$session, url, timeout = timeout,
                           headed = TRUE, quiet = quiet)
    structure(out, browser = window)
  })
}

# Is a response read in the browser a check or a block rather than the
# host's answer? Returns "challenged", "blocked" or NULL.
sc_read_refusal <- function(r) {
  d <- sc_describe_response(r$status_code, r$headers, r$content)
  if (isTRUE(d$blocked)) "blocked"
  else if (isTRUE(d$challenged)) "challenged"
  else NULL
}

# The error for a read the host answered with a check or a block after the
# browser had been let through. Its `reason` is the refusal: "challenged"
# or "blocked"; its `status` the HTTP status the refusal came with.
sc_read_refused <- function(url, refusal, status) {
  host <- sc_url_host(url)
  msg <- if (identical(refusal, "blocked")) paste0(
    "'", host, "' let the browser through, but answered its read of '", url,
    "' with a block page (status ", status, "); there is no safe conduct to ",
    "be had here.")
  else paste0(
    "'", host, "' let the browser through, but answered its read of '", url,
    "' with the browser check again (status ", status, "). Some hosts check ",
    "the requests a page makes as well as the pages it opens. A host may also ",
    "tighten its check after a burst of requests from one address; try again ",
    "in a while.")
  sc_error("safeconduct_not_passed", msg, reason = refusal,
           status = as.integer(status))
}

#' Read a page or a feed into memory, through a browser if the server insists
#'
#' [fetch()] for a page or a feed: the response is returned rather than
#' written to disk, shaped like [curl::curl_fetch_memory()]'s, by the same
#' route; where only the browser is served, the page the browser holds on
#' the host reads it. For a feed read every few minutes, pass a
#' [browser_session()] instead of opening a browser per call; a check the
#' host asks for again meanwhile is passed and the read repeated.
#'
#' A host may let the browser through and still answer the page's own
#' request for the URL with its check. The page is then opened in the
#' browser instead, as a person would open it, the check run there, and the
#' page read from what the browser was sent; a session that has had to do
#' this opens its later pages on the host straight away. A read still
#' answered with the check after that, or with a block page, is an error,
#' not a response.
#'
#' @inheritParams fetch
#' @param session A [browser_session()] on the host. The page is then read in
#'   that browser without probing.
#' @param timeout Seconds a read in the browser may take.
#' @return A list: `url` (after redirects), `status_code`, `type` (the
#'   `content-type`, lower case), `headers` (a named list) and `content`
#'   (raw). An HTTP error status is returned, not raised, except for a
#'   check or a block page the browser is answered with after it was let
#'   through, which is raised as `safeconduct_not_passed`. Parse it with
#'   [page_text()], [page_json()] or [page_html()]. For the errors raised,
#'   see "Errors" below.
#' @inheritSection fetch Errors
#' @inheritSection fetch When a host tightens its check
#' @examples
#' \dontrun{
#' r <- read_page("https://results.vancouver.ca/data/arearesults.json")
#' page_json(r)
#' }
#' @export
read_page <- function(url, session = NULL, quiet = FALSE, timeout = 120,
                      headed = "auto", useragent = TRUE) {
  if (!is.null(session)) return(sc_session_read(session, url, quiet, timeout))
  hints <- sc_hints_on(quiet)
  p <- sc_probe(url)
  if (!sc_needs_browser(p)) return(sc_curl_fetch(url))

  host <- sc_url_host(url)
  cached <- sc_clearance_cache[[host]]
  if (!is.null(cached)) {
    if (!sc_needs_browser(sc_probe(url, cached))) return(sc_curl_fetch(url, cached))
    rm(list = host, envir = sc_clearance_cache)
  }

  sc_with_browser(url, quiet = quiet, what = p, headed = headed,
                  useragent = useragent, hints = hints, anchor = TRUE,
                  function(chrome) {
    if (!sc_needs_browser(sc_probe(url, chrome$clearance))) {
      sc_message(quiet, "  Passed; reading with curl under the browser's clearance.")
      assign(host, chrome$clearance, envir = sc_clearance_cache)
      chrome$close()
      return(sc_curl_fetch(url, chrome$clearance))
    }
    sc_message(quiet, "  Passed, but the clearance does not transfer to curl; ",
               "reading under escort, in the browser.")
    out <- sc_escorted_read(chrome, url, quiet = quiet, timeout = timeout,
                            hints = hints)
    if (isTRUE(attr(out, "checked"))) sc_hint_pages(hints, url)
    else sc_hint_session(hints, url, "read_page", attr(out, "browser"))
    attributes(out) <- attributes(out)["names"]
    out
  })
}

#' Get a clearance for a host from a browser
#'
#' Opens a Chrome on the host, lets any check run, and returns the browser's
#' user-agent string and cookies, which [clearance_handle()] puts on a curl
#' request. Whether the server then serves curl is the server's call: after
#' a block page it usually does not, since the rule is about the client, and
#' [fetch()] then downloads in the browser instead. Clearances are cached per
#' host for the R session.
#'
#' @inheritParams fetch
#' @param refresh Get a new clearance even when one is cached.
#' @param wait Seconds to wait for the check to pass: by default two minutes
#'   with a window, so that a person can click, and thirty seconds headless.
#' @return A `safeconduct_clearance`: a list with `host`, `useragent`,
#'   `cookie` (one `Cookie:` header value) and `time`. For the errors
#'   raised, see "Errors" below.
#' @inheritSection fetch Errors
#' @inheritSection fetch When a host tightens its check
#' @examples
#' \dontrun{
#' cl <- clearance("https://www12.statcan.gc.ca/")
#' curl::curl_fetch_memory("https://www12.statcan.gc.ca/", clearance_handle(cl))
#' }
#' @export
clearance <- function(url, refresh = FALSE, quiet = FALSE, wait = NULL,
                      headed = "auto", useragent = TRUE) {
  host <- sc_url_host(url)
  if (!refresh) {
    cached <- sc_clearance_cache[[host]]
    if (!is.null(cached)) return(cached)
  }
  chrome <- sc_open_browser(url, quiet = quiet, wait = wait, headed = headed,
                            useragent = useragent, hints = sc_hints_on(quiet))
  chrome$close()
  assign(host, chrome$clearance, envir = sc_clearance_cache)
  chrome$clearance
}

#' Download a file in a browser
#'
#' Opens a Chrome with a throwaway profile on the host, lets any check run,
#' and downloads `url` in it, with no plain request first. [fetch()] does
#' this only when it has to.
#'
#' @inheritParams fetch
#' @return `destfile`, invisibly. For the errors raised, see "Errors" below.
#' @inheritSection fetch Errors
#' @inheritSection fetch When a host tightens its check
#' @examples
#' \dontrun{
#' download_in_browser("https://example.org/large.zip", "large.zip")
#' }
#' @export
download_in_browser <- function(url, destfile, quiet = FALSE, timeout = 3600,
                                headed = "auto", useragent = TRUE) {
  hints <- sc_hints_on(quiet)
  sc_with_browser(url, quiet = quiet, headed = headed, useragent = useragent,
                  hints = hints, function(chrome) {
    sc_escorted_download(chrome, url, destfile, quiet, timeout, hints)
    invisible(destfile)
  })
}

# Open a browser on the host and run `fn(chrome)` in it; the browser is
# closed afterwards whatever happens. `fn` may close it earlier itself.
sc_with_browser <- function(url, fn, quiet = FALSE, wait = NULL, what = NULL,
                            headed = "auto", useragent = TRUE, hints = FALSE,
                            anchor = FALSE) {
  chrome <- sc_open_browser(url, quiet = quiet, wait = wait, what = what,
                            headed = headed, useragent = useragent, hints = hints,
                            anchor = anchor)
  on.exit(chrome$close(), add = TRUE)
  invisible(fn(chrome))
}

# Open a browser on the host's root and wait for the host to answer it.
# Returns the launched browser with its `clearance` added, or raises
# `safeconduct_unavailable` / `safeconduct_not_passed`. In "auto" mode a
# headless attempt that ends on a check or a block is made again in a window.
# `what` is the probe that brought the browser in, for the message;
# `useragent` the string the browser is to announce (see
# `sc_set_useragent()`); `hints` whether tips may be shown (see `sc_hint()`);
# `anchor` whether the browser is to end on the origin of `url` itself, for
# a read made from the page (see `sc_anchor()`).
sc_open_browser <- function(url, quiet = FALSE, wait = NULL, what = NULL,
                            headed = "auto", useragent = TRUE, hints = FALSE,
                            anchor = FALSE) {
  useragent <- sc_useragent_check(useragent)
  reason <- sc_browser_unavailable_reason()
  if (!is.null(reason)) {
    stop(sc_error("safeconduct_unavailable", sc_browser_advice(reason, url)))
  }
  mode <- sc_headed_mode(headed)
  headed <- identical(mode, "headed")
  host <- sc_url_host(url)
  sc_message(quiet,
    if (isTRUE(what$challenged)) paste0("'", host, "' is asking for a browser check; sending a browser through.")
    else if (isTRUE(what$blocked)) paste0("'", host, "' turns plain requests away; sending a browser through.")
    else paste0("Sending a browser through to '", host, "'."),
    if (headed) sc_window_note()
    else if (identical(mode, "auto")) "\n  Trying headless Chrome first."
    else "\n  Using headless Chrome.")
  chrome <- sc_open_attempt(url, headed, wait, useragent, anchor)
  if (inherits(chrome, "safeconduct_not_passed") && identical(mode, "auto")) {
    blocked <- identical(chrome$reason, "blocked")
    sc_message(quiet, "  Headless Chrome did not get through; opening a window.",
               sc_window_note())
    chrome <- sc_open_attempt(url, TRUE, wait, useragent, anchor)
    if (!inherits(chrome, "error")) {
      chrome$fell_back <- TRUE
      sc_hint(hints, paste0("headed:", host),
        "a window is what gets through at '", host, "'; ",
        "headed = TRUE goes straight to one next time.",
        if (blocked && is.null(useragent)) paste0(
          "\n       Some hosts block headless Chrome on the word \"Headless\" in ",
          "its user-agent string alone; useragent = TRUE drops the word."))
    }
  }
  if (inherits(chrome, "error")) stop(chrome)
  chrome$useragent <- useragent
  chrome$mode <- mode
  chrome
}

sc_window_note <- function() {
  paste0("\n  Opening a Chrome window; this usually takes a few seconds.",
         "\n  If it shows a \"Verify you are human\" box, click the box and ",
         "leave the window in front until it is through.")
}

# One launch and pass. Returns the browser, or the `safeconduct_not_passed`
# condition after closing it. A window on a screen can be clicked by whoever
# is at it, whether or not R is interactive, so its wait is for the person,
# not the check; headless Chrome has no one to wait for. A block page met
# while bringing the tab onto the URL's own origin (`anchor`, see
# `sc_anchor()`) ends the attempt the same way, so that "auto" can open a
# window for it too.
sc_open_attempt <- function(url, headed, wait = NULL, useragent = TRUE,
                            anchor = FALSE) {
  wait <- wait %||% if (headed) 120 else 30
  chrome <- tryCatch(sc_launch_chrome(headed), error = function(e) {
    stop(sc_error("safeconduct_unavailable", paste0(
      "Could not start Chrome: ", conditionMessage(e))))
  })
  chrome$wait <- wait
  tryCatch({
    sc_set_useragent(chrome$session, useragent)
    chrome$clearance <- sc_wait_pass(chrome$session, sc_host_root(url), wait)
    if (anchor)
      chrome$clearance <- sc_anchor(chrome$session, url) %||% chrome$clearance
    chrome
  }, safeconduct_not_passed = function(e) {
    chrome$close()
    e
  }, error = function(e) {
    # Any other failure, or an interrupt while a window waits for a click,
    # would otherwise leave Chrome running: the caller's `on.exit()` that
    # closes it is only set once this returns the browser. A window left on
    # screen stays there until the process handle happens to be collected.
    chrome$close()
    stop(e)
  }, interrupt = function(e) {
    chrome$close()
    signalCondition(e)
    invokeRestart("abort")
  })
}

# Indirection so the flow can be tested without a network.
sc_probe <- function(url, clearance = NULL) probe(url, clearance)

# Fetch with curl, converting any failure -- unreachable host, HTTP error, an
# empty result -- into a `safeconduct_download_error`. curl writes to a
# temporary file and renames it on success, so a failed fetch leaves nothing
# behind. There is no overall timeout, but a transfer that stalls below a
# kilobyte a second for two minutes is abandoned.
sc_curl_download <- function(url, destfile, quiet = FALSE, clearance = NULL) {
  h <- clearance_handle(clearance, connecttimeout = 60,
              low_speed_limit = 1024, low_speed_time = 120)
  err <- NULL
  ok <- tryCatch({
    curl::curl_download(url, destfile, quiet = quiet, mode = "wb", handle = h)
    TRUE
  }, error = function(e) { err <<- conditionMessage(e); FALSE })
  ok <- ok && file.exists(destfile) && file.info(destfile)$size > 0
  if (!ok) {
    if (file.exists(destfile)) unlink(destfile)
    stop(sc_error("safeconduct_download_error", paste0(
      "Could not download '", url, "'",
      if (!is.null(err)) paste0(": ", err) else ".")))
  }
  invisible(destfile)
}

# Fetch into memory with curl, in the shape `read_page()` returns. Only a
# failure to get any response is an error; an HTTP error status is returned.
sc_curl_fetch <- function(url, clearance = NULL) {
  res <- tryCatch(
    curl::curl_fetch_memory(url, clearance_handle(clearance, connecttimeout = 60)),
    error = function(e) {
      stop(sc_error("safeconduct_download_error", paste0(
        "Could not read '", url, "': ", conditionMessage(e))))
    })
  h <- sc_parse_headers(rawToChar(res$headers))
  list(url = res$url, status_code = as.integer(res$status_code),
       type = tolower(h[["content-type"]] %||% NA_character_),
       headers = h, content = res$content)
}
