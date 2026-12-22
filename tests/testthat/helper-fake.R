# A stand-in for a chromote session: enough of the CDP surface that the
# document wait, the download loop and the in-browser read touch, scripted in
# advance.
#
# `events` is a list of events to deliver, one per `Browser.getVersion()` call
# (the loops' event pump). Make them with `dl_event()` (a
# `Browser.downloadProgress` event; `completed` also writes the file Chrome
# would have written) and `doc_event()` (a `Network.responseReceived` event
# for a document). `bodies` maps request ids to the bodies
# `Network.getResponseBody()` hands out; `read` is what `Runtime.evaluate()`
# returns for anything but the user-agent query, either a value or a
# function of the expression (one that raises stands for a browser that is
# not answering). `active` is what `is_active()` reports; set it to `FALSE`
# for a browser that has gone away. `origin` is what `location.origin` gives:
# NULL (the default) for a page whose origin is not asked about, or a string,
# which a navigation then replaces with the origin of where it went unless
# `follow` is FALSE (a host the tab cannot be brought to). A URL matching
# the regular expression `downloads` is one Chrome would download: the
# navigation reports `isDownload` and leaves the tab in place. With
# `upgrade`, a navigation to an http URL ends on the host's https origin.
fake_session <- function(events = list(), cookies = list(), payload = "data",
                         bodies = list(), read = NULL, ua = "Mozilla/5.0 (fake)",
                         origin = NULL, follow = TRUE, downloads = NULL,
                         upgrade = FALSE) {
  dl_callback <- NULL
  doc_callback <- NULL
  n <- 0L
  dir <- NULL
  session <- new.env()
  session$calls <- character()
  session$active <- TRUE
  session$is_active <- function() session$active
  session$ua <- ua
  session$origin <- origin
  session$Browser <- list(
    setDownloadBehavior = function(behavior, downloadPath = NULL, eventsEnabled = FALSE) {
      if (identical(behavior, "deny")) {
        session$calls <- c(session$calls, "deny")
        return(list())
      }
      dir <<- downloadPath
      session$download_dir <- downloadPath
      session$calls <- c(session$calls, "setDownloadBehavior")
      list()
    },
    downloadProgress = function(callback_, wait_) {
      dl_callback <<- callback_
      function() invisible(NULL)
    },
    getVersion = function() {
      n <<- n + 1L
      if (n <= length(events)) {
        ev <- events[[n]]
        if (!is.null(ev$download)) {
          if (identical(ev$download$state, "completed"))
            writeLines(payload, file.path(dir, ev$download$guid))
          if (!is.null(dl_callback)) dl_callback(ev$download)
        }
        if (!is.null(ev$document) && !is.null(doc_callback)) doc_callback(ev$document)
      }
      list(product = "Chrome/1")
    },
    cancelDownload = function(guid) {
      session$calls <- c(session$calls, paste0("cancel:", guid))
      list()
    })
  session$Page <- list(
    navigate = function(url, wait_ = TRUE, timeout_ = NULL) {
      session$calls <- c(session$calls, paste0("navigate:", url))
      if (!is.null(downloads) && grepl(downloads, url))
        return(list(errorText = "net::ERR_ABORTED", isDownload = TRUE))
      if (!is.null(session$origin) && follow) {
        to <- sc_url_origin(url)
        session$origin <- if (upgrade) sub("^http:", "https:", to) else to
      }
      list(isDownload = FALSE)
    },
    getFrameTree = function() list(frameTree = list(frame = list(id = "main"))),
    bringToFront = function() {
      session$calls <- c(session$calls, "front")
      list()
    })
  session$Network <- list(
    enable = function() list(),
    setUserAgentOverride = function(userAgent) {
      session$calls <- c(session$calls, paste0("ua:", userAgent))
      session$ua <- userAgent
      list()
    },
    getCookies = function(urls) list(cookies = cookies),
    responseReceived = function(callback_, wait_) {
      doc_callback <<- callback_
      function() invisible(NULL)
    },
    getResponseBody = function(requestId) {
      body <- bodies[[requestId]]
      if (is.null(body)) stop("No resource with given identifier found")
      list(body = body, base64Encoded = FALSE)
    })
  session$Runtime <- list(
    evaluate = function(expr, ..., timeout_ = NULL) {
      if (!is.null(timeout_)) session$evaluate_timeout <- timeout_
      if (identical(expr, "navigator.userAgent"))
        return(list(result = list(value = session$ua)))
      if (identical(expr, "location.origin"))
        return(list(result = list(value = session$origin)))
      session$calls <- c(session$calls, "evaluate")
      value <- if (is.function(read)) read(expr) else read
      list(result = list(value = value))
    })
  session
}

dl_event <- function(state, guid, received = 0, total = 0) {
  list(download = list(state = state, guid = guid, receivedBytes = received,
                       totalBytes = total))
}

doc_event <- function(status, headers = list(), frameId = "main",
                      requestId = "r1", url = "https://example.org/",
                      mimeType = "text/html") {
  list(document = list(
    type = "Document", frameId = frameId, requestId = requestId,
    response = list(status = status, headers = headers, url = url,
                    mimeType = mimeType)))
}

block_page <- paste0("<html><head><title>Attention Required! | Cloudflare",
                     "</title></head><body><div id=\"cf-error-details\">",
                     "Sorry, you have been blocked</div></body></html>")
cf_headers <- list(server = "cloudflare", `content-type` = "text/html")
challenge_headers <- c(cf_headers, list(`cf-mitigated` = "challenge"))

# What the read script returns for a response.
read_result <- function(status = 200, body = '{"a":1}',
                        headers = list(`content-type` = "application/json")) {
  list(ok = TRUE, status = status, url = "https://example.org/feed.json",
       headers = headers, body = jsonlite::base64_enc(charToRaw(body)))
}

# What the read script returns for a body too large to carry in one reply:
# it hands the bytes to Chrome as a download and reports the size, so the
# read collects the file rather than a base64 body.
read_spilled <- function(size = 40L * 1024L * 1024L, status = 200,
                         headers = list(`content-type` = "application/octet-stream")) {
  list(ok = TRUE, status = status, url = "https://example.org/feed.json",
       headers = headers, spilled = TRUE, size = size)
}

fake_chrome <- function(session = fake_session(), headed = TRUE,
                        mode = if (headed) "headed" else "auto") {
  closed <- FALSE
  session$headed <- headed
  list(session = session, headed = headed, wait = if (headed) 120 else 30,
       mode = mode, useragent = TRUE,
       close = function() closed <<- TRUE,
       is_closed = function() closed)
}

a_clearance <- function(url = "https://example.org/x.zip") {
  sc_clearance(url, "Mozilla/5.0 (fake)", "cf_clearance=abc; other=1")
}

reset_cache <- function() {
  rm(list = ls(sc_clearance_cache), envir = sc_clearance_cache)
}

reset_hints <- function() rm(list = ls(sc_hints, all.names = TRUE), envir = sc_hints)
