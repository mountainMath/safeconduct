# safeconduct 0.1.2

* A read in the browser that never gets an answer now fails after `timeout`
  seconds, as documented. The timeout was handed to chromote in
  milliseconds, which it reads as seconds, so the default of 120 seconds
  became about 33 hours (#7).

* A browser path that does not exist, such as a `CHROMOTE_CHROME` left
  pointing at a browser that has been uninstalled, now counts as no browser:
  `browser_available()` is `FALSE`, and a request that needs one fails with
  `safeconduct_unavailable` and advice on putting it right, instead of with
  the message from starting a program that is not there (#5).

* `browser_session()` says whether it passed a check or the host asked for
  none at its root, so that a session open in seconds does not look as if
  later pages will be spared the check. A page read behind a check gives a
  one-time tip at the console that the host checks every page the browser
  opens, which a session does not shorten (#6).

* The help for `page_text()` says that it returns a page's source, markup
  and all, and that `xml2::xml_text(page_html(resp))` gives its text (#6).

* `read_page()` reads a page whose host answers the browser's own request
  for it with the check, as www12.statcan.gc.ca does after letting the
  browser through on its root: the page is then opened in the browser, the
  check run there, and the page read from what the browser was sent. A
  `browser_session()` that has had to do this opens its later pages without
  trying the request first. Opening a page may still meet the check at its
  URL: www12 checks every page, and headless Chrome takes about two minutes
  to pass each one, with nothing clicked; a window there wants the box
  clicked on every page, so a session stays headless. A window is opened
  only when headless Chrome does not get through the check at all, as for a
  file (#6).

* `fetch()` in the browser saves a page it is served at the URL itself
  rather than refusing it as "a page, not the file", when the URL names a
  page (`.html`, `.cfm`, `.php` and the like) or `destfile` ends in `.html`
  or `.htm`. A document Chrome shows instead of downloading, such as JSON or
  plain text, is saved byte for byte rather than waited on for two minutes.
  And Chrome now downloads a PDF instead of opening it in its viewer, where
  `fetch()` waited for a download that never began (#6).

* `read_page()` no longer returns a browser check as if it were the page.
  A refusal that opening the page does not get past (a URL Chrome would
  download rather than show), or a block page, used to come back as an
  ordinary 403 response whose body was the check or block page. It is now
  raised as a `safeconduct_not_passed` error with `reason` `"challenged"`
  or `"blocked"` and the HTTP status in `status`, so that a caller
  retrying on a 403 no longer sends a window through the check over and
  over (#6).

# safeconduct 0.1.1

* `browser_advice()` gives one line telling the person what is missing when
  no browser can be opened here, and how to put it right, for a calling
  package to show; the `safeconduct_unavailable` error now says the same
  (#2).

* The error classes are documented as a stable interface, under "Errors" in
  `?fetch`, `?read_page`, `?clearance`, `?download_in_browser` and
  `?browser_session`, with how a calling package catches them (#2).

* The documentation now says that a host behind Cloudflare may tighten its
  check after a burst of requests from one address, the caller's own plain
  requests included, and the error for a check not passed in time suggests
  trying again later or with `headed = TRUE` (#2). `?probe` says that it is
  the one-request way to find out whether a host needs a browser.

* Closing a browser no longer writes an "[error] handle_read_frame error:
  websocketpp.transport:7 (End of File)" line to the console. Chrome was
  left to drop the connection when it quit, and the websocket library reports
  a connection dropped from the far side as an error, on stderr where neither
  `quiet = TRUE` nor `suppressMessages()` could hide it. The read or download
  itself was never affected. The connection is now closed from R's side
  first, while nothing is passing over it, and Chrome is then told to quit
  with a signal rather than over the connection (#2).

* `read_page()` and a `browser_session()` read from a host whose root
  redirects to another host. The check was passed on the root, and the read
  was then made from the other host's page, which the browser refuses as
  cross-origin with nothing more than "Failed to fetch" (seen with
  www150.statcan.gc.ca, whose root goes to www.statcan.gc.ca; #1). The
  browser now loads the URL itself when the root has sent it elsewhere and
  reads once it is on the host, and the clearance it hands over holds the
  host's own cookies rather than the other host's. A URL that the browser
  would download rather than show, such as a CSV or a ZIP file, is read from
  the host's `robots.txt` page instead, which puts the browser on the host
  just the same.

* `read_page()` and a `browser_session()` read an `http://` URL from a host
  that moves the browser to `https://`. The read was made over plain http
  from an https page, which the browser refuses; it is now made from the
  https URL.

* Interrupting a call while a window waits for a click, or an error while
  the browser is being opened, no longer leaves Chrome running. The browser
  was closed only once it had been opened successfully, so a window could
  stay on screen until R happened to clean it up.

* `read_page()` no longer hangs on a large resource. A body much past 32 MB
  never came back whole in the single protocol reply the browser read rode
  in, and the read's own timeout did not fire (seen on a 27.8 MB file from
  www12.statcan.gc.ca). A body over 16 MB is now handed to the browser as a
  download and collected as a file, so nothing large crosses the protocol;
  the content it returns is the same either way. The browser lets go of the
  body a few minutes later, so a long `browser_session()` does not hold every
  large body it has read.

# safeconduct 0.1.0

First release.

## Why this package exists

On October 2, 2026 Statistics Canada moved parts of its website behind a
Cloudflare browser check, among them the census geography and correspondence
files on www12.statcan.gc.ca. A plain HTTP request from R, whether through
`download.file()`, `curl` or anything built on them, has been answered with a
`403` check page instead of the file ever since, so those files became
unreachable from R by the usual means. That broke functionality in the
**cancensus** package, which downloads such files on its users' behalf, and it
broke every script that fetched them directly.

Statistics Canada is not alone. The City of Vancouver's Open Data portal
has moved its large file downloads behind a Cloudflare check as well. The
**VancouvR** package is itself unaffected, since the API it talks to and the
download links it serves work as before and nothing in the package starts a
download, but a user who follows one of those links programmatically fails
unless the download goes through safeconduct. As more public data moves
behind such checks, the need for this is broader than one package or one
agency.

safeconduct restores that access as a drop-in replacement for the download:
where a script called `download.file(url, destfile)`, it calls
`safeconduct::fetch(url, destfile)`, and a package does the same inside its
own download helper. Where the server serves the file to a plain request, that
is what happens and no browser is involved. Where it answers with a browser
check or a block page, a real Chrome with a throwaway profile is opened on the
host, the check runs, and the file is fetched: through `curl` carrying the
clearance the browser was given where the server accepts that, and in the
browser itself where it does not. The price is a dependency on an installed
Chrome or Chromium, and, when a check insists on a click, a window that waits
for the person at the screen to click it. Nothing is simulated and nothing is
clicked on anyone's behalf, so a check that wants a click cannot be passed
where no one is present, say in a container or on a build server.

## What is in it

* `fetch(url, destfile)` downloads a file, bringing in a browser only when a
  plain request is refused in a way a browser gets past. A clearance that
  `curl` can use is kept for the rest of the R session, so later files from
  the same host need no browser. A file downloaded in the browser lands under
  `tempdir()` and is moved to `destfile` when complete; nothing is written
  next to the destination meanwhile.
* `read_page(url)` is `fetch()` for a page or a feed: the response comes back
  in memory, shaped like `curl::curl_fetch_memory()`'s, by the same route,
  read in the browser where only the browser is served.
* `page_text()`, `page_json()` and `page_html()` parse a `read_page()`
  response, taking the charset from its headers and raising a non-2xx status
  as a classed `safeconduct_http_error`. Each also takes a URL, so
  `page_html(url)` stands in for `rvest::read_html(url)`.
* `browser_session(url)` keeps one browser open on a host for repeated
  `read_page()` and `fetch()` calls through their `session` argument. A check
  the host asks for again meanwhile is passed and the read repeated; a browser
  that has gone away, its window closed, is reopened at the next call.
* `probe(url)` says what a server serves at a URL and whether a browser is
  needed; `is_challenge(headers)` recognizes a Cloudflare browser check by its
  `cf-mitigated: challenge` header, and `is_block(status, headers, body)` the
  "Sorry, you have been blocked" page that carries no check.
* `clearance(url)` returns the user-agent string and cookies a browser was
  given on a host, and `clearance_handle(clearance)` puts them on a `curl`
  handle, for requests the package does not make itself.
* `browser_available()` says whether a browser can be opened on this machine,
  and why not if not. `download_in_browser()` is the browser transfer on its
  own.
* `headed`, an argument of every function that may open a browser, is
  `"auto"` by default: headless Chrome goes first, and a window is opened only
  when the headless run ends on a check or a block and there is a display to
  show it on. `TRUE` opens a window at once, `FALSE` never does.
* `useragent`, likewise an argument of every such function, is `TRUE` by
  default: the word `Headless` is dropped from Chrome's user-agent string and
  nothing else, because some hosts refuse headless Chrome on that word alone
  while serving the same browser once it is gone. `NULL` leaves Chrome's own
  string, and a string is used as given.
* Errors are classed under `safeconduct_error`: `safeconduct_unavailable` when
  no browser can be opened here, `safeconduct_not_passed` when a check was not
  passed in time or the server blocks the browser too, and
  `safeconduct_download_error` when the transfer failed. A calling package can
  catch these and turn them into instructions to download by hand.
  `options(safeconduct.browser = FALSE)` never opens a browser.
* At the console, once a host has been found to need a window or the browser
  for the transfer, a tip says how to skip the finding out next time. Tips come
  once per host and R session, and not for calls made from another package.
* A getting-started vignette, `vignette("safeconduct")`, walks through a
  Statistics Canada file behind a browser check and a Vancouver election file
  behind a block: what a plain request gets, what `probe()` says, and what
  `fetch()` does.
