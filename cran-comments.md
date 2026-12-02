# safeconduct 0.1.1

This is an update to the version currently on CRAN (0.1.0). It is submitted
together with canpumf 0.7.0, which suggests it.

## What triggered this

Statistics Canada has been moving its website behind a Cloudflare browser
check (a captcha) since October 2, 2026. 0.1.0 was written for that first
wave, the census files on www12.statcan.gc.ca. In November 2026, after several
rounds of changes on www150.statcan.gc.ca (some of them reverted), the check
came to cover the HTML pages there as well, among them the pages from
which the **canpumf** package learns which public use microdata files exist,
so on CRAN's donttest check canpumf 0.6.0 now fails in an example and has to
be fixed before 2027-01-11. canpumf 0.7.0 reads those pages through
safeconduct when it is available, and that exposed problems in 0.1.0 that this
release fixes:

* www150.statcan.gc.ca's root redirects to www.statcan.gc.ca. 0.1.0 passed the
  check on the root and then read from the other host's page, which the
  browser refuses as cross-origin ("Failed to fetch"). The browser now reads
  from the host's own origin, and the clearance it hands to curl holds that
  host's cookies.
* A read of a large file (a 27.8 MB StatCan file) never returned, because the
  body did not come back in a single protocol reply and the timeout did not
  fire. A body over 16 MB is now handed to the browser as a download.
* Closing a browser wrote an "[error] handle_read_frame error:
  websocketpp.transport:7 (End of File)" line to stderr, which `quiet = TRUE`
  and `suppressMessages()` could not hide. The connection is now closed from
  R's side before Chrome is told to quit.

Smaller fixes found along the way: an `http://` URL on a host that moves to
https is read over https, a file URL on a host whose root redirects elsewhere
is read from the host's own `robots.txt` page, and an interrupt or error
while a browser is being opened no longer leaves Chrome running.

For packages that use safeconduct (canpumf, cancensus), the error classes
are now documented as a stable interface, the documentation says how a burst
of plain requests can make a host tighten its check, and one new exported
function, `browser_advice()`, gives the line to show a user when no browser
can be opened. There are no other changes to the API, and none to the
dependencies.

## For the reviewer

As for 0.1.0: nothing that runs during `R CMD check` needs Chrome or the
network. The tests use a scripted stand-in for the Chrome DevTools Protocol,
examples that would open a browser are in `\dontrun{}`, the vignette is
precomputed, and nothing is written outside `tempdir()` other than the
`destfile` the user names.

## Test environments

* local macOS (aarch64-apple-darwin23), R 4.6.1, `R CMD check --as-cran`
* win-builder, R-release (R 4.6.2) and R-devel (2026-11-17 r90926)
* R-hub, `linux` (R-devel 2026-11-30 r91009 on Ubuntu) and `ubuntu-release`
  (R 4.6.2)

## R CMD check results

0 errors | 0 warnings | 0 notes

win-builder reported the README's R-CMD-check badge link
(https://github.com/mountainMath/safeconduct/actions/workflows/R-CMD-check.yaml)
as a 404: the workflow had been added on a branch, and GitHub shows a
workflow's page only once it is on the default branch. It has since been
merged and the link resolves.

## Reverse dependencies

* cancensus (Suggests, `>= 0.1.0`): checked against 0.1.1, no new problems.
* canpumf 0.7.0, submitted together with this release, suggests safeconduct;
  the version on CRAN (0.6.0) does not use it.
