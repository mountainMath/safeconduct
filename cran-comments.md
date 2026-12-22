# safeconduct 0.1.2

This is an update to the version currently on CRAN (0.1.1).

## What triggered this

Statistics Canada now runs a Cloudflare browser check on every HTML page of
www12.statcan.gc.ca, and since December 2026 on www150.statcan.gc.ca as
well, not only on the first request from a browser. In 0.1.1 a page read in
the browser on such a host came back as an ordinary 403 response whose body
was the check page, so a caller that retried on a 403 sent the browser
through the check over and over. This release fixes that and what was found
with it:

* A page whose host answers the browser's own request with the check is now
  opened in the browser, the check run there, and the page read from what
  the browser was sent. A refusal that cannot be got past is raised as the
  documented `safeconduct_not_passed` error instead of returned as a 403.
* `fetch()` saves a page served at the URL itself when the URL names a page,
  saves a document Chrome shows rather than downloads (JSON, plain text)
  byte for byte, and has Chrome download a PDF rather than open it in its
  viewer, where `fetch()` waited for a download that never began.
* The timeout of a read in the browser was handed to 'chromote' in
  milliseconds, which it reads as seconds, so a read that never got an
  answer waited about 33 hours instead of 120 seconds.
* A `CHROMOTE_CHROME` pointing at a file that is not there now counts as no
  browser, with the same advice as when none is installed.

There are no changes to the API or to the dependencies. New messages say
when a host checks every page, since a session does not save time there.

## For the reviewer

As for 0.1.0 and 0.1.1: nothing that runs during `R CMD check` needs Chrome
or the network. The tests use a scripted stand-in for the Chrome DevTools
Protocol, the one test that starts a real Chrome is skipped on CRAN, examples
that would open a browser are in `\dontrun{}`, the vignette is precomputed,
and nothing is written outside `tempdir()` other than the `destfile` the
user names.

## Test environments

* local macOS (aarch64-apple-darwin23), R 4.6.2, `R CMD check --as-cran`
* win-builder, R-release (R 4.6.2) and R-devel (2026-12-21 r91136)
* R-hub, `linux`, `windows` and `macos-arm64` (R-devel)
* GitHub Actions: Ubuntu (R-devel, R-release, R-oldrel-1), macOS and Windows
  (R-release), and Ubuntu with no Chrome installed

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

* cancensus 0.6.3 (Suggests): checked against 0.1.2, no new problems.
* canpumf 0.7.0 (Suggests): checked against 0.1.2, no new problems.
