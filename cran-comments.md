## Release summary

This is a bug-fix update (0.1.0 -> 0.1.2; 0.1.1 was never submitted to CRAN).

* `nass_set_key(overwrite = TRUE)` no longer erases the rest of a user's
  `.Renviron` when it has no existing `NASS_KEY` line.
* Clear error messages for rate limiting (HTTP 403/429), server errors (5xx)
  and other unexpected responses from the Quick Stats API.
* API requests now use https; outdated URLs in the documentation were updated.

Tests that write files use a temporary directory only. Tests that need an API
key or network access are skipped on CRAN; the others use mocked responses.
Vignettes only evaluate code when an API key is present, so they do not make
network calls on CRAN.

## Test environments

* local Ubuntu 26.04.1 LTS, R 4.6.2

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are no reverse dependencies.
