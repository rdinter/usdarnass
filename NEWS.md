# usdarnass 0.1.2

- `nass_set_key(overwrite = TRUE)` no longer erases the rest of `.Renviron`
  when the file has no existing `NASS_KEY` line; only `NASS_KEY` lines are
  replaced (#8).
- Rate limiting (HTTP 403/429), server errors (5xx) and other unexpected
  responses from Quick Stats now give a clear error, instead of the
  misleading "Parameter entered is not valid" or "argument is of length
  zero" (#8).
- API requests now use https (#8).

# usdarnass 0.1.1

- Arguments can now handle multiple values for an API call.

# usdarnass 0.1.0

- Added a `NEWS.md` file to track changes to the package.
