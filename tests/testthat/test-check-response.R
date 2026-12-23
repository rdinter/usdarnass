# Mocked HTTP responses: no network or real API key needed

fake_response <- function(status, body = "<html>Forbidden</html>",
                          type = "text/html") {
  structure(list(url = "https://quickstats.nass.usda.gov/api/",
                 status_code = status,
                 headers = structure(list(`content-type` = type),
                                     class = c("insensitive", "list")),
                 content = charToRaw(body)),
            class = "response")
}

test_that("rate limiting and server errors give clear errors", {
  expect_error(usdarnass:::check_response(fake_response(403)),
               "HTTP 403.*rate limiting")
  expect_error(usdarnass:::check_response(fake_response(429)),
               "HTTP 429.*rate limiting")
  expect_error(usdarnass:::check_response(fake_response(503)),
               "HTTP 503")
  expect_error(usdarnass:::check_response(fake_response(418)),
               "Unexpected response.*HTTP 418")
})

test_that("nass_count and nass_data report a 403 instead of misleading errors", {
  old_key <- Sys.getenv("NASS_KEY", unset = NA)
  on.exit(if (is.na(old_key)) Sys.unsetenv("NASS_KEY") else
    Sys.setenv(NASS_KEY = old_key))
  Sys.setenv(NASS_KEY = "fake-key")

  local_mocked_bindings(GET = function(...) fake_response(403),
                        .package = "httr")
  expect_error(nass_count(year = 2012), "HTTP 403.*rate limiting")
  expect_error(nass_data(year = 2012), "HTTP 403.*rate limiting")
})

test_that("a 200 JSON count still parses", {
  old_key <- Sys.getenv("NASS_KEY", unset = NA)
  on.exit(if (is.na(old_key)) Sys.unsetenv("NASS_KEY") else
    Sys.setenv(NASS_KEY = old_key))
  Sys.setenv(NASS_KEY = "fake-key")

  local_mocked_bindings(
    GET = function(...) fake_response(200, '{"count":123}', "application/json"),
    .package = "httr")
  expect_equal(nass_count(year = 2012), 123)
})
