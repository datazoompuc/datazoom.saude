test_that("sipni_2024_fetch_retry() retries transient failures and gives up cleanly", {
  root <- tryCatch(rprojroot::find_package_root_file(), error = function(e) "")
  resolver_script <- file.path(root, "actions", "scrapers", "resolve_sipni_2024.R")
  skip_if_not(file.exists(resolver_script), "resolve_sipni_2024.R not present")

  source(resolver_script, local = TRUE)

  # Fake fetch that replays a scripted sequence of outcomes
  scripted <- function(outcomes) {
    calls <- 0L
    list(
      fetch = function(url, handle) {
        calls <<- calls + 1L
        out <- outcomes[[calls]]
        if (is.character(out)) stop(out)
        list(status_code = out, url = url)
      },
      calls = function() calls
    )
  }
  waits <- numeric(0)
  sleep <- function(s) waits <<- c(waits, s)

  # 403 then success: one retry, returns the good response
  s <- scripted(list(403L, 200L))
  res <- suppressMessages(sipni_2024_fetch_retry("u", NULL, wait = 10, fetch = s$fetch, sleep = sleep))
  expect_equal(res$status_code, 200L)
  expect_equal(s$calls(), 2L)
  expect_equal(waits, 10)

  # curl error then 503 then success: errors and 5xx are both retried
  waits <- numeric(0)
  s <- scripted(list("timeout", 503L, 200L))
  res <- suppressMessages(sipni_2024_fetch_retry("u", NULL, wait = 10, fetch = s$fetch, sleep = sleep))
  expect_equal(res$status_code, 200L)
  expect_equal(waits, c(10, 20))

  # Persistent 403: stops after `attempts`, returns the last response, no trailing sleep
  waits <- numeric(0)
  s <- scripted(list(403L, 403L, 403L))
  res <- suppressMessages(sipni_2024_fetch_retry("u", NULL, attempts = 3L, fetch = s$fetch, sleep = sleep))
  expect_equal(res$status_code, 403L)
  expect_equal(s$calls(), 3L)
  expect_length(waits, 2)

  # Persistent curl error: returns the error condition for the caller to report
  s <- scripted(list("boom", "boom"))
  res <- suppressMessages(sipni_2024_fetch_retry("u", NULL, attempts = 2L, fetch = s$fetch, sleep = sleep))
  expect_s3_class(res, "error")

  # 404 is deterministic: not retried
  s <- scripted(list(404L, 200L))
  res <- sipni_2024_fetch_retry("u", NULL, fetch = s$fetch, sleep = sleep)
  expect_equal(res$status_code, 404L)
  expect_equal(s$calls(), 1L)
})
