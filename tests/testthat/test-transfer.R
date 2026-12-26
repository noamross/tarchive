test_that("requests are sent again after faults that pass", {
  waits <- the$waits
  withr::defer(the$waits <- waits)
  the$waits <- c(0, 0, 0)
  tries <- 0
  request <- function(works_at, class) {
    tries <<- 0
    \() {
      tries <<- tries + 1
      if (tries < works_at) {
        stop(rlang::error_cnd(class, message = "fault"))
      }
      "answer"
    }
  }
  expect_message(
    expect_equal(try_again(request(2, "http_500")), "answer"),
    "fault Trying again in 0 seconds"
  )
  local_mocked_bindings(cli_inform = \(...) NULL, .package = "cli")
  expect_equal(try_again(request(4, "httr2_failure")), "answer")
  expect_equal(tries, 4)
  expect_error(try_again(request(9, "http_500")), "fault")
  expect_equal(tries, 4)
  expect_error(try_again(request(9, "http_403")), "fault")
  expect_equal(tries, 1)
})

test_that("a server that does not answer is given up", {
  skip_if_not_installed("paws.storage")
  port <- httpuv::randomPort()
  silent <- serverSocket(port) # takes connections and never answers
  withr::defer(close(silent))
  withr::local_envvar(
    AWS_ACCESS_KEY_ID = "tester",
    AWS_SECRET_ACCESS_KEY = "not-a-secret"
  )
  waits <- the$waits
  withr::defer(the$waits <- waits)
  the$waits <- 0
  layer <- cas_s3("store", endpoint = paste0("http://127.0.0.1:", port))
  ask <- \() s3_client(layer)$head_object(Bucket = "store", Key = "abc")
  seconds <- system.time(
    expect_error(try_again(ask, seconds = 1), "not answer within 1 second")
  )
  expect_lt(seconds[["elapsed"]], 15)
  expect_no_error(Sys.sleep(1.2)) # the limit does not outlast the request
})
