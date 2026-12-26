# New attempts after faults that pass: no connection, too many requests, a fault of the server.
# For {paws} and {gh}: paws.common 0.9.0 waits for a new attempt but does not send it, and {gh}
# gives up without a connection.
try_again <- function(request, seconds = 60) {
  started <- clock()
  for (wait in the$waits) {
    result <- tryCatch(
      with_limit(request, seconds),
      error = \(e) if (inherits(e, passing_faults)) e else stop(e)
    )
    if (!inherits(result, passing_faults)) {
      return(result)
    }
    if (clock() - started > 300) {
      stop(result)
    }
    fault <- conditionMessage(result)
    cli::cli_inform("{fault} Trying again in {wait} second{?s}.")
    Sys.sleep(wait)
  }
  with_limit(request, seconds)
}

# {paws} and {gh} wait very long for a server that does not answer. R's own time limit ends a
# request as if somebody had pressed Ctrl-C.
with_limit <- function(request, seconds) {
  started <- clock()
  on.exit(setTimeLimit())
  setTimeLimit(elapsed = seconds)
  tryCatch(request(), interrupt = \(e) {
    setTimeLimit()
    if (clock() - started < seconds) {
      rlang::interrupt()
    }
    rlang::abort(
      paste("The server did not answer within", seconds, "seconds."),
      class = "tarchive_no_answer"
    )
  })
}

# How long the upload of a file may take: at least 50 kB per second
upload_limit <- function(file) round(60 + file.size(file) / 50e3)

passing_faults <- c(
  "tarchive_no_answer",
  "httr2_failure",
  "http_408",
  "http_429",
  "http_500", # {paws}: all from 500 to 599
  paste0("http_error_", c(500, 502, 503, 504)), # {gh}
  paste0("httr2_http_", c(408, 429, 500, 502, 503, 504)) # after all attempts of http_request()
)

# Requests that no package makes: the cache of GitHub Actions, and files with a public address.
http_request <- function(url) {
  httr2::request(url) |>
    httr2::req_retry(
      max_tries = 5,
      retry_on_failure = TRUE,
      is_transient = \(response) {
        httr2::resp_status(response) %in% c(408, 429, 500, 502, 503, 504)
      }
    ) |>
    httr2::req_options(
      connecttimeout = 15,
      low_speed_limit = 1000,
      low_speed_time = 60
    )
}

# Returns a response or an error for each request
perform <- function(requests, at_once = 8) {
  httr2::req_perform_parallel(
    requests,
    on_error = "continue",
    progress = FALSE,
    max_active = at_once
  )
}

# Returns FALSE if there is no such file
download <- function(url, file) {
  response <- http_request(url) |>
    httr2::req_error(is_error = \(response) {
      !httr2::resp_status(response) %in% c(200, 404)
    }) |>
    httr2::req_perform(path = file)
  found <- httr2::resp_status(response) == 200
  if (!found) {
    unlink(file)
  }
  found
}

# Send a file in parts. `request` makes a request from the number and the bytes of a part.
# Only the parts that are on their way are in memory.
put_parts <- function(file, part_size, request, at_once = 8) {
  content <- file(file, "rb")
  on.exit(close(content))
  numbers <- seq_len(ceiling(file.size(file) / part_size))
  waves <- split(numbers, ceiling(numbers / at_once))
  responses <- lapply(waves, \(wave) {
    requests <- lapply(wave, \(number) {
      request(number, readBin(content, "raw", part_size))
    })
    responses <- perform(requests, at_once)
    failed <- Filter(\(x) inherits(x, "error"), responses)
    if (length(failed) > 0) {
      stop(failed[[1]])
    }
    responses
  })
  unlist(responses, recursive = FALSE, use.names = FALSE)
}
