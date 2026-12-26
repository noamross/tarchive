test_that("everything that the metadata names can be sent, not only the list", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "manual"
    ),
    list(tar_target(one, 1), tar_target(two, 2))
  )
  make()
  unlink("_targets/tarchive", recursive = TRUE)
  suppressMessages(cas_push())
  expect_equal(stored("far"), character())
  suppressMessages(cas_push(all = TRUE))
  expect_equal(stored("far"), keys_of())
})

test_that("text from errors and metadata is never run as code", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root")
  local_project()
  far <- "far{file.create('HACKED')}"
  dir.create(far, mode = "0500")
  withr::defer(Sys.chmod(far, "0700"))
  repository <- rlang::expr(tarchive::tar_cas_layered(
    tarchive::cas_local(),
    tarchive::cas_local(!!far)
  ))
  rlang::inject(pipeline(!!repository, list(tar_target(one, 1))))
  make()
  expect_error(suppressMessages(cas_push()), "far[{]file.create")

  field <- \(text) {
    paste0("cas&download=", jsonlite::base64url_enc(charToRaw(text)), "&x=")
  }
  bad <- "tarchive::cas_download(key, path, list(file.create('HACKED')))"
  expect_null(repository_layers(field(bad)))
  good <- "tarchive::cas_download(key, path, list(list(type = \"local\")))"
  expect_equal(repository_layers(field(good)), list(cas_local()))
  expect_false(file.exists("HACKED"))
})

test_that("several processes send many results, and leave the random numbers alone", {
  local_project()
  keys <- many_waiting()
  set.seed(1)
  before <- .Random.seed
  expect_message(cas_push(), "Sending 25 results")
  expect_equal(.Random.seed, before)
  expect_equal(stored("far"), keys)
  expect_equal(waiting(), character())
  expect_false(mirai::daemons_set("tarchive"))
})

test_that("a fault in one of several processes is named, and the rest is sent", {
  local_project()
  keys <- many_waiting()
  local_mocked_bindings(
    send_file = \(key, file, layer, mark, ...) {
      if (key == "0000000000000007") {
        return("no luck")
      }
      if (key == "0000000000000009") {
        quit("no")
      }
      get("send_file", asNamespace("tarchive"))(key, file, layer, mark, ...)
    }
  )
  expect_error(suppressMessages(cas_push()), "no luck.*has ended")
  expect_equal(sort(waiting()), keys[c(7, 9)])
  expect_length(stored("far"), 23)
})

test_that("a layer that takes nothing is given up after the first file", {
  local_project()
  keys <- many_waiting(5)
  tried <- character()
  fault <- "httr2_failure"
  local_mocked_bindings(
    layer_put = \(layer, key, file) {
      tried <<- c(tried, key)
      if (key != keys[[1]]) rlang::abort("no luck", class = fault)
    }
  )
  expect_error(suppressMessages(cas_push()), "4 results.*no luck")
  expect_equal(tried, keys[1:2])
  expect_equal(sort(waiting()), keys[-1])
  # A fault that does not pass can be one of this file.
  fault <- "http_400"
  tried <- character()
  expect_error(suppressMessages(cas_push()), "4 results.*no luck")
  expect_equal(tried, keys[-1])
})

test_that("a result that has arrived does not wait any longer, also if the copy here is gone", {
  local_project()
  keys <- many_waiting(3)
  dir.create("far")
  file.copy(file.path("near", keys[1:2]), "far")
  unlink(file.path("near", keys[2:3]))
  expect_error(suppressMessages(cas_push()), "1 result.*does not have it")
  expect_equal(waiting(), keys[[3]])
})

test_that("messages of the processes that send reach the user", {
  skip_if_not_installed("processx")
  local_project()
  many_waiting()
  script <- c(
    "tell <- \\(...) message('from process ', Sys.getpid())",
    "assignInNamespace('send_file', tell, 'tarchive')",
    "try(tarchive::cas_push(), silent = TRUE)"
  )
  writeLines(script, "script.R")
  run <- processx::run(file.path(R.home("bin"), "Rscript"), "script.R")
  expect_match(run$stderr, "from process")
})

test_that("nobody waits for processes that have all ended", {
  local_project()
  keys <- many_waiting()
  local_mocked_bindings(send_file = \(...) quit("no"))
  expect_error(suppressMessages(cas_push()), "25 results.*has ended")
  expect_equal(sort(waiting()), keys)
})

test_that("messages say what waits, and why", {
  local_project()
  dir.create("near")
  layers <- list(cas_local("near"), cas_local("far"), cas_local("drive/far"))
  writeBin(charToRaw("content\n"), "near/0123456789abcdef") # 8 B, on Windows too
  queue_add("_targets", layers, 2:3, "0123456789abcdef")
  expect_snapshot(cas_push(), error = TRUE)
  expect_snapshot(cas_push(), error = TRUE)
  dir.create("drive")
  expect_snapshot(cas_push())
  expect_no_message(cas_push())
})

test_that("a target without a result does not count as one", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(tarchive::cas_local("near")),
    list(tar_target(x, 1), tar_target(y, stop("no"))),
    error = "null"
  )
  suppressWarnings(make())
  status <- cas_status()
  expect_equal(status$results, 1)
  expect_equal(status$stored, 1)
})
