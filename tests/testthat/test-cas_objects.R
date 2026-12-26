test_that("a file goes in and comes out unchanged", {
  local_project()
  object <- local_object(c("a", "b"))
  cas_upload(object$key, object$file, cas_local("near"))
  expect_true(file.exists(object$file))
  expect_equal(
    cas_exists(c("no", object$key), cas_local("near")),
    c(FALSE, TRUE)
  )
  cas_download(object$key, "copy", cas_local("near"))
  expect_equal(readLines("copy"), c("a", "b"))
  expect_no_error(cas_upload(object$key, object$file, cas_local("near")))
  expect_equal(list.files("near", all.files = TRUE, no.. = TRUE), object$key)
})

test_that("folders and strange keys are refused", {
  local_project()
  object <- local_object()
  expect_error(cas_upload("abc", tempdir(), cas_local()), "folder")
  expect_error(cas_upload("../abc", object$file, cas_local()), "key")
  expect_error(cas_download("a/b", "copy", cas_local()), "key")
})

test_that("results come from the next layer, and the nearest keeps a copy", {
  local_project()
  object <- local_object("from afar")
  cas_upload(object$key, object$file, cas_local("far"))
  layers <- list(cas_local("near"), cas_local("middle"), cas_local("far"))
  expect_true(cas_exists(object$key, layers))
  expect_equal(stored("near"), character())
  cas_download(object$key, "copy", layers)
  expect_equal(readLines("copy"), "from afar")
  expect_equal(stored("near"), object$key)
  expect_equal(waiting(), object$key) # for the layer in the middle
})

test_that("a damaged file is not used", {
  local_project()
  object <- local_object("good")
  dir.create("far1")
  writeLines("damaged", file.path("far1", object$key))
  layers <- list(cas_local("near"), cas_local("far1"), cas_local("far2"))
  # The message names the code that deletes the file.
  advice <- expect_error(cas_download(object$key, "copy", layers), "far1")
  expect_equal(stored("near"), character())
  cas_upload(object$key, object$file, cas_local("far2"))
  expect_warning(cas_download(object$key, "copy", layers), "far1")
  expect_equal(readLines("copy"), "good")
  code <- regmatches(
    conditionMessage(advice),
    regexpr("(?<=`)[^`]+", conditionMessage(advice), perl = TRUE)
  )
  suppressMessages(eval(str2lang(code)))
  expect_equal(stored("far1"), character())
  expect_equal(
    delete_call(cas_actions_cache(), "abc"),
    "gh cache delete tarchive-abc"
  )
})

test_that("a result that no layer can take is an error", {
  local_project()
  object <- local_object()
  withr::local_envvar(GITHUB_ACTIONS = NA, ACTIONS_RESULTS_URL = NA)
  forget()
  expect_error(
    suppressMessages(cas_upload(object$key, object$file, cas_actions_cache())),
    "only in GitHub Actions"
  )
  layers <- list(cas_actions_cache(), cas_local("far"))
  suppressMessages(cas_upload(object$key, object$file, layers))
  expect_equal(stored("far"), object$key)
  withr::local_envvar(TARCHIVE_OFFLINE = "true")
  expect_error(
    cas_upload(object$key, object$file, layers),
    "TARCHIVE_OFFLINE"
  )
})

test_that("a missing result is an error that says what to do", {
  local_project()
  dir.create("_targets/meta", recursive = TRUE)
  expect_error(
    cas_download("abc", "copy", cas_local()),
    "Run the pipeline again"
  )
})

test_that("a worker elsewhere says why a result can be missing", {
  local_project()
  expect_error(
    cas_download("abc", "copy", list(cas_local(), cas_local("far"))),
    'upload = "now"',
    fixed = TRUE
  )
})

test_that("a layer that does not answer stops, unless you work offline", {
  local_project()
  layers <- list(cas_local("near"), cas_local("far"))
  local_mocked_bindings(
    layer_has = \(layer, keys) {
      if (layer$path == "far") {
        stop("no route to host")
      }
      rep(FALSE, length(keys))
    }
  )
  expect_error(cas_exists("abc", layers), "TARCHIVE_OFFLINE")
  withr::local_envvar(TARCHIVE_OFFLINE = "true")
  expect_false(cas_exists("abc", layers))
})

test_that("later layers are asked only for what is missing", {
  local_project()
  object <- local_object()
  cas_upload(object$key, object$file, cas_local("near"))
  asked <- character()
  has <- layer_has
  local_mocked_bindings(
    layer_has = \(layer, keys) {
      if (layer$path == "far") {
        asked <<- c(asked, keys)
      }
      has(layer, keys)
    }
  )
  layers <- list(cas_local("near"), cas_local("far"))
  cas_exists(object$key, layers)
  expect_equal(asked, character())
  expect_equal(
    cas_exists(c(NA, object$key, "abc", ""), layers),
    c(FALSE, TRUE, FALSE, FALSE)
  )
  expect_equal(asked, "abc")
})

test_that("without a connection a pipeline goes on with what it has, also with branches", {
  skip_if_not_installed("paws.storage")
  local_project()
  withr::local_envvar(
    AWS_ACCESS_KEY_ID = "tester",
    AWS_SECRET_ACCESS_KEY = "not-a-secret"
  )
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_s3("store", endpoint = "http://127.0.0.1:9"),
      upload = "manual"
    ),
    list(tar_target(x, 1:3), tar_target(y, x * 10, pattern = map(x)))
  )
  make()
  make()
  expect_equal(unique(progress()), "skipped")
})

test_that("a worker without a pipeline beside it does not lose a result", {
  local_project()
  object <- local_object()
  withr::local_envvar(GITHUB_ACTIONS = "true", ACTIONS_RESULTS_URL = NA)
  forget()
  upload <- \(...) {
    suppressMessages(
      cas_upload(object$key, object$file, list(cas_local(), ...))
    )
  }
  nowhere <- cas_local("lost/drive")
  expect_error(upload(nowhere), "lost/drive")
  expect_error(upload(nowhere, cas_actions_cache()), "Actions cache")
  expect_warning(upload(nowhere, cas_local("far")), "lost/drive")
  expect_equal(stored("far"), object$key)
  # With metadata there is a pipeline that reads the list at its end.
  dir.create("_targets/meta")
  expect_warning(upload(nowhere), "tries again")
})

test_that("messages say what to do", {
  local_project()
  dir.create("_targets/meta", recursive = TRUE)
  layers <- list(
    cas_local("near"),
    cas_local("far"),
    cas_local("no/such/drive")
  )
  dir.create("far")
  writeLines("damaged", "far/0123456789abcdef")
  expect_snapshot(cas_download("abc", "copy", layers), error = TRUE)
  expect_snapshot(
    cas_download("0123456789abcdef", "copy", layers),
    error = TRUE
  )
  expect_snapshot(cas_upload("abc", "far", layers), error = TRUE)
})
