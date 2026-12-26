test_that("files go into the cache and come back", {
  local_actions_cache()
  layer <- cas_actions_cache()
  small <- local_object()
  expect_equal(layer_has(layer, c("abc", small$key)), c(FALSE, FALSE))
  cas_upload(small$key, small$file, layer)
  expect_equal(layer_has(layer, c("abc", small$key)), c(FALSE, TRUE))
  copy <- withr::local_tempfile()
  cas_download(small$key, copy, layer)
  expect_equal(readLines(copy), "content")
  expect_false(layer_get(layer, "abc", copy))
})

test_that("a large file goes in parts", {
  local_actions_cache()
  layer <- cas_actions_cache()
  large <- withr::local_tempfile()
  writeBin(rep(as.raw(0:255), length.out = 2e7 + 1), large)
  cas_upload(hash(large), large, layer)
  copy <- withr::local_tempfile()
  cas_download(hash(large), copy, layer)
  expect_equal(hash(copy), hash(large))
})

test_that("content that is there, and an upload that was cut off, are no obstacles", {
  local_actions_cache()
  layer <- cas_actions_cache()
  object <- local_object("same")
  cas_upload(object$key, object$file, layer)
  expect_no_error(cas_upload(object$key, object$file, layer))
  cut <- local_object("second try")
  actions_cache_ask("CreateCacheEntry", cut$key)
  expect_false(layer_has(layer, cut$key))
  cas_upload(cut$key, cut$file, layer)
  expect_true(layer_has(layer, cut$key))
  copy <- withr::local_tempfile()
  cas_download(cut$key, copy, layer)
  expect_equal(readLines(copy), "second try")
})

test_that("outside GitHub Actions the layer is left out, and faults are named", {
  local_project()
  withr::local_envvar(
    ACTIONS_RESULTS_URL = NA,
    ACTIONS_RUNTIME_TOKEN = NA,
    GITHUB_ACTIONS = NA
  )
  forget()
  layers <- list(cas_local(), cas_actions_cache())
  expect_message(cas_exists("abc", layers), "only in GitHub Actions")
  withr::local_envvar(GITHUB_ACTIONS = "true")
  forget()
  expect_message(cas_exists("abc", layers), "this step has no access")
  local_actions_cache()
  withr::local_envvar(ACTIONS_RUNTIME_TOKEN = "wrong")
  expect_error(cas_exists("abc", layers), "401")
  expect_error(cas_purge(cas_actions_cache(), keep = NULL), "gh cache delete")
})

test_that("a pipeline on workers without a shared folder uses only the cache", {
  skip_if_not_installed("crew")
  local_actions_cache()
  local_project()
  pipeline(
    tarchive::tar_cas_layered(tarchive::cas_actions_cache()),
    list(
      tar_target(x, 1:4),
      tar_target(y, x * 10, pattern = map(x)),
      tar_target(z, sum(y))
    ),
    storage = "worker",
    retrieval = "worker",
    controller = crew::crew_controller_local(workers = 2, seconds_idle = 5)
  )
  make()
  expect_equal(targets::tar_read(z), 100)
  expect_length(list.files("_targets/objects"), 0)
  expect_false(dir.exists("_targets/cas"))
  make()
  expect_equal(unique(progress()), "skipped")
})
