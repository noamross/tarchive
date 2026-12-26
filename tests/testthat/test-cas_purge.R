test_that("a layer lists its results, the oldest first, and nothing else", {
  cache <- local_layer()
  all <- cas_list(cache$layer)
  expect_equal(all$key, cache$keys)
  expect_equal(all$size, c(100, 200, 300, 400))
  expect_s3_class(all$time, "POSIXct")
  expect_equal(nrow(cas_list(cas_local(tempfile()))), 0)
})

test_that("nothing is deleted without `dry_run = FALSE`", {
  cache <- local_layer()
  expect_message(
    would <- cas_purge(cache$layer, keep = NULL),
    "Would delete 4 results"
  )
  expect_equal(would$key, cache$keys)
  expect_length(cas_list(cache$layer)$key, 4)
  gone <- purge(cache$layer, keep = NULL, dry_run = FALSE)
  expect_equal(gone$key, cache$keys)
  expect_equal(list.files(cache$folder), "README.md")
})

test_that("results are deleted by age, size and key", {
  cache <- local_layer()
  key <- \(...) purge(cache$layer, ..., keep = NULL)$key
  expect_equal(key(max_days = 2), cache$keys[1:2])
  expect_equal(key(max_days = 100), character())
  # 1000 bytes in total: the oldest go until the rest is small enough
  expect_equal(key(max_size = 1000), character())
  expect_equal(key(max_size = 999), cache$keys[1])
  expect_equal(key(max_size = 700), cache$keys[1:2])
  expect_equal(key(max_size = 0), cache$keys)
  expect_equal(key(max_n = 4), character())
  expect_equal(key(max_n = 1), cache$keys[1:3])
  expect_equal(key(keys = cache$keys[c(2, 4)]), cache$keys[c(2, 4)])
  # Every limit counts.
  expect_equal(key(max_days = 2, max_size = 900), cache$keys[1:2])
  expect_equal(key(max_days = 2, max_size = 400), cache$keys[1:3])
  expect_equal(key(max_days = 2, max_n = 0), cache$keys)
  expect_error(key(max_days = "2"), "max_days")
  expect_error(key(max_size = -1), "max_size")
  expect_error(cas_local(max_n = NA), "max_n")
})

test_that("the limits of a layer count if you name no others", {
  cache <- local_layer()
  layer <- cas_local(cache$folder, max_n = 3)
  expect_equal(purge(layer, keep = NULL)$key, cache$keys[1])
  expect_equal(purge(layer, max_n = 2, keep = NULL)$key, cache$keys[1:2])
})

test_that("a layer with limits loses its oldest results at the end of a run", {
  local_project()
  run <- function(value, near, far) {
    rlang::inject(pipeline(
      tarchive::tar_cas_layered(
        tarchive::cas_local(max_n = !!near),
        tarchive::cas_local("far", max_n = !!far)
      ),
      list(tar_target(one, !!value), tar_target(two, one + 1))
    ))
    make()
  }
  for (value in c(10, 20, 30, 40)) {
    run(value, near = 3, far = 5)
  }
  expect_length(stored("_targets/cas"), 3)
  expect_length(stored("far"), 5)
  expect_true(all(keys_of() %in% stored("_targets/cas")))
  # Other limits build nothing again, and a run that builds nothing deletes nothing.
  run(40, near = 1, far = 1)
  expect_equal(unique(progress()), "skipped")
  expect_length(stored("_targets/cas"), 3)
  # What the pipeline uses stays, even if it is more than the limit.
  run(50, near = 1, far = 1)
  expect_equal(stored("_targets/cas"), keys_of())
  expect_equal(stored("far"), keys_of())
})

test_that("results that a pipeline finds up to date count as used", {
  cache <- local_layer()
  expect_true(all(cas_exists(cache$keys[1:2], cache$layer)))
  expect_equal(purge(cache$layer, max_n = 2, keep = NULL)$key, cache$keys[3:4])
})

test_that("reading a result or storing it again counts as use", {
  cache <- local_layer()
  cas_download_unchecked <- \(key) layer_get(cache$layer, key, tempfile())
  expect_true(cas_download_unchecked(cache$keys[[1]]))
  expect_equal(purge(cache$layer, max_days = 2, keep = NULL)$key, cache$keys[2])
  cas_upload(
    cache$keys[[2]],
    file.path(cache$folder, cache$keys[[2]]),
    cache$layer
  )
  expect_length(purge(cache$layer, max_days = 2, keep = NULL)$key, 0)
})

test_that("what a pipeline uses or still has to send stays", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "manual"
    ),
    list(tar_target(one, 1), tar_target(two, one + 1))
  )
  make()
  before <- keys_of()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "manual"
    ),
    list(tar_target(one, 10), tar_target(two, one + 1))
  )
  make()
  near <- cas_local("_targets/cas")
  expect_length(cas_list(near)$key, 4)
  # The first two results are no longer in the metadata, but they were not sent yet.
  expect_length(purge(near)$key, 0)
  suppressMessages(cas_push())
  expect_setequal(purge(near)$key, before)
  purge(near, dry_run = FALSE)
  expect_setequal(cas_list(near)$key, keys_of())
  make()
  expect_equal(unique(progress()), "skipped")
})

test_that("without the metadata of a pipeline nothing is deleted by mistake", {
  local_project()
  cache <- local_layer()
  expect_error(cas_purge(cache$layer), "keep")
  expect_error(cas_purge(cache$layer, keep = "elsewhere"), "elsewhere")
  expect_error(cas_purge(cache$layer, keep = character()), "no targets store")
  # Only the first line, as after a run that was cut off at its start
  pipeline(tarchive::tar_cas_layered(tarchive::cas_local()), tar_target(x, 1))
  make()
  meta <- "_targets/meta/meta"
  writeLines(readLines(meta)[[1]], meta)
  expect_error(cas_purge(cache$layer), "keep")
})

test_that("messages say what would be deleted", {
  local_project()
  withr::local_envvar(GITHUB_ACTIONS = NA, ACTIONS_RESULTS_URL = NA)
  dir.create("cas")
  for (key in sprintf("%016x", 1:3)) {
    writeBin(raw(1000), file.path("cas", key))
  }
  layer <- cas_local("cas")
  expect_snapshot(cas_purge(layer), error = TRUE)
  expect_snapshot(cas_purge(layer, keep = NULL))
  expect_snapshot(cas_purge(
    layer,
    keep = NULL,
    max_size = 1500,
    dry_run = FALSE
  ))
  expect_snapshot(cas_list(cas_actions_cache()), error = TRUE)
})
