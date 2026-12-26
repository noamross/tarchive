test_that("files go into a release and come back", {
  github <- local_github()
  layer <- cas_release("me/project")
  object <- local_object()
  expect_equal(layer_has(layer, c("abc", object$key)), c(FALSE, FALSE))
  cas_upload(object$key, object$file, layer)
  expect_equal(layer_has(layer, c("abc", object$key)), c(FALSE, TRUE))
  copy <- withr::local_tempfile()
  cas_download(object$key, copy, layer)
  expect_equal(readLines(copy), "content")
  expect_false(layer_get(layer, "abc", copy))
  release <- release_find(layer)
  expect_equal(release$tag_name, "targets-cas")
  expect_true(release$prerelease)
  expect_equal(release$make_latest, "false")
  expect_no_match(github$log(), "releases/assets/") # the public address was enough
})

test_that("a private repository works through the interface for programs", {
  github <- local_github(private = TRUE)
  layer <- cas_release("me/project", tag = "other")
  object <- local_object()
  cas_upload(object$key, object$file, layer)
  forget()
  copy <- withr::local_tempfile()
  cas_download(object$key, copy, layer)
  expect_equal(readLines(copy), "content")
  expect_match(
    github$log(),
    "GET /repos/me/project/releases/assets/",
    all = FALSE
  )
})

test_that("content that is there, and an upload that was cut off, are no obstacles", {
  local_github()
  layer <- cas_release("me/project")
  object <- local_object()
  cas_upload(object$key, object$file, layer)
  expect_no_error(cas_upload(object$key, object$file, layer))
  broken <- local_object("cut off")
  layer_put(layer, "0123456789abcdef", broken$file)
  expect_false(layer_has(layer, "0123456789abcdef"))
  expect_equal(nrow(release_list(layer)), 2)
  layer_put(layer, "0123456789abcdef", object$file)
  expect_true(layer_has(layer, "0123456789abcdef"))
  expect_equal(nrow(release_list(layer)), 2)
})

test_that("several processes make one release, and long lists of files are complete", {
  github <- local_github()
  local_project()
  keys <- sprintf("%016x", 1:120)
  dir.create("near")
  for (key in keys) {
    writeLines(key, file.path("near", key))
  }
  layer <- cas_release("me/project")
  queue_add("_targets", list(cas_local("near"), layer), 2, keys)
  suppressMessages(cas_push())
  expect_equal(waiting(), character())
  expect_equal(layer_has(layer, c(keys, "abc")), c(rep(TRUE, 120), FALSE))
  all <- cas_list(layer)
  expect_setequal(all$key, keys)
  expect_lt(abs(as.numeric(Sys.time() - all$time[[1]], units = "mins")), 5)
  gone <- suppressMessages(
    cas_purge(layer, keys = keys[1:3], keep = NULL, dry_run = FALSE)
  )
  expect_setequal(gone$key, keys[1:3])
  expect_setequal(cas_list(layer)$key, keys[-(1:3)])
})

test_that("without a token a public release can only be read, a private one not", {
  local_github()
  object <- local_object()
  layer <- cas_release("me/project")
  cas_upload(object$key, object$file, layer)
  local_mocked_bindings(gh_token = \(...) "", .package = "gh")
  forget()
  expect_message(found <- cas_exists(object$key, layer), "can only be read")
  expect_true(found)
  local_github(private = TRUE)
  expect_message(cas_exists(object$key, layer), "Going on without the release")
})

test_that("a pipeline shares its results through a release", {
  local_github()
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_release("me/project")
    ),
    list(tar_target(one, 1), tar_target(two, one + 1))
  )
  make()
  expect_setequal(cas_list(cas_release("me/project"))$key, keys_of())
  unlink("_targets/cas", recursive = TRUE)
  make()
  expect_equal(unique(progress()), "skipped")
  expect_equal(targets::tar_read(two), 2)
  text <- paste(readLines("_targets/meta/meta"), collapse = "")
  expect_no_match(text, "ghp_")
})
