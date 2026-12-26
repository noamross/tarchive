test_that("files go into a bucket and come back", {
  s3 <- local_s3()
  local_project()
  layer <- cas_s3("store", prefix = "/some/folder/", endpoint = s3$endpoint)
  objects <- lapply(1:12, \(i) {
    local_object(paste("content", i), env = parent.frame(2))
  })
  keys <- vapply(objects, `[[`, "", "key")
  files <- vapply(objects, `[[`, "", "file")
  expect_equal(layer_has(layer, keys), rep(FALSE, 12))
  for (i in 1:12) {
    layer_put(layer, keys[[i]], files[[i]])
  }
  expect_equal(layer_has(layer, c("abc", keys)), c(FALSE, rep(TRUE, 12)))
  expect_setequal(list.files(file.path(s3$folder, "some/folder")), keys)
  cas_download(keys[[3]], "copy", layer)
  expect_equal(readLines("copy"), "content 3")
  expect_false(layer_get(layer, "abc", "nothing"))
})

test_that("many results are looked up, listed and deleted", {
  s3 <- local_s3()
  local_project()
  layer <- cas_s3("store", prefix = "a", endpoint = s3$endpoint)
  keys <- sprintf("%016x", 1:1200)
  dir.create(file.path(s3$folder, "a", "other"), recursive = TRUE)
  for (key in keys) {
    writeLines(key, file.path(s3$folder, "a", key))
  }
  writeLines("text", file.path(s3$folder, "a", "README.md"))
  writeLines("text", file.path(s3$folder, "a", "other", keys[[1]]))
  expect_equal(layer_has(layer, c("abc", keys)), c(FALSE, rep(TRUE, 1200)))
  all <- cas_list(layer)
  expect_setequal(all$key, keys)
  expect_equal(unique(all$size), 17)
  expect_lt(abs(as.numeric(Sys.time() - all$time[[1]], units = "mins")), 5)
  suppressMessages(cas_purge(layer, keep = NULL, dry_run = FALSE))
  expect_equal(nrow(cas_list(layer)), 0)
  expect_setequal(
    list.files(file.path(s3$folder, "a")),
    c("README.md", "other")
  )
})

test_that("a compressed file arrives as it is", {
  s3 <- local_s3()
  local_project()
  saveRDS(1:1e5, "x.rds")
  layer <- cas_s3("store", endpoint = s3$endpoint)
  cas_upload(hash("x.rds"), "x.rds", layer)
  cas_download(hash("x.rds"), "copy", layer)
  expect_equal(hash("copy"), hash("x.rds"))
})

test_that("a large file goes in parts", {
  s3 <- local_s3()
  local_project()
  layer <- cas_s3("store", endpoint = s3$endpoint)
  writeBin(rep(as.raw(0:255), length.out = 70e6), "large")
  key <- hash("large")
  cas_upload(key, "large", layer)
  object <- s3_client(layer)$head_object(Bucket = "store", Key = key)
  expect_match(object$ETag, "-3") # the number of parts
  cas_download(key, "copy", layer)
  expect_equal(hash("copy"), key)
})

test_that("a large file that cannot be finished leaves nothing behind", {
  s3 <- local_s3()
  local_project()
  layer <- cas_s3("store", endpoint = s3$endpoint)
  writeBin(raw(70e6), "large")
  s3_client(layer)
  the$clients[[layer_id(layer)]]$upload_part <- \(...) stop("the line is dead")
  expect_error(layer_put(layer, "abc", "large"), "the line is dead")
  left <- s3_client(layer)$list_multipart_uploads("store")
  expect_length(left$Uploads, 0)
})

test_that("faults are named", {
  s3 <- local_s3()
  local_project()
  object <- local_object()
  wrong <- cas_s3("no-such-bucket", endpoint = s3$endpoint)
  expect_error(
    layer_put(wrong, object$key, object$file),
    "bucket",
    ignore.case = TRUE
  )
  expect_error(cas_exists(sprintf("%016x", 1:50), wrong), "no-such-bucket")
  expect_error(cas_exists("abc", wrong), "no-such-bucket")
  withr::local_envvar(AWS_SECRET_ACCESS_KEY = "wrong")
  forget()
  layer <- cas_s3("store", endpoint = s3$endpoint)
  expect_error(cas_exists("abc", layer), "403")
  expect_error(cas_upload(object$key, object$file, layer), "403")
})

test_that("credentials that do not work stop the pipeline", {
  skip_if_not_installed("paws.storage")
  local_project()
  local_mocked_bindings(
    s3_client = \(layer) {
      list(generate_presigned_url = \(...) stop("The login has expired."))
    }
  )
  forget()
  layers <- list(cas_local(), cas_s3("store"))
  expect_error(cas_exists("abc", layers), "TARCHIVE_OFFLINE.*login has expired")
  # A result that is made is safe in the first folder.
  dir.create("_targets/meta", recursive = TRUE)
  object <- local_object()
  expect_warning(cas_upload(object$key, object$file, layers), "has expired")
  expect_true(file.exists(file.path("_targets/cas", object$key)))
  expect_equal(waiting(), object$key)
})

test_that("without credentials the layer is left out, and this is said once", {
  local_project()
  withr::local_envvar(
    AWS_ACCESS_KEY_ID = NA,
    AWS_SECRET_ACCESS_KEY = NA,
    AWS_SESSION_TOKEN = NA,
    AWS_PROFILE = NA,
    AWS_SHARED_CREDENTIALS_FILE = "none",
    AWS_CONFIG_FILE = "none",
    HOME = getwd(),
    AWS_EC2_METADATA_DISABLED = "true"
  )
  forget()
  skip_if_not_installed("paws.storage")
  layers <- list(cas_local(), cas_s3("store", endpoint = "http://127.0.0.1:9"))
  expect_message(cas_exists("abc", layers), "Going on without s3://store")
  expect_no_message(cas_exists("abc", layers))
})

test_that("a pipeline shares its results through a bucket", {
  s3 <- local_s3()
  local_project()
  repository <- rlang::expr(tarchive::tar_cas_layered(
    tarchive::cas_local(),
    tarchive::cas_s3("store", endpoint = !!s3$endpoint)
  ))
  rlang::inject(pipeline(
    !!repository,
    list(tar_target(one, 1), tar_target(two, one + 1))
  ))
  make()
  expect_setequal(list.files(s3$folder), keys_of())
  text <- readLines("_targets/meta/meta")
  expect_no_match(paste(text, collapse = ""), "not-a-secret")
  unlink("_targets/cas", recursive = TRUE)
  make()
  expect_equal(unique(progress()), "skipped")
  expect_equal(targets::tar_read(two), 2)
})

test_that("corrected credentials count at once", {
  s3 <- local_s3()
  local_project()
  forget()
  layers <- list(cas_local("near"), cas_s3("store", endpoint = s3$endpoint))
  object <- local_object()
  dir.create("near")
  file.copy(object$file, file.path("near", object$key))
  queue_add("_targets", layers, 2, object$key)
  withr::with_envvar(c(AWS_SECRET_ACCESS_KEY = "mistyped"), {
    expect_error(suppressMessages(cas_push()), "could not be sent")
  })
  suppressMessages(cas_push())
  expect_equal(stored(s3$folder), object$key)
})
