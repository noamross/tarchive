test_that("the default folder is inside the targets store", {
  local_project()
  object <- local_object()
  cas_upload(object$key, object$file, cas_local())
  expect_true(file.exists(file.path("_targets/cas", object$key)))
})

test_that("a temporary file of targets is moved, not copied", {
  local_project()
  dir.create("_targets/scratch", recursive = TRUE)
  writeLines("x", "_targets/scratch/x")
  key <- hash("_targets/scratch/x")
  cas_upload(key, "_targets/scratch/x", cas_local())
  expect_false(file.exists("_targets/scratch/x"))
  expect_true(cas_exists(key, cas_local()))
})
