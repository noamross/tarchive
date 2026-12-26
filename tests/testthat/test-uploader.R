test_that("results are sent at the end of the pipeline", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far")
    ),
    {
      list(
        tar_target(one, 1),
        tar_target(two, one + 1),
        tar_target(seen, length(list.files("far")))
      )
    }
  )
  make()
  expect_equal(targets::tar_read(seen), 0)
  expect_equal(stored("far"), keys_of())
  expect_equal(waiting(), character())
  make()
  expect_equal(unique(progress()), "skipped")
})

test_that("a failed target does not keep the others from being sent", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far")
    ),
    {
      list(tar_target(one, 1), tar_target(two, stop("on purpose", one)))
    }
  )
  expect_error(make(), "on purpose")
  expect_length(stored("far"), 1)
})

test_that("results wait until you send them", {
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
  expect_equal(stored("far"), character())
  expect_equal(sort(waiting()), keys_of())
  status <- cas_status()
  expect_equal(status$results, c(2, 2))
  expect_equal(status$stored, c(2, 0))
  expect_equal(status$waiting, c(0, 2))
  suppressMessages(cas_push())
  expect_equal(stored("far"), keys_of())
  expect_equal(waiting(), character())
  expect_equal(cas_status()$stored, c(2, 2))
})

test_that("results are sent inside each target", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "now"
    ),
    list(
      tar_target(one, 1),
      tar_target(seen, {
        one
        length(list.files("far"))
      })
    )
  )
  make()
  expect_equal(targets::tar_read(seen), 1)
  expect_equal(stored("far"), keys_of())
})

test_that("a second process sends results while the pipeline works", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "background"
    ),
    list(
      tar_target(one, 1),
      tar_target(seen, {
        one
        for (i in 1:200) {
          if (length(list.files("far")) == 0) Sys.sleep(0.05)
        }
        length(list.files("far"))
      }),
      tar_target(last, seen + 1)
    )
  )
  make()
  expect_equal(targets::tar_read(seen), 1)
  expect_equal(stored("far"), keys_of())
  expect_equal(waiting(), character())
})

test_that("workers write to the same layer and queue, also in another store", {
  skip_if_not_installed("crew")
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "manual"
    ),
    list(tar_target(x, 1:4), tar_target(y, x * 10, pattern = map(x))),
    storage = "worker",
    retrieval = "worker",
    controller = crew::crew_controller_local(workers = 2, seconds_idle = 5)
  )
  make(store = "elsewhere")
  expect_equal(stored("elsewhere/cas"), keys_of("elsewhere"))
  expect_equal(sort(waiting("elsewhere")), keys_of("elsewhere"))
  expect_equal(stored("far"), character())
  expect_false(dir.exists("_targets"))
})

test_that("targets with different layers can differ in when they are sent", {
  local_project()
  pipeline(
    "local",
    list(
      tar_target(
        now,
        1,
        repository = tarchive::tar_cas_layered(
          tarchive::cas_local(),
          tarchive::cas_local("far1"),
          upload = "now"
        )
      ),
      tar_target(
        seen,
        length(list.files(c("far1", "far2"))) + now,
        repository = tarchive::tar_cas_layered(
          tarchive::cas_local(),
          tarchive::cas_local("far2"),
          upload = "after"
        )
      ),
      tar_target(
        later,
        3,
        repository = tarchive::tar_cas_layered(
          tarchive::cas_local(),
          tarchive::cas_local("far3"),
          upload = "manual"
        )
      )
    )
  )
  make()
  expect_equal(targets::tar_read(seen), 2)
  expect_length(stored("far2"), 1)
  expect_length(stored("far3"), 0)
  expect_equal(waiting(), targets::tar_meta(later)$data)
})

test_that("the same layers with two values of `upload` give a warning", {
  local_project()
  layers <- list(cas_local(), cas_local("far"))
  local_mocked_bindings(tar_path_store = \() "_targets", .package = "targets")
  local_mocked_bindings(at_the_end = \(f) NULL)
  prepare_run(layers, "manual")
  expect_no_warning(prepare_run(layers, "manual"))
  expect_warning(prepare_run(layers, "now"), "The last one counts")
  expect_equal(upload_mode("_targets", layers), "now")
  finish_run()
  expect_equal(Sys.getenv("TARCHIVE_PIPELINE"), "")
})

test_that("a pipeline in your own session sends its results when it ends", {
  skip_if_not_installed("processx")
  local_project()
  dir.create("first")
  dir.create("second")
  withr::with_dir("first", {
    pipeline(
      tarchive::tar_cas_layered(
        tarchive::cas_local("near"),
        tarchive::cas_local("far")
      ),
      list(tar_target(one, 1))
    )
  })
  withr::with_dir("second", {
    pipeline(
      tarchive::tar_cas_layered(
        tarchive::cas_local("near"),
        tarchive::cas_local("far"),
        upload = "background"
      ),
      list(tar_target(two, 2))
    )
  })
  # Two pipelines in one session, whose working directory changes in between
  script <- c(
    "make <- \\() targets::tar_make(callr_function = NULL, reporter = 'silent')",
    "setwd('first')",
    "make()",
    "stopifnot(length(list.files('far')) == 1)",
    "setwd('../second')",
    "targets::tar_make(callr_function = NULL, reporter = 'silent')",
    "stopifnot(length(list.files('far')) == 1)",
    "stopifnot(!mirai::daemons_set('tarchive-background-1'))"
  )
  writeLines(script, "script.R")
  processx::run(file.path(R.home("bin"), "Rscript"), "script.R")
  expect_equal(stored("first/far"), keys_of("first/_targets"))
  expect_equal(stored("second/far"), keys_of("second/_targets"))
  expect_length(waiting("second/_targets"), 0)
})

test_that("the end of a pipeline is the end of tar_make(), wherever that is called", {
  skip_if_not_installed("processx")
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = Sys.getenv("UPLOAD")
    ),
    list(tar_target(one, 1))
  )
  script <- c(
    "make <- \\() targets::tar_make(callr_function = NULL, reporter = 'silent')",
    "Sys.setenv(UPLOAD = 'manual')",
    "make()",
    "stopifnot(length(list.files('far')) == 0)",
    "Sys.setenv(UPLOAD = 'after')",
    "targets::tar_make(callr_function = NULL, reporter = 'silent')",
    "stopifnot(length(list.files('far')) == 1)"
  )
  writeLines(script, "script.R")
  run <- processx::run(
    file.path(R.home("bin"), "Rscript"),
    c("-e", "source('script.R')"),
    error_on_status = FALSE
  )
  expect_equal(run$status, 0, info = run$stderr)
})

test_that("a run that targets refuses leaves the running one alone", {
  skip_if_not_installed("callr")
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(max_n = 0),
      tarchive::cas_local("far"),
      upload = "background"
    ),
    list(
      tar_target(one, 1),
      tar_target(wait, {
        one
        file.create("started")
        for (i in 1:200) {
          if (!file.exists("go")) Sys.sleep(0.05)
        }
      }),
      tar_target(two, one + 1),
      # Is the process that sends results in the background still there?
      tar_target(seen, {
        two
        for (i in 1:100) {
          if (length(list.files("far")) < 3) Sys.sleep(0.05)
        }
        length(list.files("far"))
      })
    ),
    memory = "transient"
  )
  first <- callr::r_bg(\() {
    targets::tar_make(reporter = "silent", seconds_meta_append = 30)
  })
  withr::defer(first$kill())
  for (i in 1:200) {
    if (!file.exists("started")) Sys.sleep(0.05)
  }
  expect_error(make(), "already running")
  file.create("go")
  first$wait(20000)
  expect_no_error(first$get_result())
  expect_equal(targets::tar_read(two), 2)
  expect_equal(targets::tar_read(seen), 3)
})

test_that("nothing is sent or deleted if the pipeline did not start", {
  local_project()
  define <- function(value, ...) {
    rlang::inject(pipeline(
      tarchive::tar_cas_layered(tarchive::cas_local(!!!list(...))),
      list(tar_target(one, !!value))
    ))
  }
  define(1)
  make()
  define(2)
  make()
  expect_length(stored("_targets/cas"), 2)
  define(2, max_n = 0)
  cat("stop('bad script')\n", file = "_targets.R", append = TRUE)
  expect_error(make(), "bad script")
  expect_length(stored("_targets/cas"), 2)
})
