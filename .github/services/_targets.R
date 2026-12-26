# STORE is the layer to try, UPLOAD says when results are sent. RUN makes the results new.
library(targets)
tar_option_set(
  repository = tarchive::tar_cas_layered(
    tarchive::cas_local(),
    switch(
      Sys.getenv("STORE"),
      actions_cache = tarchive::cas_actions_cache(),
      release = tarchive::cas_release("noamross/tarchive", "store-test", max_n = 900)
    ),
    upload = Sys.getenv("UPLOAD")
  )
)
list(
  tar_target(number, 1:15),
  tar_target(
    small,
    {
      Sys.sleep(0.3)
      paste(Sys.getenv("RUN"), Sys.getenv("UPLOAD"), number)
    },
    pattern = map(number)
  ),
  # About 30 MB, different for each run and each way to upload
  tar_target(
    large,
    c(utf8ToInt(paste(Sys.getenv("RUN"), Sys.getenv("UPLOAD"))), runif(4e6))
  )
)
