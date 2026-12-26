# Starts versitygw, an S3 server in one file, on this computer: `brew install versitygw`, or see
# .github/workflows/check.yml. Its folder and the server end with `env`.
local_s3 <- function(env = parent.frame()) {
  skip_if_not_installed("paws.storage")
  program <- Sys.which("versitygw")
  skip_if(program == "", "versitygw is not installed")
  folder <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(folder, "store"))
  port <- httpuv::randomPort()
  server <- processx::process$new(
    program,
    c(
      "--port",
      paste0("127.0.0.1:", port),
      "--health",
      "/health",
      "posix",
      folder
    ),
    env = c(
      "current",
      ROOT_ACCESS_KEY = "tester",
      ROOT_SECRET_KEY = "not-a-secret"
    ),
    stdout = file.path(folder, "..", paste0("s3-", port, ".log")),
    stderr = "2>&1"
  )
  withr::defer(server$kill(), envir = env)
  withr::local_envvar(
    AWS_ACCESS_KEY_ID = "tester",
    AWS_SECRET_ACCESS_KEY = "not-a-secret",
    AWS_SESSION_TOKEN = NA,
    AWS_PROFILE = NA,
    AWS_REGION = NA,
    .local_envir = env
  )
  endpoint <- paste0("http://127.0.0.1:", port)
  for (i in 1:100) {
    up <- try(
      curl::curl_fetch_memory(paste0(endpoint, "/health")),
      silent = TRUE
    )
    if (!inherits(up, "try-error")) {
      break
    }
    Sys.sleep(0.05)
  }
  list(
    endpoint = endpoint,
    folder = file.path(folder, "store"),
    server = server
  )
}

forget <- function() {
  the$access <- list()
  the$clients <- list()
  the$buckets <- character()
  the$releases <- list()
  the$files <- list()
  if (rlang::is_installed("paws.common")) {
    getExportedValue("paws.common", "paws_reset_cache")()
  }
}
