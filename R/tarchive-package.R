#' @keywords internal
"_PACKAGE"

# What this R process remembers
the <- new.env(parent = emptyenv())
the$access <- list() # which layers it can use
the$clients <- list() # S3
the$buckets <- character() # that exist
the$releases <- list() # GitHub releases, and the files in them
the$files <- list()
the$uploads <- list() # when to send, for each store and set of layers
the$runs <- list() # stores of running pipelines: working directory, layers with limits
the$uploaders <- list() # processes that send while the pipeline works, one per store
the$waits <- c(1, 4, 15) # seconds before a new attempt
