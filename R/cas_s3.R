#' Layer: a bucket in S3 or a compatible service
#'
#' For results that computers, colleagues and automatic runs share. Works with
#' Amazon S3, and with services that offer the same interface, such as
#' Cloudflare R2, Tigris or MinIO. All requests go through the package
#' \pkg{paws.storage}, which you have to install.
#'
#' Credentials come from where Amazon's own tools look for them: the
#' environment variables `AWS_ACCESS_KEY_ID` and `AWS_SECRET_ACCESS_KEY`, a
#' profile in `~/.aws`, or the machine's role. They are never part of the
#' definition. Without credentials the layer is left out. If they are there but
#' do not work, for example after a login has expired, the pipeline stops,
#' because otherwise it would build again what is in the bucket. They must allow
#' `s3:GetObject`, `s3:PutObject`, `s3:ListBucket` and
#' `s3:AbortMultipartUpload`, and `s3:DeleteObject` for limits and
#' [cas_purge()].
#'
#' @param bucket Name of the bucket. It must exist.
#' @param prefix Folder in the bucket. Projects can share one, because equal
#'   results have equal names.
#' @param region Region of the bucket. With `NULL`, Amazon's comes from the
#'   environment variable `AWS_REGION` or from your profile. With an `endpoint`,
#'   it is `us-east-1`.
#' @param endpoint Address of a compatible service, for example
#'   `"https://<account>.r2.cloudflarestorage.com"`.
#' @inheritParams cas_local
#' @returns A layer for [tar_cas_layered()].
#' @export
#' @examplesIf rlang::is_installed("paws.storage")
#' cas_s3("my-results", prefix = "targets")
cas_s3 <- function(
  bucket,
  prefix = NULL,
  region = NULL,
  endpoint = NULL,
  max_size = NULL,
  max_days = NULL,
  max_n = NULL
) {
  check_string(bucket)
  check_string(prefix, null = TRUE)
  check_string(region, null = TRUE)
  check_string(endpoint, null = TRUE)
  rlang::check_installed(
    "paws.storage",
    "to use `cas_s3()`.",
    version = "0.11.0"
  )
  if (!is.null(prefix)) {
    prefix <- gsub("^/+|/+$", "", prefix)
  }
  new_layer(
    "s3",
    bucket = bucket,
    prefix = prefix,
    region = region,
    endpoint = endpoint,
    limits = new_limits(max_size, max_days, max_n)
  )
}

s3_client <- function(layer) {
  id <- layer_id(layer)
  if (is.null(the$clients[[id]])) {
    other_service <- !is.null(layer$endpoint)
    config <- list(
      region = layer$region %||% if (other_service) "us-east-1",
      endpoint = layer$endpoint,
      s3_force_path_style = if (other_service) TRUE,
      max_retries = 0 # see try_again()
    )
    the$clients[[id]] <- paws.storage::s3(Filter(Negate(is.null), config))
  }
  the$clients[[id]]
}

s3_object <- function(layer, key) paste(c(layer$prefix, key), collapse = "/")

s3_access <- function(layer) {
  why <- tryCatch(
    {
      # Needs credentials, but no connection
      s3_client(layer)$generate_presigned_url(
        "head_object",
        list(Bucket = layer$bucket, Key = "x")
      )
      NULL
    },
    error = \(e) {
      if (!grepl("No compatible credentials", conditionMessage(e))) {
        stop(e)
      }
      "there are no credentials"
    }
  )
  list(read = is.null(why), write = is.null(why), why = why)
}

s3_has <- function(layer, keys) {
  if (length(keys) > 20) {
    return(keys %in% s3_list(layer)$key)
  }
  there <- \(key) {
    tryCatch(
      {
        try_again(\() {
          s3_client(layer)$head_object(
            Bucket = layer$bucket,
            Key = s3_object(layer, key)
          )
        })
        TRUE
      },
      http_404 = \(e) FALSE
    )
  }
  found <- vapply(keys, there, NA, USE.NAMES = FALSE)
  if (!all(found)) {
    s3_check_bucket(layer)
  }
  found
}

# If the bucket does not exist, the answer about a file is also that it is not there.
s3_check_bucket <- function(layer) {
  if (!layer$bucket %in% the$buckets) {
    try_again(\() {
      s3_client(layer)$list_objects_v2(Bucket = layer$bucket, MaxKeys = 1)
    })
    the$buckets <- c(the$buckets, layer$bucket)
  }
}

s3_list <- function(layer) {
  folder <- s3_object(layer, "")
  client <- s3_client(layer)
  pages <- try_again(seconds = 600, \() {
    paws.storage::paginate(client$list_objects_v2(
      Bucket = layer$bucket,
      Prefix = folder,
      Delimiter = "/"
    ))
  })
  objects <- unlist(lapply(pages, `[[`, "Contents"), recursive = FALSE)
  data.frame(
    key = substring(vapply(objects, `[[`, "", "Key"), nchar(folder) + 1),
    size = vapply(objects, \(x) as.numeric(x$Size), 0),
    time = .POSIXct(vapply(objects, \(x) as.numeric(x$LastModified), 0))
  )
}

s3_get <- function(layer, key, file) {
  tryCatch(
    {
      # The size is not known. {curl} ends a download that stands still.
      try_again(seconds = Inf, \() {
        s3_client(layer)$download_file(
          Bucket = layer$bucket,
          Key = s3_object(layer, key),
          Filename = file
        )
      })
      TRUE
    },
    http_404 = \(e) {
      unlink(file) # holds the answer of the server
      FALSE
    }
  )
}

# {paws} sends a checksum along. The server compares it with what arrives.
s3_put <- function(layer, key, file) {
  if (file.size(file) > 64e6) {
    return(s3_put_large(layer, key, file))
  }
  try_again(seconds = upload_limit(file), \() {
    s3_client(layer)$put_object(
      Bucket = layer$bucket,
      Key = s3_object(layer, key),
      Body = file
    )
  })
}

s3_put_large <- function(layer, key, file) {
  client <- s3_client(layer)
  object <- s3_object(layer, key)
  id <- try_again(\() {
    client$create_multipart_upload(Bucket = layer$bucket, Key = object)
  })$UploadId
  content <- file(file, "rb")
  complete <- FALSE
  on.exit({
    close(content)
    if (!complete) {
      try(
        client$abort_multipart_upload(layer$bucket, object, id),
        silent = TRUE
      )
    }
  })
  part_size <- max(32e6, ceiling(file.size(file) / 9000)) # at most 10,000 parts
  numbers <- seq_len(ceiling(file.size(file) / part_size))
  parts <- lapply(numbers, \(number) {
    bytes <- readBin(content, "raw", part_size)
    part <- try_again(seconds = 60 + part_size / 50e3, \() {
      client$upload_part(
        Bucket = layer$bucket,
        Key = object,
        UploadId = id,
        PartNumber = number,
        Body = bytes
      )
    })
    list(ETag = part$ETag, PartNumber = number)
  })
  try_again(\() {
    client$complete_multipart_upload(
      Bucket = layer$bucket,
      Key = object,
      UploadId = id,
      MultipartUpload = list(Parts = parts)
    )
  })
  complete <- TRUE
}

s3_delete <- function(layer, keys) {
  for (part in split(keys, ceiling(seq_along(keys) / 1000))) {
    objects <- lapply(part, \(key) list(Key = s3_object(layer, key)))
    answer <- try_again(\() {
      s3_client(layer)$delete_objects(
        Bucket = layer$bucket,
        Delete = list(Objects = unname(objects), Quiet = TRUE)
      )
    })
    if (length(answer$Errors) > 0) {
      stop(answer$Errors[[1]]$Message)
    }
  }
}
