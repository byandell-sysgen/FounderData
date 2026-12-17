# Package-private environment for per-PID paws.storage S3 clients
.foundr_s3_client_env <- new.env(parent = emptyenv())

#' Build a full S3 object key from a relative key and prefix
#' @keywords internal
#' @noRd
.s3_full_key <- function(rel_key, prefix = foundr_config()$s3_prefix) {
  key <- .normalize_rel_key(rel_key)
  pref <- .normalize_s3_prefix(prefix)
  paste0(pref, key)
}

#' Build an S3 list prefix from a relative prefix and configured study prefix
#' @keywords internal
#' @noRd
.s3_full_prefix <- function(rel_prefix = "", prefix = foundr_config()$s3_prefix) {
  pref <- .normalize_s3_prefix(prefix)
  rp <- trimws(as.character(rel_prefix %||% ""))
  if (!nzchar(rp)) {
    return(pref)
  }
  rp <- gsub("\\\\", "/", rp)
  rp <- sub("^/+", "", rp)
  if (grepl("(^|/)\\.\\.(/|$)", rp)) {
    stop("Invalid relative prefix (path traversal not allowed): ", rel_prefix, call. = FALSE)
  }
  paste0(pref, rp)
}

#' Strip configured study prefix from full S3 keys
#' @keywords internal
#' @noRd
.s3_strip_prefix <- function(full_keys, prefix = foundr_config()$s3_prefix) {
  if (!length(full_keys)) {
    return(character(0))
  }
  pref <- .normalize_s3_prefix(prefix)
  if (!nzchar(pref)) {
    return(full_keys)
  }
  n_pref <- nchar(pref)
  has_pref <- substr(full_keys, 1L, n_pref) == pref
  out <- full_keys
  out[has_pref] <- substr(full_keys[has_pref], n_pref + 1L, nchar(full_keys[has_pref]))
  out
}

#' Detect S3 404 / NoSuchKey errors
#' @keywords internal
#' @noRd
.is_s3_not_found <- function(err) {
  if (is.null(err)) {
    return(FALSE)
  }
  status <- tryCatch(err$error_response$status_code, error = function(e) NULL)
  if (identical(as.integer(status), 404L)) {
    return(TRUE)
  }
  code <- tryCatch(err$error_response$code, error = function(e) NULL)
  if (is.character(code) && any(code %in% c("NoSuchKey", "NotFound", "404"))) {
    return(TRUE)
  }
  msg <- conditionMessage(err)
  grepl("(HTTP\\s+404|NoSuchKey|Not\\s*Found|status\\s*404)", msg, ignore.case = TRUE)
}

#' Get or initialize per-PID paws.storage S3 client
#' @keywords internal
#' @noRd
.s3_client <- function(cfg = foundr_config()) {
  if (!nzchar(cfg$s3_bucket)) {
    stop("FOUNDER_S3_BUCKET is not configured.", call. = FALSE)
  }
  client_key <- paste(
    Sys.getpid(),
    cfg$s3_region,
    cfg$s3_endpoint,
    cfg$s3_force_path_style,
    sep = "|"
  )
  if (exists(client_key, envir = .foundr_s3_client_env, inherits = FALSE)) {
    return(get(client_key, envir = .foundr_s3_client_env, inherits = FALSE))
  }

  s3_cfg <- list(
    region = cfg$s3_region,
    s3_force_path_style = isTRUE(cfg$s3_force_path_style)
  )
  if (nzchar(cfg$s3_endpoint)) {
    s3_cfg$endpoint <- cfg$s3_endpoint
  }

  client <- paws.storage::s3(config = s3_cfg)
  assign(client_key, client, envir = .foundr_s3_client_env)
  client
}

#' Fetch S3 Object Metadata via HEAD Request
#'
#' Queries `head_object` for `rel_key` under the configured `FOUNDER_S3_BUCKET`
#' and `FOUNDER_S3_PREFIX`.
#'
#' @param rel_key Character scalar; relative object key under `FOUNDER_S3_PREFIX`.
#'
#' @return A list with elements `etag`, `size`, and `last_modified`, or `NULL`
#'   if the object does not exist (404 / `NoSuchKey`).
#' @export
s3_head <- function(rel_key) {
  cfg <- foundr_config()
  full_key <- .s3_full_key(rel_key, prefix = cfg$s3_prefix)
  client <- .s3_client(cfg)

  res <- tryCatch(
    client$head_object(Bucket = cfg$s3_bucket, Key = full_key),
    error = function(e) {
      if (.is_s3_not_found(e)) {
        return(NULL)
      }
      stop(e)
    }
  )

  if (is.null(res)) {
    return(NULL)
  }

  etag <- gsub('"', "", as.character(res$ETag %||% ""), fixed = TRUE)
  size <- suppressWarnings(as.numeric(res$ContentLength %||% NA_real_))
  list(
    etag = etag,
    size = size,
    last_modified = res$LastModified %||% NA
  )
}

#' Download an S3 Object Atomically to Local Disk
#'
#' Downloads `rel_key` from the configured S3 bucket into a temporary
#' `<dest>.part.<pid>` file and atomically renames it to `dest`. Retries
#' transient errors up to `max_retries` times with exponential backoff, while
#' failing immediately on 404 / `NoSuchKey`.
#'
#' @param rel_key Character scalar; relative object key under `FOUNDER_S3_PREFIX`.
#' @param dest Character scalar; destination file path on local disk.
#' @param max_retries Integer; maximum number of attempts for transient errors.
#'
#' @return A list with elements `path`, `etag`, and `size`.
#' @export
s3_get_to_path <- function(rel_key, dest, max_retries = 3L) {
  cfg <- foundr_config()
  full_key <- .s3_full_key(rel_key, prefix = cfg$s3_prefix)
  client <- .s3_client(cfg)

  parent_dir <- dirname(dest)
  if (!dir.exists(parent_dir)) {
    dir.create(parent_dir, recursive = TRUE, showWarnings = FALSE)
  }

  max_retries <- max(1L, as.integer(max_retries))
  last_err <- NULL
  res <- NULL

  for (attempt in seq_len(max_retries)) {
    res <- tryCatch(
      client$get_object(Bucket = cfg$s3_bucket, Key = full_key),
      error = function(e) {
        if (.is_s3_not_found(e)) {
          stop(
            sprintf("S3 object not found (404/NoSuchKey): s3://%s/%s", cfg$s3_bucket, full_key),
            call. = FALSE
          )
        }
        last_err <<- e
        NULL
      }
    )
    if (!is.null(res)) {
      break
    }
    if (attempt < max_retries) {
      Sys.sleep(0.5 * (2^(attempt - 1L)))
    }
  }

  if (is.null(res)) {
    stop(
      sprintf(
        "Failed to download s3://%s/%s after %d attempts: %s",
        cfg$s3_bucket, full_key, max_retries,
        if (!is.null(last_err)) conditionMessage(last_err) else "unknown error"
      ),
      call. = FALSE
    )
  }

  tmp_path <- paste0(dest, ".part.", Sys.getpid(), ".", sample.int(1000000L, 1L))
  on.exit({
    if (file.exists(tmp_path)) {
      unlink(tmp_path, force = TRUE)
    }
  }, add = TRUE)

  writeBin(res$Body, con = tmp_path)
  ok <- file.rename(tmp_path, dest)
  if (!isTRUE(ok)) {
    ok <- file.copy(tmp_path, dest, overwrite = TRUE)
    unlink(tmp_path, force = TRUE)
    if (!isTRUE(ok)) {
      stop("Failed to move downloaded file into place: ", dest, call. = FALSE)
    }
  }

  etag <- gsub('"', "", as.character(res$ETag %||% ""), fixed = TRUE)
  size <- as.numeric(file.info(dest)$size)

  list(
    path = normalizePath(dest, winslash = "/", mustWork = FALSE),
    etag = etag,
    size = size
  )
}

#' List Relative Keys in the Configured S3 Prefix
#'
#' Lists objects under `FOUNDER_S3_PREFIX` (and optional `rel_prefix`) using
#' paginated `list_objects_v2` calls and returns keys relative to
#' `FOUNDER_S3_PREFIX`.
#'
#' @param rel_prefix Character scalar; optional sub-prefix relative to
#'   `FOUNDER_S3_PREFIX`.
#' @param pattern Optional regular expression passed to [base::grep()] to filter
#'   returned relative keys.
#'
#' @return Character vector of relative keys.
#' @export
s3_list <- function(rel_prefix = "", pattern = NULL) {
  cfg <- foundr_config()
  full_prefix <- .s3_full_prefix(rel_prefix, prefix = cfg$s3_prefix)
  client <- .s3_client(cfg)

  keys <- character(0)
  token <- NULL

  repeat {
    args <- list(Bucket = cfg$s3_bucket, Prefix = full_prefix)
    if (!is.null(token)) {
      args$ContinuationToken <- token
    }
    res <- do.call(client$list_objects_v2, args)

    if (length(res$Contents)) {
      page_keys <- vapply(
        res$Contents,
        function(item) as.character(item$Key %||% ""),
        character(1)
      )
      keys <- c(keys, page_keys)
    }

    if (isTRUE(res$IsTruncated) && !is.null(res$NextContinuationToken)) {
      token <- res$NextContinuationToken
    } else {
      break
    }
  }

  rel_keys <- .s3_strip_prefix(keys, prefix = cfg$s3_prefix)
  rel_keys <- rel_keys[nzchar(rel_keys) & !grepl("/$", rel_keys)]

  if (!is.null(pattern)) {
    rel_keys <- grep(pattern, rel_keys, value = TRUE)
  }

  unique(rel_keys)
}
