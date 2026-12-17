#' Normalize and validate a relative data key
#' @keywords internal
#' @noRd
.normalize_rel_key <- function(rel_key) {
  if (!is.character(rel_key) || length(rel_key) != 1L || is.na(rel_key)) {
    stop("`rel_key` must be a single non-NA character string.", call. = FALSE)
  }
  key <- trimws(rel_key)
  key <- gsub("\\\\", "/", key)
  key <- sub("^\\./+", "", key)
  key <- sub("^/+", "", key)
  key <- gsub("/+", "/", key)

  if (!nzchar(key)) {
    stop("`rel_key` must not be empty.", call. = FALSE)
  }
  if (grepl("(^|/)\\.\\.(/|$)", key)) {
    stop("Invalid relative key (path traversal '..' is not allowed): ", rel_key, call. = FALSE)
  }
  key
}

#' Determine whether an S3 ETag freshness check is required
#' @keywords internal
#' @noRd
.should_check_etag <- function(entry, mode, ttl_seconds, now = as.numeric(Sys.time())) {
  if (identical(mode, "never")) {
    return(FALSE)
  }
  if (identical(mode, "always")) {
    return(TRUE)
  }
  if (is.null(entry) || !nrow(entry)) {
    return(TRUE)
  }
  last_chk <- entry$last_checked[1L]
  if (is.na(last_chk) || !is.finite(last_chk)) {
    return(TRUE)
  }
  (now - last_chk) >= ttl_seconds
}

#' Convert a Path or Key to a Normalized Relative Data Key
#'
#' Strips `FOUNDER_DATA_ROOT`, `FOUNDER_CACHE_DIR`, or `FOUNDER_S3_PREFIX` if
#' present and returns a normalized relative key validated against path
#' traversal.
#'
#' @param path Character scalar; file path or relative key.
#'
#' @return Normalized character scalar relative key.
#' @export
as_rel_key <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("`path` must be a single non-NA character string.", call. = FALSE)
  }
  cfg <- foundr_config()
  p <- gsub("\\\\", "/", trimws(path))

  roots <- c(
    normalizePath(cfg$data_root, winslash = "/", mustWork = FALSE),
    normalizePath(cfg$cache_dir, winslash = "/", mustWork = FALSE),
    gsub("\\\\", "/", cfg$data_root),
    gsub("\\\\", "/", cfg$cache_dir)
  )
  roots <- unique(roots[nzchar(roots) & roots != "."])

  for (rt in roots) {
    rt_prefix <- paste0(sub("/+$", "", rt), "/")
    if (startsWith(p, rt_prefix)) {
      p <- substr(p, nchar(rt_prefix) + 1L, nchar(p))
      break
    }
  }

  if (nzchar(cfg$s3_prefix) && startsWith(sub("^/+", "", p), cfg$s3_prefix)) {
    p <- sub("^/+", "", p)
    p <- substr(p, nchar(cfg$s3_prefix) + 1L, nchar(p))
  }

  .normalize_rel_key(p)
}

#' Resolve a Relative Data Key to a Local File Path
#'
#' Dispatches transparently between the `local` backend (reading from
#' `FOUNDER_DATA_ROOT`) and the `s3` backend (serving from the local file-locked
#' disk cache and fetching or re-verifying ETags against S3 as configured).
#'
#' In `FOUNDER_ETAG_CHECK_MODE = "never"`, cache hits skip `cache_touch()`
#' index writes to eliminate lock contention during rapid FST trait slices.
#'
#' @param rel_key Character scalar; relative key within the study prefix.
#' @param must_exist Logical; if `TRUE`, raise an error when the target file
#'   does not exist; if `FALSE`, return `NULL`.
#'
#' @return Character scalar local file path, or `NULL` when `must_exist = FALSE`
#'   and the key does not exist.
#' @export
local_path <- function(rel_key, must_exist = TRUE) {
  key <- .normalize_rel_key(rel_key)
  cfg <- foundr_config()

  if (identical(cfg$backend, "local")) {
    path <- file.path(cfg$data_root, key)
    if (file.exists(path)) {
      return(normalizePath(path, winslash = "/", mustWork = FALSE))
    }
    if (isTRUE(must_exist)) {
      stop("Data file not found on local backend: ", path, call. = FALSE)
    }
    return(NULL)
  }

  # S3 backend
  entry <- cache_get(key, cache_dir = cfg$cache_dir)

  if (!is.null(entry) && file.exists(entry$path[1L])) {
    if (identical(cfg$etag_check_mode, "never")) {
      # Skip cache_touch() to avoid lock contention during rapid FST slices
      return(entry$path[1L])
    }

    if (.should_check_etag(entry, cfg$etag_check_mode, cfg$etag_check_ttl_seconds)) {
      meta <- s3_head(key)
      if (is.null(meta)) {
        if (isTRUE(must_exist)) {
          stop("Data object no longer exists on S3: ", key, call. = FALSE)
        }
        return(NULL)
      }
      cached_etag <- entry$etag[1L]
      if (!is.na(cached_etag) && nzchar(cached_etag) && identical(meta$etag, cached_etag)) {
        cache_touch(key, update_checked = TRUE, etag = meta$etag, cache_dir = cfg$cache_dir)
        return(entry$path[1L])
      }
      dest <- cache_path_for_key(key, cache_dir = cfg$cache_dir)
      dl <- s3_get_to_path(key, dest)
      cache_put(
        key,
        path = dl$path,
        etag = dl$etag,
        pinned = isTRUE(entry$pinned[1L]),
        cache_dir = cfg$cache_dir,
        max_gb = cfg$cache_max_gb
      )
      return(dl$path)
    }

    cache_touch(key, update_checked = FALSE, cache_dir = cfg$cache_dir)
    return(entry$path[1L])
  }

  # Cache miss: download from S3
  dest <- cache_path_for_key(key, cache_dir = cfg$cache_dir)
  dl <- tryCatch(
    s3_get_to_path(key, dest),
    error = function(e) {
      if (!isTRUE(must_exist) && .is_s3_not_found(e)) {
        return(NULL)
      }
      stop(e)
    }
  )

  if (is.null(dl)) {
    return(NULL)
  }

  cache_put(
    key,
    path = dl$path,
    etag = dl$etag,
    pinned = FALSE,
    cache_dir = cfg$cache_dir,
    max_gb = cfg$cache_max_gb
  )
  dl$path
}

#' Check Whether a Data Key Exists in the Active Backend
#'
#' @param rel_key Character scalar; relative key within the study prefix.
#'
#' @return Logical scalar.
#' @export
data_exists <- function(rel_key) {
  key <- .normalize_rel_key(rel_key)
  cfg <- foundr_config()

  if (identical(cfg$backend, "local")) {
    return(file.exists(file.path(cfg$data_root, key)))
  }

  entry <- cache_get(key, cache_dir = cfg$cache_dir)
  if (!is.null(entry) && file.exists(entry$path[1L]) && !identical(cfg$etag_check_mode, "always")) {
    return(TRUE)
  }

  !is.null(s3_head(key))
}

#' Resolve Either an Existing Local Path or a Backend Relative Key
#'
#' If `path_or_key` already points to an existing file on disk, returns its
#' normalized path directly. Otherwise converts it via [as_rel_key()] and
#' resolves through [local_path()].
#'
#' @param path_or_key Character scalar; existing file path or relative key.
#' @param must_exist Logical; passed to [local_path()].
#'
#' @return Character scalar local file path, or `NULL` when `must_exist = FALSE`
#'   and the target does not exist.
#' @export
resolve_data_path <- function(path_or_key, must_exist = TRUE) {
  if (!is.character(path_or_key) || length(path_or_key) != 1L || is.na(path_or_key)) {
    stop("`path_or_key` must be a single non-NA character string.", call. = FALSE)
  }
  if (file.exists(path_or_key)) {
    return(normalizePath(path_or_key, winslash = "/", mustWork = FALSE))
  }
  local_path(as_rel_key(path_or_key), must_exist = must_exist)
}
