#' Construct an empty cache index data frame
#' @keywords internal
#' @noRd
.empty_cache_index <- function() {
  data.frame(
    rel_key = character(0),
    path = character(0),
    size_bytes = numeric(0),
    etag = character(0),
    last_checked = numeric(0),
    last_accessed = numeric(0),
    pinned = logical(0),
    stringsAsFactors = FALSE
  )
}

#' Execute an expression under the multi-process cache file lock
#' @keywords internal
#' @noRd
.with_cache_lock <- function(cache_dir, fn, timeout = 30000L) {
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  }
  lock_path <- file.path(cache_dir, ".foundr_cache_index.lock")
  lk <- filelock::lock(lock_path, timeout = timeout)
  if (is.null(lk)) {
    stop("Timed out waiting for FounderData cache lock: ", lock_path, call. = FALSE)
  }
  on.exit(filelock::unlock(lk), add = TRUE)
  fn()
}

#' Read the cache index RDS (caller must hold cache lock)
#' @keywords internal
#' @noRd
.read_cache_index_locked <- function(cache_dir) {
  idx_path <- file.path(cache_dir, ".foundr_cache_index.rds")
  if (!file.exists(idx_path)) {
    return(.empty_cache_index())
  }
  idx <- tryCatch(
    readRDS(idx_path),
    error = function(e) .empty_cache_index()
  )
  if (!is.data.frame(idx) || !all(names(.empty_cache_index()) %in% names(idx))) {
    return(.empty_cache_index())
  }
  idx
}

#' Write the cache index RDS atomically (caller must hold cache lock)
#' @keywords internal
#' @noRd
.write_cache_index_locked <- function(idx, cache_dir) {
  idx_path <- file.path(cache_dir, ".foundr_cache_index.rds")
  tmp_path <- paste0(idx_path, ".part.", Sys.getpid(), ".", sample.int(1000000L, 1L))
  on.exit({
    if (file.exists(tmp_path)) {
      unlink(tmp_path, force = TRUE)
    }
  }, add = TRUE)
  saveRDS(idx, file = tmp_path)
  ok <- file.rename(tmp_path, idx_path)
  if (!isTRUE(ok)) {
    file.copy(tmp_path, idx_path, overwrite = TRUE)
    unlink(tmp_path, force = TRUE)
  }
  invisible(idx)
}

#' Evict least-recently-used unpinned cache entries exceeding max_bytes
#' @keywords internal
#' @noRd
.evict_lru_locked <- function(idx, max_bytes, protect_key = NULL) {
  if (!nrow(idx) || is.null(max_bytes) || !is.finite(max_bytes)) {
    return(idx)
  }

  # Drop stale index entries whose files no longer exist on disk
  exists_mask <- file.exists(idx$path)
  if (any(!exists_mask)) {
    idx <- idx[exists_mask, , drop = FALSE]
  }

  while (nrow(idx) > 0L && sum(idx$size_bytes, na.rm = TRUE) > max_bytes) {
    evictable <- which(!idx$pinned & (is.null(protect_key) | idx$rel_key != protect_key))
    if (!length(evictable)) {
      break
    }
    victim_pos <- evictable[which.min(idx$last_accessed[evictable])]
    victim_path <- idx$path[victim_pos]
    if (nzchar(victim_path) && file.exists(victim_path)) {
      unlink(victim_path, force = TRUE)
    }
    idx <- idx[-victim_pos, , drop = FALSE]
  }

  rownames(idx) <- NULL
  idx
}

#' Compute the Disk Cache Path for a Relative Key
#'
#' Maps a normalized relative key to its mirrored file path inside `cache_dir`.
#'
#' @param rel_key Character scalar; relative data key.
#' @param cache_dir Character scalar; root directory for the disk cache.
#'
#' @return Character scalar file path under `cache_dir`.
#' @export
cache_path_for_key <- function(rel_key, cache_dir = foundr_config()$cache_dir) {
  key <- .normalize_rel_key(rel_key)
  normalizePath(file.path(cache_dir, key), winslash = "/", mustWork = FALSE)
}

#' Retrieve a Cache Index Entry
#'
#' Looks up `rel_key` in the file-locked `.foundr_cache_index.rds` and verifies
#' that the cached file still exists on disk.
#'
#' @param rel_key Character scalar; relative data key.
#' @param cache_dir Character scalar; root directory for the disk cache.
#'
#' @return A 1-row `data.frame` describing the cached entry, or `NULL` on miss.
#' @export
cache_get <- function(rel_key, cache_dir = foundr_config()$cache_dir) {
  key <- .normalize_rel_key(rel_key)
  if (!dir.exists(cache_dir)) {
    return(NULL)
  }

  .with_cache_lock(cache_dir, function() {
    idx <- .read_cache_index_locked(cache_dir)
    hit <- which(idx$rel_key == key)
    if (!length(hit)) {
      return(NULL)
    }
    row <- idx[hit[1L], , drop = FALSE]
    if (!file.exists(row$path)) {
      idx <- idx[-hit, , drop = FALSE]
      .write_cache_index_locked(idx, cache_dir)
      return(NULL)
    }
    rownames(row) <- NULL
    row
  })
}

#' Insert or Update a Disk Cache Entry
#'
#' Records `rel_key` and its local `path` in `.foundr_cache_index.rds` under a
#' multi-process file lock, and runs LRU eviction of unpinned entries when total
#' cached bytes exceed `max_gb`.
#'
#' @param rel_key Character scalar; relative data key.
#' @param path Character scalar; path to the cached file on disk.
#' @param etag Character scalar; optional S3 ETag.
#' @param pinned Logical; if `TRUE`, protect this entry from LRU eviction.
#' @param cache_dir Character scalar; root directory for the disk cache.
#' @param max_gb Numeric; cache capacity cap in gigabytes before LRU eviction.
#'
#' @return Invisibly returns the updated 1-row cache entry `data.frame`.
#' @export
cache_put <- function(rel_key,
                      path,
                      etag = NA_character_,
                      pinned = FALSE,
                      cache_dir = foundr_config()$cache_dir,
                      max_gb = foundr_config()$cache_max_gb) {
  key <- .normalize_rel_key(rel_key)
  if (!file.exists(path)) {
    stop("Cannot cache non-existent file: ", path, call. = FALSE)
  }
  norm_path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  size_bytes <- as.numeric(file.info(norm_path)$size)
  now <- as.numeric(Sys.time())
  etag_val <- if (is.null(etag) || !length(etag)) NA_character_ else as.character(etag[1L])

  .with_cache_lock(cache_dir, function() {
    idx <- .read_cache_index_locked(cache_dir)
    hit <- which(idx$rel_key == key)
    keep_pinned <- isTRUE(pinned)
    if (length(hit)) {
      keep_pinned <- keep_pinned || isTRUE(idx$pinned[hit[1L]])
      idx <- idx[-hit, , drop = FALSE]
    }

    new_row <- data.frame(
      rel_key = key,
      path = norm_path,
      size_bytes = size_bytes,
      etag = etag_val,
      last_checked = now,
      last_accessed = now,
      pinned = keep_pinned,
      stringsAsFactors = FALSE
    )

    idx <- rbind(idx, new_row)
    max_bytes <- as.numeric(max_gb) * (1024^3)
    idx <- .evict_lru_locked(idx, max_bytes = max_bytes, protect_key = key)
    .write_cache_index_locked(idx, cache_dir)
    invisible(new_row)
  })
}

#' Update Cache Access and Freshness Timestamps
#'
#' Updates `last_accessed` (and optionally `last_checked` and `etag`) for an
#' existing entry in `.foundr_cache_index.rds`.
#'
#' @param rel_key Character scalar; relative data key.
#' @param update_checked Logical; if `TRUE`, also update `last_checked`.
#' @param etag Optional character scalar; if non-`NULL`, update stored ETag.
#' @param cache_dir Character scalar; root directory for the disk cache.
#'
#' @return Invisibly returns `TRUE` if the entry was updated, `FALSE` otherwise.
#' @export
cache_touch <- function(rel_key,
                        update_checked = FALSE,
                        etag = NULL,
                        cache_dir = foundr_config()$cache_dir) {
  key <- .normalize_rel_key(rel_key)
  if (!dir.exists(cache_dir)) {
    return(invisible(FALSE))
  }

  .with_cache_lock(cache_dir, function() {
    idx <- .read_cache_index_locked(cache_dir)
    hit <- which(idx$rel_key == key)
    if (!length(hit)) {
      return(invisible(FALSE))
    }
    now <- as.numeric(Sys.time())
    idx$last_accessed[hit] <- now
    if (isTRUE(update_checked)) {
      idx$last_checked[hit] <- now
    }
    if (!is.null(etag)) {
      idx$etag[hit] <- as.character(etag[1L])
    }
    .write_cache_index_locked(idx, cache_dir)
    invisible(TRUE)
  })
}

#' Pin or Unpin a Disk Cache Entry
#'
#' Marks a cached entry as pinned so it is never evicted by LRU cleanup.
#'
#' @param rel_key Character scalar; relative data key.
#' @param pinned Logical; `TRUE` to pin, `FALSE` to unpin.
#' @param cache_dir Character scalar; root directory for the disk cache.
#'
#' @return Invisibly returns `TRUE` if the entry was updated, `FALSE` if absent.
#' @export
cache_pin <- function(rel_key,
                      pinned = TRUE,
                      cache_dir = foundr_config()$cache_dir) {
  key <- .normalize_rel_key(rel_key)
  if (!dir.exists(cache_dir)) {
    return(invisible(FALSE))
  }

  .with_cache_lock(cache_dir, function() {
    idx <- .read_cache_index_locked(cache_dir)
    hit <- which(idx$rel_key == key)
    if (!length(hit)) {
      return(invisible(FALSE))
    }
    idx$pinned[hit] <- isTRUE(pinned)
    .write_cache_index_locked(idx, cache_dir)
    invisible(TRUE)
  })
}
