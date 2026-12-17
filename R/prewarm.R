#' Prewarm Pinned Metadata and Sidecar Indexes on Boot
#'
#' When `FOUNDER_DATA_BACKEND = "s3"` and `FOUNDER_PREWARM = TRUE`, fetches and
#' pins the small root metadata files (`manifest.csv`, `datasets.rds`,
#' `terms_index.rds`, `timetraits_index.rds`, and optional `help.md`) in the
#' local disk cache, then prefetches `datasets/*/*_rows.fst` sidecar indexes.
#'
#' When `FOUNDER_DATA_BACKEND = "local"` or `FOUNDER_PREWARM = FALSE`, this
#' function is a no-op.
#'
#' @param parallel Logical; if `TRUE` and the optional `future.apply` package is
#'   installed, prefetch `*_rows.fst` sidecars via
#'   [future.apply::future_lapply()], falling back to sequential `lapply()`
#'   otherwise.
#'
#' @return Invisibly returns a character vector of relative keys that were
#'   fetched and pinned.
#' @export
prewarm_on_boot <- function(parallel = TRUE) {
  cfg <- foundr_config()
  if (!identical(cfg$backend, "s3") || !isTRUE(cfg$prewarm)) {
    return(invisible(character(0)))
  }

  pinned_root_keys <- c(
    "manifest.csv",
    "datasets.rds",
    "terms_index.rds",
    "timetraits_index.rds",
    "help.md"
  )

  fetched <- character(0)
  for (k in pinned_root_keys) {
    p <- local_path(k, must_exist = FALSE)
    if (!is.null(p)) {
      cache_pin(k, pinned = TRUE, cache_dir = cfg$cache_dir)
      fetched <- c(fetched, k)
    }
  }

  sidecars <- tryCatch(
    s3_list(rel_prefix = "datasets/", pattern = "_rows\\.fst$"),
    error = function(e) character(0)
  )

  if (length(cfg$data_subset) && length(sidecars)) {
    ds_names <- vapply(
      strsplit(sidecars, "/", fixed = TRUE),
      function(parts) if (length(parts) >= 2L) parts[2L] else "",
      character(1)
    )
    sidecars <- sidecars[ds_names %in% cfg$data_subset]
  }

  if (length(sidecars)) {
    fetch_sidecar <- function(k) {
      p <- local_path(k, must_exist = FALSE)
      if (!is.null(p)) {
        cache_pin(k, pinned = TRUE, cache_dir = cfg$cache_dir)
        return(k)
      }
      NULL
    }

    use_parallel <- isTRUE(parallel) &&
      length(sidecars) > 1L &&
      requireNamespace("future.apply", quietly = TRUE)

    res <- if (use_parallel) {
      future.apply::future_lapply(sidecars, fetch_sidecar, future.seed = TRUE)
    } else {
      lapply(sidecars, fetch_sidecar)
    }

    sidecar_fetched <- unlist(res, use.names = FALSE)
    fetched <- c(fetched, sidecar_fetched)
  }

  invisible(unique(fetched))
}
