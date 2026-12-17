# Per-process memoization cache for small *_rows.fst sidecar indexes
.foundr_rows_env <- new.env(parent = emptyenv())

#' Derive the *_rows.fst sidecar path or key from an FST path or key
#' @keywords internal
#' @noRd
.rows_sidecar_path <- function(fst_path) {
  if (grepl("\\.fst$", fst_path, ignore.case = TRUE)) {
    sub("\\.fst$", "_rows.fst", fst_path, ignore.case = TRUE)
  } else {
    paste0(fst_path, "_rows.fst")
  }
}

#' Load and memoize a *_rows.fst sidecar index
#' @keywords internal
#' @noRd
.get_sidecar_index <- function(sidecar_path) {
  mtime <- as.numeric(file.info(sidecar_path)$mtime)
  cache_key <- paste(sidecar_path, mtime, sep = "|")
  if (exists(cache_key, envir = .foundr_rows_env, inherits = FALSE)) {
    return(get(cache_key, envir = .foundr_rows_env, inherits = FALSE))
  }
  idx <- fst::read_fst(sidecar_path, as.data.table = TRUE)
  assign(cache_key, idx, envir = .foundr_rows_env)
  idx
}

#' Create a Row-Index Sidecar File for a Sorted FST Table
#'
#' Verifies that `key_col` in `fst_path` is contiguously grouped (i.e., each
#' unique key occupies a single contiguous block of rows), computes
#' `(.row_min, .row_max)` for every unique key, and writes `<stem>_rows.fst`.
#'
#' @param fst_path Character scalar; path to the source `.fst` file.
#' @param key_col Character scalar; name of the grouping/sort key column
#'   (default `"trait"`).
#' @param compress Numeric compression level (0–100) passed to
#'   [fst::write_fst()].
#'
#' @return Character scalar path to the written `*_rows.fst` sidecar file.
#' @export
create_fst_rows_index <- function(fst_path, key_col = "trait", compress = 50) {
  if (!file.exists(fst_path)) {
    stop("FST file not found: ", fst_path, call. = FALSE)
  }
  meta <- fst::metadata_fst(fst_path)
  if (!(key_col %in% meta$columnNames)) {
    stop(
      sprintf("Key column '%s' not found in '%s'.", key_col, fst_path),
      call. = FALSE
    )
  }

  sidecar_path <- .rows_sidecar_path(fst_path)

  if (identical(as.integer(meta$nrOfRows), 0L)) {
    idx_dt <- data.table::data.table(
      .key_col = character(0),
      .row_min = integer(0),
      .row_max = integer(0)
    )
    data.table::setnames(idx_dt, ".key_col", key_col)
    fst::write_fst(idx_dt, path = sidecar_path, compress = compress)
    return(sidecar_path)
  }

  col_dt <- fst::read_fst(fst_path, columns = key_col, as.data.table = TRUE)
  vals <- as.character(col_dt[[key_col]])

  if (anyNA(vals)) {
    stop(
      sprintf("Key column '%s' in '%s' contains NA values.", key_col, fst_path),
      call. = FALSE
    )
  }

  rle_vals <- rle(vals)
  if (anyDuplicated(rle_vals$values)) {
    dup_key <- rle_vals$values[duplicated(rle_vals$values)][1L]
    stop(
      sprintf(
        "Column '%s' in '%s' is not contiguously grouped/sorted (duplicate block for '%s').",
        key_col, fst_path, dup_key
      ),
      call. = FALSE
    )
  }

  ends <- cumsum(rle_vals$lengths)
  starts <- ends - rle_vals$lengths + 1L

  idx_dt <- data.table::data.table(
    .key_col = rle_vals$values,
    .row_min = as.integer(starts),
    .row_max = as.integer(ends)
  )
  data.table::setnames(idx_dt, ".key_col", key_col)

  fst::write_fst(idx_dt, path = sidecar_path, compress = compress)
  sidecar_path
}

#' Read Specific Traits from an Indexed FST File via Its Row-Index Sidecar
#'
#' Resolves both `fst_rel_key` and its `<stem>_rows.fst` sidecar through
#' [local_path()], memoizes the sidecar in memory, and reads only the exact
#' `[.row_min, .row_max]` row ranges for the requested `traits` using
#' [fst::read_fst()]. Adjacent row ranges are coalesced into single reads.
#'
#' @param fst_rel_key Character scalar; relative key to the `.fst` file.
#' @param traits Character vector of trait names to read.
#' @param columns Optional character vector of column names to read (`NULL`
#'   reads all columns).
#' @param key_col Character scalar; key column name in the sidecar index
#'   (default `"trait"`).
#'
#' @return A `data.frame` containing only rows matching `traits`.
#' @export
read_fst_traits <- function(fst_rel_key, traits, columns = NULL, key_col = "trait") {
  rel_key <- .normalize_rel_key(fst_rel_key)
  sidecar_rel_key <- .rows_sidecar_path(rel_key)

  sidecar_path <- local_path(sidecar_rel_key, must_exist = TRUE)
  fst_path <- local_path(rel_key, must_exist = TRUE)

  sidecar <- .get_sidecar_index(sidecar_path)
  if (!(key_col %in% names(sidecar))) {
    stop(
      sprintf("Key column '%s' not found in sidecar '%s'.", key_col, sidecar_path),
      call. = FALSE
    )
  }

  empty_schema <- function() {
    meta <- fst::metadata_fst(fst_path)
    cols <- if (is.null(columns)) meta$columnNames else intersect(columns, meta$columnNames)
    if (identical(as.integer(meta$nrOfRows), 0L)) {
      return(as.data.frame(fst::read_fst(fst_path, columns = cols)))
    }
    sample_row <- fst::read_fst(fst_path, columns = cols, from = 1L, to = 1L)
    as.data.frame(sample_row[0L, , drop = FALSE])
  }

  if (is.null(traits) || !length(traits)) {
    return(empty_schema())
  }

  want <- unique(as.character(traits))
  sidecar_keys <- as.character(sidecar[[key_col]])
  hit_idx <- which(sidecar_keys %in% want)

  if (!length(hit_idx)) {
    return(empty_schema())
  }

  ranges <- sidecar[hit_idx, c(".row_min", ".row_max"), with = FALSE]
  ord <- order(ranges$.row_min)
  r_min <- as.integer(ranges$.row_min[ord])
  r_max <- as.integer(ranges$.row_max[ord])

  # Coalesce adjacent contiguous ranges to minimize fst::read_fst calls
  m_min <- r_min[1L]
  m_max <- r_max[1L]
  if (length(r_min) > 1L) {
    for (i in 2:length(r_min)) {
      if (r_min[i] <= m_max[length(m_max)] + 1L) {
        m_max[length(m_max)] <- max(m_max[length(m_max)], r_max[i])
      } else {
        m_min <- c(m_min, r_min[i])
        m_max <- c(m_max, r_max[i])
      }
    }
  }

  chunks <- lapply(seq_along(m_min), function(i) {
    fst::read_fst(
      fst_path,
      columns = columns,
      from = m_min[i],
      to = m_max[i],
      as.data.table = TRUE
    )
  })

  out <- data.table::rbindlist(chunks, use.names = TRUE)
  as.data.frame(out)
}
