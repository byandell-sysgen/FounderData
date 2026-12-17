#' Check Whether an Object Is a `foundr_store`
#'
#' @param x Any R object.
#'
#' @return Logical scalar (`TRUE` if `x` inherits from `"foundr_store"`).
#' @export
is_foundr_store <- function(x) {
  inherits(x, "foundr_store")
}

#' Bounded per-store in-memory cache lookup/store
#' @keywords internal
#' @noRd
.store_cache_get <- function(store, key) {
  if (exists(key, envir = store$mem_cache, inherits = FALSE)) {
    return(get(key, envir = store$mem_cache, inherits = FALSE))
  }
  NULL
}

#' @keywords internal
#' @noRd
.store_cache_set <- function(store, key, value) {
  env <- store$mem_cache
  order_vec <- if (exists(".order", envir = env, inherits = FALSE)) {
    get(".order", envir = env, inherits = FALSE)
  } else {
    character(0)
  }

  order_vec <- c(order_vec[order_vec != key], key)
  assign(key, value, envir = env)

  max_entries <- store$max_mem_entries %||% 16L
  while (length(order_vec) > max_entries) {
    evict_key <- order_vec[1L]
    order_vec <- order_vec[-1L]
    if (exists(evict_key, envir = env, inherits = FALSE)) {
      rm(list = evict_key, envir = env)
    }
  }
  assign(".order", order_vec, envir = env)
  invisible(value)
}

#' Parse `datatraits` (`"dataset: trait"` or data.frame) into dataset/trait pairs
#' @keywords internal
#' @noRd
.parse_datatraits <- function(datatraits, sep = ": ") {
  if (is.null(datatraits) || !length(datatraits)) {
    return(data.frame(dataset = character(0), trait = character(0), stringsAsFactors = FALSE))
  }
  if (is.data.frame(datatraits)) {
    if (!all(c("dataset", "trait") %in% names(datatraits))) {
      stop("Data frame `datatraits` must contain 'dataset' and 'trait' columns.", call. = FALSE)
    }
    out <- data.frame(
      dataset = as.character(datatraits$dataset),
      trait = as.character(datatraits$trait),
      stringsAsFactors = FALSE
    )
    return(unique(out))
  }

  dt_chr <- unique(as.character(datatraits))
  dt_chr <- dt_chr[!is.na(dt_chr) & nzchar(dt_chr)]
  if (!length(dt_chr)) {
    return(data.frame(dataset = character(0), trait = character(0), stringsAsFactors = FALSE))
  }

  sep_len <- nchar(sep)
  pos <- regexpr(sep, dt_chr, fixed = TRUE)
  has_sep <- pos > 0L

  ds <- ifelse(has_sep, substr(dt_chr, 1L, pos - 1L), NA_character_)
  tr <- ifelse(has_sep, substr(dt_chr, pos + sep_len, nchar(dt_chr)), dt_chr)

  unique(data.frame(dataset = ds, trait = tr, stringsAsFactors = FALSE))
}

#' Filter a legacy in-memory data frame by parsed dataset/trait pairs
#' @keywords internal
#' @noRd
.filter_df_by_datatraits <- function(df, pairs) {
  if (!nrow(df) || !nrow(pairs)) {
    return(df[0L, , drop = FALSE])
  }
  has_ds <- "dataset" %in% names(df)
  if (!has_ds || all(is.na(pairs$dataset))) {
    keep <- as.character(df$trait) %in% pairs$trait
    return(df[keep, , drop = FALSE])
  }

  df_keys <- paste(as.character(df$dataset), as.character(df$trait), sep = "\r")
  want_full <- pairs[!is.na(pairs$dataset), , drop = FALSE]
  want_trait_only <- pairs[is.na(pairs$dataset), , drop = FALSE]

  keep <- rep(FALSE, nrow(df))
  if (nrow(want_full)) {
    want_keys <- paste(want_full$dataset, want_full$trait, sep = "\r")
    keep <- keep | (df_keys %in% want_keys)
  }
  if (nrow(want_trait_only)) {
    keep <- keep | (as.character(df$trait) %in% want_trait_only$trait)
  }
  df[keep, , drop = FALSE]
}

#' Create a Lazy Founder Data Store
#'
#' Initializes an S3 object of class `"foundr_store"` backed by the configured
#' storage backend (`FOUNDER_DATA_BACKEND = "local"` or `"s3"`). Loads only the
#' small pinned metadata files (`manifest.csv`, `datasets.rds`,
#' `terms_index.rds`, `timetraits_index.rds`) and provides bounded per-process
#' caching for per-dataset FST tables.
#'
#' @param data_subset Optional character vector of dataset keys to expose.
#'   Defaults to `foundr_config()$data_subset` (empty = all datasets in
#'   `manifest.csv`).
#' @param max_mem_entries Integer; maximum number of per-dataset tables cached
#'   in memory per `foundr_store` instance (default `16L`).
#'
#' @return An S3 object of class `"foundr_store"`.
#' @export
foundrStore <- function(data_subset = NULL, max_mem_entries = 16L) {
  cfg <- foundr_config()

  manifest_path <- local_path("manifest.csv", must_exist = TRUE)
  manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
  if (!("dataset" %in% names(manifest))) {
    stop("manifest.csv must contain a 'dataset' column.", call. = FALSE)
  }
  manifest$dataset <- as.character(manifest$dataset)

  datasets_path <- local_path("datasets.rds", must_exist = FALSE)
  datasets_meta <- if (!is.null(datasets_path)) {
    readRDS(datasets_path)
  } else {
    stats::setNames(manifest$dataset, manifest$dataset)
  }

  terms_path <- local_path("terms_index.rds", must_exist = FALSE)
  terms_index <- if (!is.null(terms_path)) {
    as.character(readRDS(terms_path))
  } else {
    character(0)
  }

  timetraits_path <- local_path("timetraits_index.rds", must_exist = FALSE)
  timetraits_index <- if (!is.null(timetraits_path)) {
    readRDS(timetraits_path)
  } else {
    NULL
  }

  active_subset <- if (!is.null(data_subset)) {
    unique(as.character(data_subset))
  } else {
    cfg$data_subset
  }

  if (length(active_subset)) {
    manifest <- manifest[manifest$dataset %in% active_subset, , drop = FALSE]
    rownames(manifest) <- NULL
    if (length(datasets_meta) && !is.null(names(datasets_meta))) {
      datasets_meta <- datasets_meta[names(datasets_meta) %in% manifest$dataset]
    }
    if (!is.null(timetraits_index) && is.data.frame(timetraits_index) && nrow(timetraits_index)) {
      timetraits_index <- timetraits_index[
        as.character(timetraits_index$dataset) %in% manifest$dataset,
        ,
        drop = FALSE
      ]
      if (!nrow(timetraits_index)) {
        timetraits_index <- NULL
      }
    }
  }

  structure(
    list(
      backend = cfg$backend,
      data_root = cfg$data_root,
      s3_prefix = cfg$s3_prefix,
      manifest = manifest,
      datasets = datasets_meta,
      terms_index = terms_index,
      timetraits_index = timetraits_index,
      data_subset = active_subset,
      mem_cache = new.env(parent = emptyenv()),
      max_mem_entries = max(1L, as.integer(max_mem_entries))
    ),
    class = "foundr_store"
  )
}

#' Print method for foundr_store
#'
#' @param x A `foundr_store` object created by [foundrStore()].
#' @param ... Unused.
#'
#' @return Invisibly returns `x`.
#' @export
print.foundr_store <- function(x, ...) {
  n_cached <- length(setdiff(ls(x$mem_cache, all.names = TRUE), ".order"))
  n_tt <- if (is.data.frame(x$timetraits_index)) nrow(x$timetraits_index) else 0L
  cat("<foundr_store>\n")
  cat("  backend:     ", x$backend, "\n", sep = "")
  cat("  datasets:    ", nrow(x$manifest), " (", paste(x$manifest$dataset, collapse = ", "), ")\n", sep = "")
  cat("  terms:       ", length(x$terms_index), "\n", sep = "")
  cat("  timetraits:  ", n_tt, "\n", sep = "")
  cat("  mem_cached:  ", n_cached, " / ", x$max_mem_entries, "\n", sep = "")
  invisible(x)
}

#' Read a per-dataset FST table with bounded in-memory caching
#' @keywords internal
#' @noRd
.read_store_dataset_fst <- function(store, dataset, filename) {
  cache_key <- paste0(dataset, "/", filename)
  cached <- .store_cache_get(store, cache_key)
  if (!is.null(cached)) {
    return(cached)
  }
  rel_key <- sprintf("datasets/%s/%s", dataset, filename)
  p <- local_path(rel_key, must_exist = TRUE)
  df <- as.data.frame(fst::read_fst(p))
  .store_cache_set(store, cache_key, df)
  df
}

#' Get Available Dataset Names
#'
#' Unified dual-mode accessor accepting either a [foundrStore()] object or a
#' legacy in-memory `data.frame` / named `list`.
#'
#' @param x A `foundr_store` object, a `data.frame` with a `dataset` column, or
#'   a named `list`/vector.
#'
#' @return Character vector of dataset names.
#' @export
get_dataset_names <- function(x) {
  if (is.null(x)) {
    return(character(0))
  }
  if (is_foundr_store(x)) {
    return(as.character(x$manifest$dataset))
  }
  if (is.data.frame(x)) {
    if ("dataset" %in% names(x)) {
      return(unique(as.character(x$dataset)))
    }
    return(character(0))
  }
  if (is.list(x) || is.atomic(x)) {
    nms <- names(x)
    return(if (!is.null(nms)) unique(nms) else character(0))
  }
  character(0)
}

#' Get Unique Statistical Term Names
#'
#' Unified dual-mode accessor accepting either a [foundrStore()] object or a
#' legacy in-memory `traitStats` `data.frame`.
#'
#' @param x A `foundr_store` object or a `data.frame` containing a `term`
#'   column.
#'
#' @return Character vector of unique statistical term names.
#' @export
get_order_terms <- function(x) {
  if (is.null(x)) {
    return(character(0))
  }
  if (is_foundr_store(x)) {
    return(as.character(x$terms_index))
  }
  if (is.data.frame(x) && ("term" %in% names(x))) {
    return(unique(as.character(x$term)))
  }
  character(0)
}

#' Get Time-Series Trait Index
#'
#' Unified dual-mode accessor returning the `foundr::timetraitsall()` table from
#' pinned `timetraits_index.rds` (for a `foundr_store`) or computed on demand
#' from a legacy in-memory `traitSignal` `data.frame`.
#'
#' @param x A `foundr_store` object or a legacy `traitSignal` `data.frame`.
#' @param datasets Optional character vector of dataset names to filter on.
#'
#' @return A `data.frame` of time traits (columns `dataset`, `trait`,
#'   `timetrait`), or `NULL` if no time traits are present.
#' @export
get_timetraits <- function(x, datasets = NULL) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is_foundr_store(x)) {
    tt <- x$timetraits_index
    if (is.null(tt) || !is.data.frame(tt) || !nrow(tt)) {
      return(NULL)
    }
    if (!is.null(datasets)) {
      tt <- tt[as.character(tt$dataset) %in% as.character(datasets), , drop = FALSE]
      if (!nrow(tt)) {
        return(NULL)
      }
    }
    rownames(tt) <- NULL
    return(as.data.frame(tt))
  }

  df <- x
  if (!is.null(datasets) && ("dataset" %in% names(df))) {
    df <- df[as.character(df$dataset) %in% as.character(datasets), , drop = FALSE]
  }
  if (!nrow(df)) {
    return(NULL)
  }
  res <- foundr::timetraitsall(df)
  if (is.null(res) || !nrow(res)) {
    return(NULL)
  }
  as.data.frame(res)
}

#' Get Trait Statistics Table
#'
#' Unified dual-mode accessor for `traitStats` supporting both lazy
#' `foundr_store` objects and legacy in-memory `data.frame` objects.
#'
#' @param x A `foundr_store` object or a legacy `traitStats` `data.frame`.
#' @param datasets Optional character vector of dataset names to include.
#' @param datatraits Optional character vector of `"dataset: trait"` names (or a
#'   `data.frame` with `dataset` and `trait` columns) to filter on.
#'
#' @return A `data.frame` of trait statistics.
#' @export
get_trait_stats <- function(x, datasets = NULL, datatraits = NULL) {
  if (is.null(x)) {
    return(NULL)
  }

  if (is_foundr_store(x)) {
    active_ds <- as.character(x$manifest$dataset)
    if (!is.null(datasets)) {
      active_ds <- intersect(active_ds, as.character(datasets))
    }

    if (!is.null(datatraits)) {
      pairs <- .parse_datatraits(datatraits)
      if (!nrow(pairs)) {
        return(data.frame())
      }
      target_ds <- if (all(is.na(pairs$dataset))) {
        active_ds
      } else {
        intersect(active_ds, unique(stats::na.omit(pairs$dataset)))
      }
      if (!length(target_ds)) {
        return(data.frame())
      }
      chunks <- lapply(target_ds, function(ds) {
        df <- .read_store_dataset_fst(x, ds, "Stats.fst")
        ds_traits <- unique(c(
          pairs$trait[!is.na(pairs$dataset) & pairs$dataset == ds],
          pairs$trait[is.na(pairs$dataset)]
        ))
        df[as.character(df$trait) %in% ds_traits, , drop = FALSE]
      })
      out <- as.data.frame(data.table::rbindlist(chunks, use.names = TRUE, fill = TRUE))
      rownames(out) <- NULL
      return(out)
    }

    if (!length(active_ds)) {
      return(data.frame())
    }
    chunks <- lapply(active_ds, function(ds) {
      .read_store_dataset_fst(x, ds, "Stats.fst")
    })
    out <- as.data.frame(data.table::rbindlist(chunks, use.names = TRUE, fill = TRUE))
    rownames(out) <- NULL
    return(out)
  }

  # Legacy in-memory data.frame
  df <- as.data.frame(x)
  if (!is.null(datasets) && ("dataset" %in% names(df))) {
    df <- df[as.character(df$dataset) %in% as.character(datasets), , drop = FALSE]
  }
  if (!is.null(datatraits)) {
    pairs <- .parse_datatraits(datatraits)
    df <- .filter_df_by_datatraits(df, pairs)
  }
  rownames(df) <- NULL
  df
}

#' Get Trait Signal Table
#'
#' Unified dual-mode accessor for `traitSignal`. When `x` is a `foundr_store`
#' and `datatraits` is provided, slices only the requested traits via
#' [read_fst_traits()] and `Signal_rows.fst`.
#'
#' @param x A `foundr_store` object or a legacy `traitSignal` `data.frame`.
#' @param datasets Optional character vector of dataset names to include.
#' @param datatraits Optional character vector of `"dataset: trait"` names (or a
#'   `data.frame` with `dataset` and `trait` columns) to filter on.
#'
#' @return A `data.frame` of trait signals.
#' @export
get_trait_signal <- function(x, datasets = NULL, datatraits = NULL) {
  if (is.null(x)) {
    return(NULL)
  }

  if (is_foundr_store(x)) {
    active_ds <- as.character(x$manifest$dataset)
    if (!is.null(datasets)) {
      active_ds <- intersect(active_ds, as.character(datasets))
    }

    if (!is.null(datatraits)) {
      pairs <- .parse_datatraits(datatraits)
      if (!nrow(pairs)) {
        return(data.frame())
      }
      target_ds <- if (all(is.na(pairs$dataset))) {
        active_ds
      } else {
        intersect(active_ds, unique(stats::na.omit(pairs$dataset)))
      }
      if (!length(target_ds)) {
        return(data.frame())
      }
      chunks <- lapply(target_ds, function(ds) {
        ds_traits <- unique(c(
          pairs$trait[!is.na(pairs$dataset) & pairs$dataset == ds],
          pairs$trait[is.na(pairs$dataset)]
        ))
        read_fst_traits(sprintf("datasets/%s/Signal.fst", ds), traits = ds_traits)
      })
      out <- as.data.frame(data.table::rbindlist(chunks, use.names = TRUE, fill = TRUE))
      rownames(out) <- NULL
      return(out)
    }

    if (!length(active_ds)) {
      return(data.frame())
    }
    chunks <- lapply(active_ds, function(ds) {
      .read_store_dataset_fst(x, ds, "Signal.fst")
    })
    out <- as.data.frame(data.table::rbindlist(chunks, use.names = TRUE, fill = TRUE))
    rownames(out) <- NULL
    return(out)
  }

  # Legacy in-memory data.frame
  df <- as.data.frame(x)
  if (!is.null(datasets) && ("dataset" %in% names(df))) {
    df <- df[as.character(df$dataset) %in% as.character(datasets), , drop = FALSE]
  }
  if (!is.null(datatraits)) {
    pairs <- .parse_datatraits(datatraits)
    df <- .filter_df_by_datatraits(df, pairs)
  }
  rownames(df) <- NULL
  df
}

#' Get Individual-Level Trait Data for Selected Traits
#'
#' Unified dual-mode accessor for `traitData`. When `x` is a `foundr_store`,
#' slices only the requested traits from each dataset's `Data.fst` using its
#' `Data_rows.fst` sidecar via [read_fst_traits()].
#'
#' @param x A `foundr_store` object or a legacy `traitData` `data.frame`.
#' @param datatraits Character vector of `"dataset: trait"` names (or a
#'   `data.frame` with `dataset` and `trait` columns).
#'
#' @return A `data.frame` of individual-level observations for `datatraits`.
#' @export
get_trait_data <- function(x, datatraits) {
  if (is.null(x)) {
    return(NULL)
  }

  pairs <- .parse_datatraits(datatraits)

  if (is_foundr_store(x)) {
    if (!nrow(pairs)) {
      return(data.frame())
    }
    active_ds <- as.character(x$manifest$dataset)
    target_ds <- if (all(is.na(pairs$dataset))) {
      active_ds
    } else {
      intersect(active_ds, unique(stats::na.omit(pairs$dataset)))
    }
    if (!length(target_ds)) {
      return(data.frame())
    }
    chunks <- lapply(target_ds, function(ds) {
      ds_traits <- unique(c(
        pairs$trait[!is.na(pairs$dataset) & pairs$dataset == ds],
        pairs$trait[is.na(pairs$dataset)]
      ))
      read_fst_traits(sprintf("datasets/%s/Data.fst", ds), traits = ds_traits)
    })
    out <- as.data.frame(data.table::rbindlist(chunks, use.names = TRUE, fill = TRUE))
    rownames(out) <- NULL
    return(out)
  }

  # Legacy in-memory data.frame
  df <- as.data.frame(x)
  out <- .filter_df_by_datatraits(df, pairs)
  rownames(out) <- NULL
  out
}

#' Get Per-Dataset WGCNA Module Structure
#'
#' Unified dual-mode accessor for `traitModule`. Lazily loads
#' `datasets/<dataset>/Module.rds` when `x` is a `foundr_store`, or extracts
#' `x[[dataset]]` from a legacy named `list`.
#'
#' @param x A `foundr_store` object or a legacy named `list` of WGCNA modules.
#' @param dataset Character scalar; dataset key.
#'
#' @return The WGCNA module object for `dataset`, or `NULL` if unavailable.
#' @export
get_trait_module <- function(x, dataset) {
  if (is.null(x) || is.null(dataset) || !length(dataset) || is.na(dataset[1L])) {
    return(NULL)
  }
  ds <- as.character(dataset[1L])

  if (is_foundr_store(x)) {
    row_idx <- which(as.character(x$manifest$dataset) == ds)
    if (!length(row_idx)) {
      return(NULL)
    }
    if ("has_module" %in% names(x$manifest) && !isTRUE(as.logical(x$manifest$has_module[row_idx[1L]]))) {
      return(NULL)
    }
    cache_key <- paste0(ds, "/Module.rds")
    cached <- .store_cache_get(x, cache_key)
    if (!is.null(cached)) {
      return(cached)
    }
    mod_path <- local_path(sprintf("datasets/%s/Module.rds", ds), must_exist = FALSE)
    if (is.null(mod_path)) {
      return(NULL)
    }
    mod <- readRDS(mod_path)
    .store_cache_set(x, cache_key, mod)
    return(mod)
  }

  if (is.list(x) && (ds %in% names(x))) {
    return(x[[ds]])
  }
  NULL
}
