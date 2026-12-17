#' Sanitize a data frame prior to writing with fst::write_fst
#' @keywords internal
#' @noRd
.sanitize_for_fst <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (col in names(df)) {
    v <- df[[col]]
    if (col %in% c("dataset", "trait", "term")) {
      v <- as.character(v)
    }
    if (!is.null(names(v))) {
      names(v) <- NULL
    }
    df[[col]] <- v
  }
  rownames(df) <- NULL
  df
}

#' Build a Standardized FounderData FST Store
#'
#' Converts harmonized `traitData`, `traitSignal`, `traitStats` (and optional
#' `traitModule`, `datasets` titles, and `help.md`) into the standard Founder
#' study prefix directory layout:
#' - Root pinned metadata: `manifest.csv`, `datasets.rds`, `terms_index.rds`,
#'   `timetraits_index.rds`, and optional `help.md`.
#' - Per-dataset files under `datasets/<Dataset>/`: `Data.fst`, `Data_rows.fst`,
#'   `Signal.fst`, `Signal_rows.fst`, `Stats.fst`, and optional `Module.rds`.
#'
#' @param traitData Data frame of individual-level observations with `dataset`
#'   and `trait` columns.
#' @param traitSignal Data frame of trait signals with `dataset` and `trait`
#'   columns.
#' @param traitStats Data frame of trait statistics with `dataset`, `trait`,
#'   and `term` columns.
#' @param out_dir Character scalar; output directory for the FST store.
#' @param traitModule Optional named list of per-dataset WGCNA module objects.
#' @param datasets Optional named character vector or list mapping dataset keys
#'   to display titles.
#' @param help_path Optional path to a `help.md` file to copy into `out_dir`.
#' @param compress Numeric compression level (0–100) passed to
#'   [fst::write_fst()].
#'
#' @return Invisibly returns the `manifest` `data.frame` written to
#'   `manifest.csv`.
#' @export
foundr_build_fst_store <- function(traitData,
                                   traitSignal,
                                   traitStats,
                                   out_dir,
                                   traitModule = NULL,
                                   datasets = NULL,
                                   help_path = NULL,
                                   compress = 50) {
  for (nm in c("traitData", "traitSignal", "traitStats")) {
    obj <- get(nm)
    if (!is.data.frame(obj)) {
      stop(sprintf("`%s` must be a data.frame.", nm), call. = FALSE)
    }
    if (!all(c("dataset", "trait") %in% names(obj))) {
      stop(sprintf("`%s` must contain 'dataset' and 'trait' columns.", nm), call. = FALSE)
    }
  }

  td <- .sanitize_for_fst(traitData)
  tsig <- .sanitize_for_fst(traitSignal)
  tst <- .sanitize_for_fst(traitStats)

  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }
  ds_root <- file.path(out_dir, "datasets")
  if (!dir.exists(ds_root)) {
    dir.create(ds_root, recursive = TRUE, showWarnings = FALSE)
  }

  discovered_ds <- unique(c(
    as.character(tst$dataset),
    as.character(tsig$dataset),
    as.character(td$dataset)
  ))
  discovered_ds <- discovered_ds[!is.na(discovered_ds) & nzchar(discovered_ds)]

  if (!is.null(datasets) && !is.null(names(datasets))) {
    ordered_ds <- c(
      intersect(names(datasets), discovered_ds),
      setdiff(discovered_ds, names(datasets))
    )
  } else {
    ordered_ds <- discovered_ds
  }

  manifest_rows <- lapply(ordered_ds, function(ds) {
    ds_dir <- file.path(ds_root, ds)
    if (!dir.exists(ds_dir)) {
      dir.create(ds_dir, recursive = TRUE, showWarnings = FALSE)
    }

    # Data.fst + Data_rows.fst
    sub_data <- td[td$dataset == ds, , drop = FALSE]
    if (nrow(sub_data)) {
      sub_data <- sub_data[order(sub_data$trait), , drop = FALSE]
      rownames(sub_data) <- NULL
    }
    data_fst <- file.path(ds_dir, "Data.fst")
    fst::write_fst(sub_data, path = data_fst, compress = compress)
    create_fst_rows_index(data_fst, key_col = "trait", compress = compress)

    # Signal.fst + Signal_rows.fst
    sub_sig <- tsig[tsig$dataset == ds, , drop = FALSE]
    if (nrow(sub_sig)) {
      sub_sig <- sub_sig[order(sub_sig$trait), , drop = FALSE]
      rownames(sub_sig) <- NULL
    }
    sig_fst <- file.path(ds_dir, "Signal.fst")
    fst::write_fst(sub_sig, path = sig_fst, compress = compress)
    create_fst_rows_index(sig_fst, key_col = "trait", compress = compress)

    # Stats.fst (sorted by term, p.value if present)
    sub_stats <- tst[tst$dataset == ds, , drop = FALSE]
    if (nrow(sub_stats)) {
      if (all(c("term", "p.value") %in% names(sub_stats))) {
        ord <- order(sub_stats$term, sub_stats$p.value, na.last = TRUE)
        sub_stats <- sub_stats[ord, , drop = FALSE]
      } else if ("term" %in% names(sub_stats)) {
        sub_stats <- sub_stats[order(sub_stats$term, na.last = TRUE), , drop = FALSE]
      }
      rownames(sub_stats) <- NULL
    }
    stats_fst <- file.path(ds_dir, "Stats.fst")
    fst::write_fst(sub_stats, path = stats_fst, compress = compress)

    # Optional Module.rds
    has_mod <- !is.null(traitModule) &&
      is.list(traitModule) &&
      (ds %in% names(traitModule)) &&
      !is.null(traitModule[[ds]])
    if (has_mod) {
      saveRDS(traitModule[[ds]], file = file.path(ds_dir, "Module.rds"))
    }

    n_traits <- length(unique(c(sub_stats$trait, sub_sig$trait, sub_data$trait)))

    data.frame(
      dataset = ds,
      n_data_rows = as.integer(nrow(sub_data)),
      n_signal_rows = as.integer(nrow(sub_sig)),
      n_stats_rows = as.integer(nrow(sub_stats)),
      n_traits = as.integer(n_traits),
      has_data = nrow(sub_data) > 0L,
      has_signal = nrow(sub_sig) > 0L,
      has_stats = nrow(sub_stats) > 0L,
      has_module = isTRUE(has_mod),
      stringsAsFactors = FALSE
    )
  })

  manifest <- if (length(manifest_rows)) {
    as.data.frame(data.table::rbindlist(manifest_rows, use.names = TRUE))
  } else {
    data.frame(
      dataset = character(0),
      n_data_rows = integer(0),
      n_signal_rows = integer(0),
      n_stats_rows = integer(0),
      n_traits = integer(0),
      has_data = logical(0),
      has_signal = logical(0),
      has_stats = logical(0),
      has_module = logical(0),
      stringsAsFactors = FALSE
    )
  }

  utils::write.csv(manifest, file = file.path(out_dir, "manifest.csv"), row.names = FALSE)

  # datasets.rds
  datasets_meta <- if (is.null(datasets)) {
    stats::setNames(ordered_ds, ordered_ds)
  } else if (!is.null(names(datasets))) {
    res <- datasets[intersect(ordered_ds, names(datasets))]
    missing_ds <- setdiff(ordered_ds, names(res))
    if (length(missing_ds)) {
      res <- c(res, stats::setNames(missing_ds, missing_ds))
    }
    res[ordered_ds]
  } else {
    stats::setNames(as.character(datasets), ordered_ds)
  }
  saveRDS(datasets_meta, file = file.path(out_dir, "datasets.rds"))

  # terms_index.rds
  terms_index <- if ("term" %in% names(tst)) {
    unique(as.character(tst$term))
  } else {
    character(0)
  }
  saveRDS(terms_index, file = file.path(out_dir, "terms_index.rds"))

  # timetraits_index.rds
  tt_index <- if (nrow(tsig)) {
    foundr::timetraitsall(tsig)
  } else {
    NULL
  }
  saveRDS(tt_index, file = file.path(out_dir, "timetraits_index.rds"))

  # Optional help.md
  if (!is.null(help_path) && nzchar(help_path)) {
    if (!file.exists(help_path)) {
      stop("`help_path` not found: ", help_path, call. = FALSE)
    }
    file.copy(help_path, file.path(out_dir, "help.md"), overwrite = TRUE)
  }

  invisible(manifest)
}
