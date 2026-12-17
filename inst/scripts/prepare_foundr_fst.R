#!/usr/bin/env Rscript
# Generic CLI wrapper to convert harmonized Founder RDS files into an FST store.
# Usage:
#   Rscript prepare_foundr_fst.R \
#     --input path/to/harmonized_rds \
#     --output staging/<StudyPrefix> \
#     [--datasets ds1,ds2] \
#     [--compress 50] \
#     [--help-path path/to/help.md] \
#     [--dry-run]

parse_cli_args <- function(args) {
  opts <- list(
    input = NULL,
    output = NULL,
    datasets = NULL,
    compress = 50,
    help_path = NULL,
    dry_run = FALSE
  )

  i <- 1L
  while (i <= length(args)) {
    arg <- args[i]
    if (arg %in% c("--dry-run", "-n")) {
      opts$dry_run <- TRUE
      i <- i + 1L
    } else if (arg %in% c("--input", "--input-dir", "-i")) {
      i <- i + 1L
      opts$input <- args[i]
      i <- i + 1L
    } else if (arg %in% c("--output", "--output-dir", "-o")) {
      i <- i + 1L
      opts$output <- args[i]
      i <- i + 1L
    } else if (arg %in% c("--datasets", "-d")) {
      i <- i + 1L
      raw <- trimws(strsplit(args[i], ",", fixed = TRUE)[[1]])
      opts$datasets <- unique(raw[nzchar(raw)])
      i <- i + 1L
    } else if (arg %in% c("--compress", "-c")) {
      i <- i + 1L
      opts$compress <- as.numeric(args[i])
      i <- i + 1L
    } else if (arg %in% c("--help-path")) {
      i <- i + 1L
      opts$help_path <- args[i]
      i <- i + 1L
    } else if (arg %in% c("--help", "-h")) {
      cat(
        "Usage: Rscript prepare_foundr_fst.R --input <dir> --output <dir>",
        "[--datasets ds1,ds2] [--compress 50] [--help-path file] [--dry-run]\n"
      )
      quit(status = 0L)
    } else {
      stop("Unknown argument: ", arg, call. = FALSE)
    }
  }

  if (is.null(opts$input) || !nzchar(opts$input)) {
    stop("Missing required --input <dir> argument.", call. = FALSE)
  }
  if (is.null(opts$output) || !nzchar(opts$output)) {
    stop("Missing required --output <dir> argument.", call. = FALSE)
  }
  opts
}

find_single_rds <- function(dir_path, suffix, required = TRUE) {
  files <- list.files(dir_path, pattern = paste0(suffix, "\\.rds$"), full.names = TRUE)
  if (!length(files)) {
    if (required) {
      stop(sprintf("No *%s.rds file found in '%s'.", suffix, dir_path), call. = FALSE)
    }
    return(NULL)
  }
  if (length(files) > 1L) {
    warning(
      sprintf("Multiple *%s.rds files found in '%s'; using '%s'.", suffix, dir_path, basename(files[1L])),
      call. = FALSE
    )
  }
  files[1L]
}

main <- function() {
  opts <- parse_cli_args(commandArgs(trailingOnly = TRUE))

  if (!dir.exists(opts$input)) {
    stop("Input directory does not exist: ", opts$input, call. = FALSE)
  }

  data_rds <- find_single_rds(opts$input, "Data", required = TRUE)
  signal_rds <- find_single_rds(opts$input, "Signal", required = TRUE)
  stats_rds <- find_single_rds(opts$input, "Stats", required = TRUE)
  module_rds <- find_single_rds(opts$input, "Module", required = FALSE)
  datasets_rds <- file.path(opts$input, "datasets.rds")
  if (!file.exists(datasets_rds)) {
    datasets_rds <- NULL
  }
  help_md <- opts$help_path
  if (is.null(help_md)) {
    candidate_help <- file.path(opts$input, "help.md")
    if (file.exists(candidate_help)) {
      help_md <- candidate_help
    }
  }

  message("[prepare_foundr_fst] Input dir:  ", opts$input)
  message("[prepare_foundr_fst] Output dir: ", opts$output)
  message("[prepare_foundr_fst] Data RDS:   ", data_rds)
  message("[prepare_foundr_fst] Signal RDS: ", signal_rds)
  message("[prepare_foundr_fst] Stats RDS:  ", stats_rds)
  message("[prepare_foundr_fst] Module RDS: ", if (is.null(module_rds)) "<none>" else module_rds)
  message(
    "[prepare_foundr_fst] Datasets:   ",
    if (is.null(opts$datasets)) "<all>" else paste(opts$datasets, collapse = ", ")
  )

  if (isTRUE(opts$dry_run)) {
    message("[prepare_foundr_fst] Dry run complete; no files written.")
    return(invisible(NULL))
  }

  traitData <- readRDS(data_rds)
  traitSignal <- readRDS(signal_rds)
  traitStats <- readRDS(stats_rds)
  traitModule <- if (!is.null(module_rds)) readRDS(module_rds) else NULL
  datasets_meta <- if (!is.null(datasets_rds)) readRDS(datasets_rds) else NULL

  if (!is.null(opts$datasets)) {
    traitData <- traitData[as.character(traitData$dataset) %in% opts$datasets, , drop = FALSE]
    traitSignal <- traitSignal[as.character(traitSignal$dataset) %in% opts$datasets, , drop = FALSE]
    traitStats <- traitStats[as.character(traitStats$dataset) %in% opts$datasets, , drop = FALSE]
    if (!is.null(traitModule) && is.list(traitModule)) {
      traitModule <- traitModule[intersect(names(traitModule), opts$datasets)]
    }
    if (!is.null(datasets_meta) && !is.null(names(datasets_meta))) {
      datasets_meta <- datasets_meta[intersect(names(datasets_meta), opts$datasets)]
    }
  }

  manifest <- FounderData::foundr_build_fst_store(
    traitData = traitData,
    traitSignal = traitSignal,
    traitStats = traitStats,
    out_dir = opts$output,
    traitModule = traitModule,
    datasets = datasets_meta,
    help_path = help_md,
    compress = opts$compress
  )

  message(sprintf("[prepare_foundr_fst] Built store for %d dataset(s).", nrow(manifest)))
  invisible(manifest)
}

if (sys.nframe() == 0L) {
  main()
}
