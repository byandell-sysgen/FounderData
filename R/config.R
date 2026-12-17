# Package-private environment for cached configuration
.foundr_cfg_env <- new.env(parent = emptyenv())

#' Parse a logical environment variable
#' @keywords internal
#' @noRd
.parse_bool_env <- function(name, default) {
  raw <- trimws(Sys.getenv(name, unset = ""))
  if (!nzchar(raw)) {
    return(default)
  }
  val <- tolower(raw)
  if (val %in% c("true", "t", "1", "yes", "y")) {
    return(TRUE)
  }
  if (val %in% c("false", "f", "0", "no", "n")) {
    return(FALSE)
  }
  stop(
    sprintf(
      "Invalid boolean value for %s: '%s'. Expected one of true/false/1/0/yes/no.",
      name, raw
    ),
    call. = FALSE
  )
}

#' Parse a numeric environment variable
#' @keywords internal
#' @noRd
.parse_num_env <- function(name, default, min_val = 0, allow_zero = TRUE) {
  raw <- trimws(Sys.getenv(name, unset = ""))
  if (!nzchar(raw)) {
    return(default)
  }
  val <- suppressWarnings(as.numeric(raw))
  valid <- !is.na(val) && is.finite(val) &&
    (if (allow_zero) val >= min_val else val > min_val)
  if (!valid) {
    op <- if (allow_zero) ">=" else ">"
    stop(
      sprintf(
        "Invalid numeric value for %s: '%s'. Expected a finite number %s %s.",
        name, raw, op, min_val
      ),
      call. = FALSE
    )
  }
  val
}

#' Normalize an S3 prefix string
#' @keywords internal
#' @noRd
.normalize_s3_prefix <- function(prefix) {
  p <- trimws(as.character(prefix %||% ""))
  p <- gsub("\\\\", "/", p)
  p <- sub("^/+", "", p)
  p <- sub("/+$", "", p)
  if (!nzchar(p)) {
    return("")
  }
  paste0(p, "/")
}

#' Null-coalescing operator
#' @keywords internal
#' @noRd
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Parse comma-separated subset specification
#' @keywords internal
#' @noRd
.parse_subset_env <- function(raw) {
  raw <- trimws(as.character(raw %||% ""))
  if (!nzchar(raw)) {
    return(character(0))
  }
  parts <- trimws(strsplit(raw, ",", fixed = TRUE)[[1]])
  unique(parts[nzchar(parts)])
}

#' Resolve FounderData configuration from environment variables
#' @keywords internal
#' @noRd
.resolve_config <- function(quiet = FALSE) {
  backend <- tolower(trimws(Sys.getenv("FOUNDER_DATA_BACKEND", unset = "local")))
  if (!nzchar(backend)) {
    backend <- "local"
  }
  valid_backends <- c("local", "s3")
  if (!(backend %in% valid_backends)) {
    stop(
      sprintf(
        "Invalid FOUNDER_DATA_BACKEND: '%s'. Must be one of: %s.",
        backend, paste(valid_backends, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  data_root <- trimws(Sys.getenv("FOUNDER_DATA_ROOT", unset = "."))
  if (!nzchar(data_root)) {
    data_root <- "."
  }

  s3_bucket <- trimws(Sys.getenv("FOUNDER_S3_BUCKET", unset = ""))
  if (identical(backend, "s3") && !nzchar(s3_bucket)) {
    stop(
      "FOUNDER_S3_BUCKET must be set when FOUNDER_DATA_BACKEND is 's3'.",
      call. = FALSE
    )
  }

  s3_prefix <- .normalize_s3_prefix(Sys.getenv("FOUNDER_S3_PREFIX", unset = ""))
  s3_endpoint <- trimws(Sys.getenv("FOUNDER_S3_ENDPOINT", unset = ""))

  s3_region <- trimws(Sys.getenv("FOUNDER_S3_REGION", unset = ""))
  if (!nzchar(s3_region)) {
    s3_region <- trimws(Sys.getenv("AWS_DEFAULT_REGION", unset = ""))
  }
  if (!nzchar(s3_region)) {
    s3_region <- "us-east-1"
  }

  s3_force_path_style <- .parse_bool_env("FOUNDER_S3_FORCE_PATH_STYLE", TRUE)

  cache_dir <- trimws(Sys.getenv("FOUNDER_CACHE_DIR", unset = ""))
  if (!nzchar(cache_dir)) {
    cache_dir <- file.path(tempdir(), "foundr_cache")
  }

  cache_max_gb <- .parse_num_env(
    "FOUNDER_CACHE_MAX_GB",
    default = 10,
    min_val = 0,
    allow_zero = FALSE
  )

  etag_check_mode <- tolower(trimws(Sys.getenv("FOUNDER_ETAG_CHECK_MODE", unset = "on_stale")))
  if (!nzchar(etag_check_mode)) {
    etag_check_mode <- "on_stale"
  }
  valid_etag_modes <- c("never", "on_stale", "always")
  if (!(etag_check_mode %in% valid_etag_modes)) {
    stop(
      sprintf(
        "Invalid FOUNDER_ETAG_CHECK_MODE: '%s'. Must be one of: %s.",
        etag_check_mode, paste(valid_etag_modes, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  etag_check_ttl_seconds <- .parse_num_env(
    "FOUNDER_ETAG_CHECK_TTL_SECONDS",
    default = 600,
    min_val = 0,
    allow_zero = TRUE
  )

  prewarm <- .parse_bool_env("FOUNDER_PREWARM", TRUE)

  future_workers_num <- .parse_num_env(
    "FOUNDER_FUTURE_WORKERS",
    default = 4,
    min_val = 1,
    allow_zero = TRUE
  )
  future_workers <- as.integer(floor(future_workers_num))

  data_subset <- .parse_subset_env(Sys.getenv("FOUNDER_DATA_SUBSET", unset = ""))

  aws_creds_present <- nzchar(Sys.getenv("AWS_ACCESS_KEY_ID", unset = "")) &&
    nzchar(Sys.getenv("AWS_SECRET_ACCESS_KEY", unset = ""))

  cfg <- structure(
    list(
      backend = backend,
      data_root = data_root,
      s3_bucket = s3_bucket,
      s3_prefix = s3_prefix,
      s3_endpoint = s3_endpoint,
      s3_region = s3_region,
      s3_force_path_style = s3_force_path_style,
      cache_dir = cache_dir,
      cache_max_gb = cache_max_gb,
      etag_check_mode = etag_check_mode,
      etag_check_ttl_seconds = etag_check_ttl_seconds,
      prewarm = prewarm,
      future_workers = future_workers,
      data_subset = data_subset,
      aws_credentials_configured = aws_creds_present
    ),
    class = "foundr_config"
  )

  if (!isTRUE(quiet) && !isTRUE(getOption("FounderData.quiet", FALSE))) {
    .log_config_summary(cfg)
  }

  cfg
}

#' Emit secret-safe startup configuration summary
#' @keywords internal
#' @noRd
.log_config_summary <- function(cfg) {
  subset_str <- if (length(cfg$data_subset)) {
    paste(cfg$data_subset, collapse = ", ")
  } else {
    "<all>"
  }

  if (identical(cfg$backend, "s3")) {
    endpoint_str <- if (nzchar(cfg$s3_endpoint)) cfg$s3_endpoint else "<aws-default>"
    message(sprintf(
      paste0(
        "[FounderData] backend=s3 bucket=%s prefix=%s region=%s endpoint=%s ",
        "path_style=%s cache_dir=%s cache_max_gb=%s etag_mode=%s ttl=%ss ",
        "prewarm=%s workers=%d subset=%s aws_creds=%s"
      ),
      cfg$s3_bucket,
      if (nzchar(cfg$s3_prefix)) cfg$s3_prefix else "<root>",
      cfg$s3_region,
      endpoint_str,
      cfg$s3_force_path_style,
      cfg$cache_dir,
      cfg$cache_max_gb,
      cfg$etag_check_mode,
      cfg$etag_check_ttl_seconds,
      cfg$prewarm,
      cfg$future_workers,
      subset_str,
      cfg$aws_credentials_configured
    ))
  } else {
    message(sprintf(
      "[FounderData] backend=local data_root=%s prewarm=%s subset=%s",
      cfg$data_root,
      cfg$prewarm,
      subset_str
    ))
  }
}

#' Get FounderData Runtime Configuration
#'
#' Resolves and caches `FOUNDER_*` and `AWS_*` environment variables once per
#' R session. On first resolution (or after [foundr_config_refresh()]), emits a
#' secret-safe summary via [base::message()] without ever printing
#' `AWS_ACCESS_KEY_ID` or `AWS_SECRET_ACCESS_KEY`.
#'
#' @param quiet Logical; if `TRUE`, suppress the startup configuration message.
#'
#' @return A list of class `"foundr_config"` containing resolved backend, S3,
#'   cache, ETag freshness, prewarm, worker, and dataset subset settings.
#' @export
foundr_config <- function(quiet = FALSE) {
  if (!exists("config", envir = .foundr_cfg_env, inherits = FALSE)) {
    .foundr_cfg_env$config <- .resolve_config(quiet = quiet)
  }
  .foundr_cfg_env$config
}

#' Refresh Cached FounderData Runtime Configuration
#'
#' Clears the cached configuration in `.foundr_cfg_env` and re-reads all
#' `FOUNDER_*` and `AWS_*` environment variables.
#'
#' @param quiet Logical; if `TRUE`, suppress the configuration summary message.
#'
#' @return A freshly resolved list of class `"foundr_config"`.
#' @export
foundr_config_refresh <- function(quiet = FALSE) {
  if (exists("config", envir = .foundr_cfg_env, inherits = FALSE)) {
    rm("config", envir = .foundr_cfg_env)
  }
  foundr_config(quiet = quiet)
}

#' Print method for foundr_config
#'
#' @param x A `foundr_config` object returned by [foundr_config()].
#' @param ... Unused.
#'
#' @return Invisibly returns `x`.
#' @export
print.foundr_config <- function(x, ...) {
  cat("<foundr_config>\n")
  cat("  backend:              ", x$backend, "\n", sep = "")
  if (identical(x$backend, "local")) {
    cat("  data_root:            ", x$data_root, "\n", sep = "")
  } else {
    cat("  s3_bucket:            ", x$s3_bucket, "\n", sep = "")
    cat("  s3_prefix:            ", if (nzchar(x$s3_prefix)) x$s3_prefix else "<root>", "\n", sep = "")
    cat("  s3_region:            ", x$s3_region, "\n", sep = "")
    cat("  s3_endpoint:          ", if (nzchar(x$s3_endpoint)) x$s3_endpoint else "<aws-default>", "\n", sep = "")
    cat("  s3_force_path_style:  ", x$s3_force_path_style, "\n", sep = "")
    cat("  cache_dir:            ", x$cache_dir, "\n", sep = "")
    cat("  cache_max_gb:         ", x$cache_max_gb, "\n", sep = "")
    cat("  etag_check_mode:      ", x$etag_check_mode, "\n", sep = "")
    cat("  etag_check_ttl_sec:   ", x$etag_check_ttl_seconds, "\n", sep = "")
  }
  cat("  prewarm:              ", x$prewarm, "\n", sep = "")
  cat("  future_workers:       ", x$future_workers, "\n", sep = "")
  cat(
    "  data_subset:          ",
    if (length(x$data_subset)) paste(x$data_subset, collapse = ", ") else "<all>",
    "\n",
    sep = ""
  )
  invisible(x)
}
