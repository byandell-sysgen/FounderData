# Hermetic offline test suite for FounderData

# Helper to build a synthetic multi-dataset fixture with optional time traits & modules
make_synthetic_fixture <- function(include_time = TRUE, include_module = TRUE) {
  strains <- c("B6", "AJ", "129", "NOD")
  sexes <- c("F", "M")
  conds <- c("Control", "HighFat")

  make_ds_data <- function(ds, traits) {
    grid <- expand.grid(
      strain = strains,
      sex = sexes,
      condition = conds,
      trait = traits,
      stringsAsFactors = FALSE
    )
    grid$dataset <- ds
    grid$animal <- paste0(ds, "_", seq_len(nrow(grid)))
    set.seed(if (ds == "Physio") 101L else 202L)
    grid$value <- round(stats::rnorm(nrow(grid), mean = 10, sd = 2), 4)
    grid[, c("dataset", "strain", "sex", "animal", "condition", "trait", "value")]
  }

  physio_traits <- if (include_time) {
    c("glucose", "insulin", "bw_4wk", "bw_8wk")
  } else {
    c("glucose", "insulin")
  }
  liver_traits <- c("geneA", "geneB", "geneC")

  traitData <- rbind(
    make_ds_data("Physio", physio_traits),
    make_ds_data("Liver", liver_traits)
  )
  rownames(traitData) <- NULL

  make_ds_signal <- function(ds, traits) {
    grid <- expand.grid(
      strain = strains,
      sex = sexes,
      condition = conds,
      trait = traits,
      stringsAsFactors = FALSE
    )
    grid$dataset <- ds
    set.seed(if (ds == "Physio") 303L else 404L)
    grid$signal <- round(stats::rnorm(nrow(grid)), 4)
    grid$cellmean <- round(grid$signal + 0.5, 4)
    grid[, c("dataset", "trait", "strain", "sex", "condition", "signal", "cellmean")]
  }

  traitSignal <- rbind(
    make_ds_signal("Physio", physio_traits),
    make_ds_signal("Liver", liver_traits)
  )
  rownames(traitSignal) <- NULL

  make_ds_stats <- function(ds, traits) {
    terms <- c("signal", "strain", "condition", "rawSD")
    grid <- expand.grid(trait = traits, term = terms, stringsAsFactors = FALSE)
    grid$dataset <- ds
    set.seed(if (ds == "Physio") 505L else 606L)
    grid$SD <- round(stats::runif(nrow(grid), 0.1, 2.5), 4)
    grid$p.value <- ifelse(grid$term == "rawSD", NA_real_, round(stats::runif(nrow(grid), 1e-6, 0.5), 6))
    grid[, c("dataset", "trait", "term", "SD", "p.value")]
  }

  traitStats <- rbind(
    make_ds_stats("Physio", physio_traits),
    make_ds_stats("Liver", liver_traits)
  )
  rownames(traitStats) <- NULL

  traitModule <- if (include_module) {
    list(
      Liver = list(
        modules = data.frame(trait = liver_traits, module = c("blue", "blue", "turquoise"), stringsAsFactors = FALSE),
        kME = matrix(c(0.9, 0.8, 0.1, 0.2, 0.1, 0.95), nrow = 3)
      )
    )
  } else {
    NULL
  }

  datasets <- c(Physio = "Physiology Traits", Liver = "Liver Expression")

  list(
    traitData = traitData,
    traitSignal = traitSignal,
    traitStats = traitStats,
    traitModule = traitModule,
    datasets = datasets
  )
}

# Helper to run code with clean FOUNDER_* / AWS_* environment
with_clean_founder_env <- function(overrides = list(), code) {
  defaults <- c(
    FOUNDER_DATA_BACKEND = NA_character_,
    FOUNDER_DATA_ROOT = NA_character_,
    FOUNDER_S3_BUCKET = NA_character_,
    FOUNDER_S3_PREFIX = NA_character_,
    FOUNDER_S3_ENDPOINT = NA_character_,
    FOUNDER_S3_REGION = NA_character_,
    FOUNDER_S3_FORCE_PATH_STYLE = NA_character_,
    FOUNDER_CACHE_DIR = NA_character_,
    FOUNDER_CACHE_MAX_GB = NA_character_,
    FOUNDER_ETAG_CHECK_MODE = NA_character_,
    FOUNDER_ETAG_CHECK_TTL_SECONDS = NA_character_,
    FOUNDER_PREWARM = NA_character_,
    FOUNDER_FUTURE_WORKERS = NA_character_,
    FOUNDER_DATA_SUBSET = NA_character_,
    AWS_DEFAULT_REGION = NA_character_,
    AWS_ACCESS_KEY_ID = NA_character_,
    AWS_SECRET_ACCESS_KEY = NA_character_
  )
  env_vars <- utils::modifyList(as.list(defaults), overrides)
  withr::with_envvar(env_vars, {
    on.exit(foundr_config_refresh(quiet = TRUE), add = TRUE)
    force(code)
  })
}

# 1. Config tests -------------------------------------------------------------

test_that("foundr_config() resolves defaults and env var overrides", {
  with_clean_founder_env(list(), {
    cfg <- foundr_config_refresh(quiet = TRUE)
    expect_s3_class(cfg, "foundr_config")
    expect_identical(cfg$backend, "local")
    expect_identical(cfg$data_root, ".")
    expect_identical(cfg$s3_region, "us-east-1")
    expect_true(cfg$s3_force_path_style)
    expect_equal(cfg$cache_max_gb, 10)
    expect_identical(cfg$etag_check_mode, "on_stale")
    expect_equal(cfg$etag_check_ttl_seconds, 600)
    expect_true(cfg$prewarm)
    expect_identical(cfg$future_workers, 4L)
    expect_identical(cfg$data_subset, character(0))
  })

  with_clean_founder_env(
    list(
      FOUNDER_DATA_BACKEND = "s3",
      FOUNDER_S3_BUCKET = "shared-bucket",
      FOUNDER_S3_PREFIX = "/MyStudy",
      FOUNDER_S3_ENDPOINT = "https://s3.example.org",
      AWS_DEFAULT_REGION = "us-west-2",
      FOUNDER_S3_FORCE_PATH_STYLE = "false",
      FOUNDER_CACHE_MAX_GB = "2.5",
      FOUNDER_ETAG_CHECK_MODE = "never",
      FOUNDER_ETAG_CHECK_TTL_SECONDS = "120",
      FOUNDER_PREWARM = "false",
      FOUNDER_FUTURE_WORKERS = "2",
      FOUNDER_DATA_SUBSET = " Physio , Liver , Physio "
    ),
    {
      cfg <- foundr_config_refresh(quiet = TRUE)
      expect_identical(cfg$backend, "s3")
      expect_identical(cfg$s3_bucket, "shared-bucket")
      expect_identical(cfg$s3_prefix, "MyStudy/")
      expect_identical(cfg$s3_endpoint, "https://s3.example.org")
      expect_identical(cfg$s3_region, "us-west-2")
      expect_false(cfg$s3_force_path_style)
      expect_equal(cfg$cache_max_gb, 2.5)
      expect_identical(cfg$etag_check_mode, "never")
      expect_equal(cfg$etag_check_ttl_seconds, 120)
      expect_false(cfg$prewarm)
      expect_identical(cfg$future_workers, 2L)
      expect_identical(cfg$data_subset, c("Physio", "Liver"))
    }
  )
})

test_that("foundr_config() validates invalid enums and never logs AWS secrets", {
  with_clean_founder_env(list(FOUNDER_DATA_BACKEND = "gcs"), {
    expect_error(foundr_config_refresh(quiet = TRUE), "Invalid FOUNDER_DATA_BACKEND")
  })

  with_clean_founder_env(list(FOUNDER_DATA_BACKEND = "s3"), {
    expect_error(foundr_config_refresh(quiet = TRUE), "FOUNDER_S3_BUCKET must be set")
  })

  with_clean_founder_env(list(FOUNDER_ETAG_CHECK_MODE = "sometimes"), {
    expect_error(foundr_config_refresh(quiet = TRUE), "Invalid FOUNDER_ETAG_CHECK_MODE")
  })

  secret_key <- "SUPER_SECRET_KEY_VALUE_99999"
  access_id <- "AKIA_FAKE_ACCESS_ID_12345"
  with_clean_founder_env(
    list(
      FOUNDER_DATA_BACKEND = "s3",
      FOUNDER_S3_BUCKET = "shared-bucket",
      AWS_ACCESS_KEY_ID = access_id,
      AWS_SECRET_ACCESS_KEY = secret_key
    ),
    {
      msgs <- testthat::capture_messages(foundr_config_refresh(quiet = FALSE))
      combined <- paste(msgs, collapse = "\n")
      expect_true(grepl("backend=s3", combined))
      expect_false(grepl(secret_key, combined, fixed = TRUE))
      expect_false(grepl(access_id, combined, fixed = TRUE))
    }
  )
})

# 2. Local backend & path traversal tests -------------------------------------

test_that("local_path() and data_exists() resolve local files and reject traversal", {
  tmp_root <- withr::local_tempdir()
  dir.create(file.path(tmp_root, "datasets", "Physio"), recursive = TRUE)
  f_path <- file.path(tmp_root, "datasets", "Physio", "Stats.fst")
  writeLines("stub", f_path)

  with_clean_founder_env(
    list(FOUNDER_DATA_BACKEND = "local", FOUNDER_DATA_ROOT = tmp_root),
    {
      foundr_config_refresh(quiet = TRUE)
      expect_true(data_exists("datasets/Physio/Stats.fst"))
      expect_false(data_exists("datasets/Physio/Missing.fst"))

      resolved <- local_path("datasets/Physio/Stats.fst")
      expect_true(file.exists(resolved))
      expect_null(local_path("datasets/Physio/Missing.fst", must_exist = FALSE))
      expect_error(local_path("datasets/Physio/Missing.fst", must_exist = TRUE), "not found")

      expect_error(local_path("../outside.txt"), "path traversal")
      expect_error(local_path("datasets/../../etc/passwd"), "path traversal")
      expect_identical(as_rel_key(resolved), "datasets/Physio/Stats.fst")
      expect_identical(resolve_data_path(resolved), resolved)
    }
  )
})

# 3. Disk cache, filelock persistence, pinning & LRU eviction -----------------

test_that("s3_cache persists index, protects pinned files, and evicts LRU entries", {
  cache_dir <- withr::local_tempdir()

  p1 <- cache_path_for_key("pinned_meta.rds", cache_dir = cache_dir)
  p2 <- cache_path_for_key("old_unpinned.bin", cache_dir = cache_dir)
  p3 <- cache_path_for_key("new_unpinned.bin", cache_dir = cache_dir)
  dir.create(dirname(p1), recursive = TRUE, showWarnings = FALSE)

  writeBin(raw(4000), p1)
  writeBin(raw(4000), p2)
  writeBin(raw(4000), p3)

  # Large max_gb first so all three are indexed
  cache_put("pinned_meta.rds", p1, etag = "etag1", pinned = TRUE, cache_dir = cache_dir, max_gb = 1)
  Sys.sleep(0.05)
  cache_put("old_unpinned.bin", p2, etag = "etag2", pinned = FALSE, cache_dir = cache_dir, max_gb = 1)
  Sys.sleep(0.05)
  cache_put("new_unpinned.bin", p3, etag = "etag3", pinned = FALSE, cache_dir = cache_dir, max_gb = 1)

  expect_true(file.exists(file.path(cache_dir, ".foundr_cache_index.rds")))
  expect_identical(cache_get("pinned_meta.rds", cache_dir = cache_dir)$etag, "etag1")
  expect_true(cache_get("pinned_meta.rds", cache_dir = cache_dir)$pinned)

  # Touch old_unpinned? No, keep it oldest; add a 4th file with tight cap (~9000 bytes)
  p4 <- cache_path_for_key("latest.bin", cache_dir = cache_dir)
  writeBin(raw(4000), p4)
  tight_gb <- 9000 / (1024^3)

  cache_put("latest.bin", p4, etag = "etag4", pinned = FALSE, cache_dir = cache_dir, max_gb = tight_gb)

  # Pinned file and latest file must remain; oldest unpinned must be evicted
  expect_true(file.exists(p1))
  expect_false(is.null(cache_get("pinned_meta.rds", cache_dir = cache_dir)))
  expect_false(file.exists(p2))
  expect_null(cache_get("old_unpinned.bin", cache_dir = cache_dir))
  expect_true(file.exists(p4))
  expect_false(is.null(cache_get("latest.bin", cache_dir = cache_dir)))
})

# 4. FST sidecars & read_fst_traits parity ------------------------------------

test_that("create_fst_rows_index validates contiguous sorting and read_fst_traits matches dplyr::filter", {
  tmp_root <- withr::local_tempdir()
  dir.create(file.path(tmp_root, "datasets", "Test"), recursive = TRUE)

  # Unsorted (interleaved) table must error
  unsorted_df <- data.frame(
    trait = c("A", "B", "A", "B"),
    val = 1:4,
    stringsAsFactors = FALSE
  )
  unsorted_path <- file.path(tmp_root, "datasets", "Test", "Unsorted.fst")
  fst::write_fst(unsorted_df, unsorted_path)
  expect_error(create_fst_rows_index(unsorted_path), "not contiguously grouped")

  # Sorted table
  sorted_df <- data.frame(
    dataset = "Test",
    trait = rep(c("T1", "T2", "T3", "T4"), each = 5L),
    x = seq_len(20L),
    y = seq_len(20L) * 1.5,
    stringsAsFactors = FALSE
  )
  sorted_path <- file.path(tmp_root, "datasets", "Test", "Data.fst")
  fst::write_fst(sorted_df, sorted_path)
  sidecar_path <- create_fst_rows_index(sorted_path)
  expect_true(file.exists(sidecar_path))

  with_clean_founder_env(
    list(FOUNDER_DATA_BACKEND = "local", FOUNDER_DATA_ROOT = tmp_root),
    {
      foundr_config_refresh(quiet = TRUE)
      want <- c("T2", "T4")
      sliced <- read_fst_traits("datasets/Test/Data.fst", traits = want)

      if (requireNamespace("dplyr", quietly = TRUE)) {
        expected <- as.data.frame(dplyr::filter(sorted_df, .data$trait %in% want))
      } else {
        expected <- sorted_df[sorted_df$trait %in% want, , drop = FALSE]
      }
      rownames(expected) <- NULL
      expect_equal(sliced, expected)

      # Column subsetting
      sliced_cols <- read_fst_traits("datasets/Test/Data.fst", traits = c("T1", "T2"), columns = c("trait", "x"))
      expect_identical(names(sliced_cols), c("trait", "x"))
      expect_equal(nrow(sliced_cols), 10L)

      # Non-matching traits return 0-row data.frame with valid columns
      empty_res <- read_fst_traits("datasets/Test/Data.fst", traits = "NoSuchTrait")
      expect_equal(nrow(empty_res), 0L)
      expect_identical(names(empty_res), names(sorted_df))
    }
  )
})

# 5. Store builder & dual-mode parity -----------------------------------------

test_that("foundr_build_fst_store emits expected schema and dual-mode accessors match legacy objects", {
  fix <- make_synthetic_fixture(include_time = TRUE, include_module = TRUE)
  store_dir <- withr::local_tempdir()
  help_src <- file.path(withr::local_tempdir(), "help.md")
  writeLines("# Study Help\n\nTest help page.", help_src)

  manifest <- foundr_build_fst_store(
    traitData = fix$traitData,
    traitSignal = fix$traitSignal,
    traitStats = fix$traitStats,
    out_dir = store_dir,
    traitModule = fix$traitModule,
    datasets = fix$datasets,
    help_path = help_src,
    compress = 50
  )

  expect_true(file.exists(file.path(store_dir, "manifest.csv")))
  expect_true(file.exists(file.path(store_dir, "datasets.rds")))
  expect_true(file.exists(file.path(store_dir, "terms_index.rds")))
  expect_true(file.exists(file.path(store_dir, "timetraits_index.rds")))
  expect_true(file.exists(file.path(store_dir, "help.md")))
  expect_true(file.exists(file.path(store_dir, "datasets", "Physio", "Data.fst")))
  expect_true(file.exists(file.path(store_dir, "datasets", "Physio", "Data_rows.fst")))
  expect_true(file.exists(file.path(store_dir, "datasets", "Physio", "Signal.fst")))
  expect_true(file.exists(file.path(store_dir, "datasets", "Physio", "Signal_rows.fst")))
  expect_true(file.exists(file.path(store_dir, "datasets", "Physio", "Stats.fst")))
  expect_false(file.exists(file.path(store_dir, "datasets", "Physio", "Module.rds")))
  expect_true(file.exists(file.path(store_dir, "datasets", "Liver", "Module.rds")))

  expect_true(all(c("dataset", "n_data_rows", "n_signal_rows", "n_stats_rows", "n_traits", "has_module") %in% names(manifest)))
  expect_false(manifest$has_module[manifest$dataset == "Physio"])
  expect_true(manifest$has_module[manifest$dataset == "Liver"])

  with_clean_founder_env(
    list(FOUNDER_DATA_BACKEND = "local", FOUNDER_DATA_ROOT = store_dir),
    {
      foundr_config_refresh(quiet = TRUE)
      store <- foundrStore()
      expect_s3_class(store, "foundr_store")
      expect_true(is_foundr_store(store))

      # get_dataset_names parity
      expect_identical(get_dataset_names(store), get_dataset_names(fix$traitStats))

      # get_order_terms parity
      expect_setequal(get_order_terms(store), get_order_terms(fix$traitStats))

      # get_timetraits parity
      tt_store <- get_timetraits(store)
      tt_legacy <- get_timetraits(fix$traitSignal)
      expect_equal(tt_store[order(tt_store$dataset, tt_store$trait), ], tt_legacy[order(tt_legacy$dataset, tt_legacy$trait), ], ignore_attr = TRUE)
      expect_null(get_timetraits(store, datasets = "Liver"))
      expect_null(get_timetraits(fix$traitSignal, datasets = "Liver"))

      # get_trait_stats parity (by dataset and by datatraits)
      st_store <- get_trait_stats(store, datasets = "Physio")
      st_legacy <- get_trait_stats(fix$traitStats, datasets = "Physio")
      ord_s <- order(st_store$dataset, st_store$trait, st_store$term)
      ord_l <- order(st_legacy$dataset, st_legacy$trait, st_legacy$term)
      expect_equal(st_store[ord_s, ], st_legacy[ord_l, ], ignore_attr = TRUE)

      dt_sel <- c("Physio: glucose", "Liver: geneB")
      st_dt_store <- get_trait_stats(store, datatraits = dt_sel)
      st_dt_legacy <- get_trait_stats(fix$traitStats, datatraits = dt_sel)
      expect_equal(
        st_dt_store[order(st_dt_store$dataset, st_dt_store$trait, st_dt_store$term), ],
        st_dt_legacy[order(st_dt_legacy$dataset, st_dt_legacy$trait, st_dt_legacy$term), ],
        ignore_attr = TRUE
      )

      # get_trait_signal parity (by dataset and by datatraits)
      sig_store <- get_trait_signal(store, datatraits = dt_sel)
      sig_legacy <- get_trait_signal(fix$traitSignal, datatraits = dt_sel)
      expect_equal(
        sig_store[order(sig_store$dataset, sig_store$trait, sig_store$strain, sig_store$sex, sig_store$condition), ],
        sig_legacy[order(sig_legacy$dataset, sig_legacy$trait, sig_legacy$strain, sig_legacy$sex, sig_legacy$condition), ],
        ignore_attr = TRUE
      )

      # get_trait_data parity
      dat_store <- get_trait_data(store, datatraits = dt_sel)
      dat_legacy <- get_trait_data(fix$traitData, datatraits = dt_sel)
      expect_equal(
        dat_store[order(dat_store$dataset, dat_store$trait, dat_store$animal), ],
        dat_legacy[order(dat_legacy$dataset, dat_legacy$trait, dat_legacy$animal), ],
        ignore_attr = TRUE
      )

      # get_trait_module parity
      expect_equal(get_trait_module(store, "Liver"), get_trait_module(fix$traitModule, "Liver"))
      expect_null(get_trait_module(store, "Physio"))
      expect_null(get_trait_module(fix$traitModule, "Physio"))
    }
  )

  # FOUNDER_DATA_SUBSET filtering
  with_clean_founder_env(
    list(
      FOUNDER_DATA_BACKEND = "local",
      FOUNDER_DATA_ROOT = store_dir,
      FOUNDER_DATA_SUBSET = "Liver"
    ),
    {
      foundr_config_refresh(quiet = TRUE)
      sub_store <- foundrStore()
      expect_identical(get_dataset_names(sub_store), "Liver")
      expect_null(get_timetraits(sub_store))
      expect_equal(nrow(get_trait_data(sub_store, "Physio: glucose")), 0L)
      expect_gt(nrow(get_trait_data(sub_store, "Liver: geneA")), 0L)
    }
  )
})

test_that("foundr_build_fst_store works cleanly without traitModule or time traits", {
  fix <- make_synthetic_fixture(include_time = FALSE, include_module = FALSE)
  store_dir <- withr::local_tempdir()

  manifest <- foundr_build_fst_store(
    traitData = fix$traitData,
    traitSignal = fix$traitSignal,
    traitStats = fix$traitStats,
    out_dir = store_dir
  )
  expect_true(all(!manifest$has_module))

  with_clean_founder_env(
    list(FOUNDER_DATA_BACKEND = "local", FOUNDER_DATA_ROOT = store_dir),
    {
      foundr_config_refresh(quiet = TRUE)
      store <- foundrStore()
      expect_null(get_timetraits(store))
      expect_null(get_trait_module(store, "Physio"))
    }
  )
})

# 6. Prewarm & S3 internal helper unit tests ----------------------------------

test_that("prewarm_on_boot() is a no-op on local backend and when prewarm=FALSE", {
  with_clean_founder_env(list(FOUNDER_DATA_BACKEND = "local"), {
    foundr_config_refresh(quiet = TRUE)
    expect_identical(prewarm_on_boot(), character(0))
  })

  with_clean_founder_env(
    list(
      FOUNDER_DATA_BACKEND = "s3",
      FOUNDER_S3_BUCKET = "shared-bucket",
      FOUNDER_PREWARM = "false"
    ),
    {
      foundr_config_refresh(quiet = TRUE)
      expect_identical(prewarm_on_boot(), character(0))
    }
  )
})

test_that("S3 key prefixing and ETag TTL decision helpers behave as expected", {
  expect_identical(FounderData:::.s3_full_key("manifest.csv", "StudyA"), "StudyA/manifest.csv")
  expect_identical(FounderData:::.s3_full_key("/datasets/P/Data.fst", "StudyA/"), "StudyA/datasets/P/Data.fst")
  expect_identical(FounderData:::.s3_full_key("manifest.csv", ""), "manifest.csv")
  expect_identical(
    FounderData:::.s3_strip_prefix(c("StudyA/manifest.csv", "StudyA/datasets/P/Data.fst"), "StudyA/"),
    c("manifest.csv", "datasets/P/Data.fst")
  )

  now <- 1000
  fresh_entry <- data.frame(last_checked = 950)
  stale_entry <- data.frame(last_checked = 200)

  expect_false(FounderData:::.should_check_etag(stale_entry, "never", 600, now = now))
  expect_true(FounderData:::.should_check_etag(fresh_entry, "always", 600, now = now))
  expect_false(FounderData:::.should_check_etag(fresh_entry, "on_stale", 600, now = now))
  expect_true(FounderData:::.should_check_etag(stale_entry, "on_stale", 600, now = now))
  expect_true(FounderData:::.should_check_etag(NULL, "on_stale", 600, now = now))
})
