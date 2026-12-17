# FounderData

`FounderData` is a standalone, backend-agnostic R package providing the lazy FST/S3 data abstraction layer, multi-process LRU disk cache, FST row-index sidecar reader, and FST store builder for the [Founder suite](https://byandell-sysgen.github.io/FounderTools/).

## Features

- **Backend-agnostic storage (`local` or `s3`)**: Resolve relative study keys transparently via `local_path()` and `data_exists()`, configured through `FOUNDER_*` and `AWS_*` environment variables.
- **Multi-process S3 disk cache**: Per-PID `paws.storage::s3()` client, atomic writes, `filelock`-guarded `.foundr_cache_index.rds`, ETag freshness modes (`never`, `on_stale`, `always`), pinning, and LRU eviction.
- **O(1) FST trait slicing**: Per-dataset `Data.fst` / `Signal.fst` files sorted by `trait` and paired with `*_rows.fst` sidecars (`create_fst_rows_index()`, `read_fst_traits()`).
- **Dual-mode unified accessors**: `foundrStore()` and `get_dataset_names()`, `get_order_terms()`, `get_timetraits()`, `get_trait_stats()`, `get_trait_signal()`, `get_trait_data()`, and `get_trait_module()` work identically on both lazy `foundr_store` objects and legacy in-memory `data.frame`/`list` objects.
- **Version-locked store builder**: `foundr_build_fst_store()` and `inst/scripts/prepare_foundr_fst.R` emit the standard Founder study prefix schema.

## Installation

```r
# install.packages("remotes")
remotes::install_github("byandell-sysgen/FounderData")
```

## Quickstart

```r
library(FounderData)

# Build a local FST store from harmonized objects
foundr_build_fst_store(
  traitData = traitData,
  traitSignal = traitSignal,
  traitStats = traitStats,
  out_dir = "staging/MyStudy"
)

# Query via local backend
Sys.setenv(
  FOUNDER_DATA_BACKEND = "local",
  FOUNDER_DATA_ROOT = "staging/MyStudy"
)
foundr_config_refresh()
store <- foundrStore()

get_dataset_names(store)
get_order_terms(store)
get_trait_stats(store, datasets = get_dataset_names(store)[1])
```

## Documentation

See [FounderTools](https://byandell-sysgen.github.io/FounderTools/) for suite architecture, S3 bucket layout, environment variable reference, and deployment templates.
