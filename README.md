# FounderData *(Deprecated — Archived)*

> [!IMPORTANT]
> **`FounderData` has been superseded and cleanly split into two repositories:**
> - **[byandell/dataStore](https://github.com/byandell/dataStore)** — Domain-agnostic local/S3 data access, multi-process `filelock` LRU disk cache, and O(1) FST row-index sidecar slicing (`datastore_config()`, `local_path()`, `read_fst_rows()`, `create_fst_rows_index()`, `prewarm_on_boot()`).
> - **[byandell-sysgen/foundr](https://github.com/byandell-sysgen/foundr)** — Founder-specific FST store builder and dual-mode accessors (`foundr_config()`, `foundr_local_path()`, `foundr_prewarm_on_boot()`, `foundrStore()`, `foundr_build_fst_store()`, `get_trait_*()`).
>
> See the [FounderTools `dataStore` Refactor Guides](https://byandell-sysgen.github.io/FounderTools/guides/datastore/) for migration details.

`FounderData` was a standalone, backend-agnostic R package providing the lazy FST/S3 data abstraction layer, multi-process LRU disk cache, FST row-index sidecar reader, and FST store builder for the [Founder suite](https://byandell-sysgen.github.io/FounderTools/).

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
