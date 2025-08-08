
hydra_df <- readRDS('data/hydra_cache.RDS')
hydra_df$GEO_tbl <- feather::read_feather('data/hydra_cache_tbl.feather')

lastModifiedDate = format(as.Date(hydra_df$version), format = "%B %d, %Y")

