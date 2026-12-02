# stacsdm4r 0.1.0

First version. Implements version 1.1.0 of the `sdm` extension of STAC, and reads and validates
documents written for 1.0.0.

- **Describe**: `sdm_props()` builds the `sdm:` block and checks it against the bundled JSON
  Schema; `sdm_taxon()`, `sdm_predictor()`, `sdm_evaluation()`, `sdm_metric()`,
  `sdm_aggregation()` and `sdm_spatial_key()` build its objects; `sdm_from_rmm()` maps a range
  model metadata (RMMS) list to the block.
- **Convert**: `sdm_cog()` writes a Cloud-Optimized GeoTIFF and its EPSG:3857 copy, `sdm_is_cog()`
  tests one, `sdm_polygons()` writes GeoParquet and PMTiles (with `tippecanoe` or `freestiler`),
  `sdm_keyed_table()` writes values keyed to H3 cells or places as Parquet, `sdm_tools()` reports
  the external tools.
- **Assemble**: `sdm_item()`, `sdm_item_from_raster()`, `sdm_asset()`, `sdm_link()`,
  `sdm_collection()`, `sdm_collection_merge()`, `sdm_catalog()`; `sdm_to_json()` and `sdm_write()`
  keep arrays of length one as arrays; `sdm_write_catalog()` lays out a static catalog and
  `sdm_item_index()` writes the Parquet index of a Collection's Items (`sdm_read_index()` reads it).
- **Diagnostics**: `sdm_diagnostics()` builds and validates a diagnostics bundle,
  `sdm_response_curve()` and `sdm_roc()` its pieces, `sdm_add_diagnostic()` attaches a bundle or a
  figure, and `sdm_diagnostics_from()` builds a bundle from a `maxnet`, `ENMevaluation` or
  `mgcv::gam` object, or a plain list.
- **Validate**: `sdm_validate()` at the levels `valid` (schema, with JSON Pointers) and
  `conformant` (assets exist, are cloud-optimized, answer range requests and match their size and
  checksum), with advice on what the specification recommends. Uses Portolan's `rashid` as well
  when it is installed. `sdm_conformance()` lists the bundled conformance fixtures.
- **ODMAP**: `sdm_odmap_read()`, `sdm_odmap_check()` and `sdm_odmap_draft()`, driven by the
  crosswalk of the specification (`sdm_odmap_crosswalk()`).
- **Publish**: `sdm_publish()` to a folder (with absolute hrefs for a `base_url`), a STAC API
  (transaction extension) or the hosted Ocean Metrics publish API, where names, kinds of file and
  the quota are checked before anything is uploaded; `sdm_me()`, `sdm_check_quota()`,
  `sdm_submit_review()`, `sdm_unpublish()`, `sdm_ping_harvester()`, `sdm_plans()`,
  `sdm_token_rotate()`.
- **Read and utilities**: `sdm_read()`, `sdm_example()`, `sdm_extension()`, `sdm_vocab()`,
  `sdm_slug()`, `sdm_item_id()`, `sdm_checksum()`, `sdm_media_type()`.
