# stacsdm4r: species distribution models as STAC

Tools for the SDM extension of STAC (prefix `sdm:`), in five layers. The
package is experimental: its functions and arguments may change between
versions.

## Details

- **describe**: build the `sdm:` block from plain arguments
  ([`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md),
  [`sdm_taxon()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_taxon.md),
  [`sdm_predictor()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_predictor.md),
  [`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md),
  [`sdm_aggregation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_aggregation.md),
  [`sdm_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_area.md),
  [`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md))
  or from model metadata
  ([`sdm_from_rmm()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_from_rmm.md));
  diagnostics from fitted models
  ([`sdm_diagnostics_from()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics_from.md)).

- **convert**: a raster to a Cloud-Optimized GeoTIFF
  ([`sdm_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_cog.md)),
  polygons to GeoParquet and PMTiles
  ([`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md)),
  values keyed to existing geometry to plain Parquet
  ([`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md)).

- **assemble**: STAC Items, Collections and Catalogs with the structural
  extensions filled from the files
  ([`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md),
  [`sdm_item_from_raster()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_from_raster.md),
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md),
  [`sdm_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_catalog.md),
  [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)),
  a one-file item index
  ([`sdm_item_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_index.md)),
  and an area or an expert review added to an Item that exists
  ([`sdm_add_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md),
  [`sdm_add_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)).

- **validate**: offline, against the bundled JSON Schemas of versions
  1.0.0 and 1.1.0
  ([`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)),
  with advice on recommended diagnostics and on ODMAP reporting
  ([`sdm_odmap_check()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_check.md),
  [`sdm_odmap_draft()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_draft.md)).

- **publish**: to a folder, a STAC API or the hosted Ocean Metrics
  publish API
  ([`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md)).

The schemas, the conformance fixtures and the ODMAP crosswalk are copied
from the specification repository by `data-raw/sync_spec.R`.

## See also

Useful links:

- <https://github.com/oceanmetrics/stacsdm4r>

- <https://oceanmetrics.github.io/stacsdm4r/>

- Report bugs at <https://github.com/oceanmetrics/stacsdm4r/issues>

## Author

**Maintainer**: Ocean Metrics <info@oceanmetrics.io> \[copyright
holder\]

Authors:

- Ocean Metrics <info@oceanmetrics.io> \[copyright holder\]
