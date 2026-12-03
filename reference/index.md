# Package index

## Describe

The `sdm:` block and its objects (taxa, predictors, evaluation, areas,
expert reviews), checked against the schema as they are built.

- [`sdm_aggregation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_aggregation.md)
  : Aggregation Object

- [`sdm_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_area.md)
  : Area Object

- [`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md)
  : Evaluation Object

- [`sdm_from_rmm()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_from_rmm.md)
  :

  The `sdm:` block from a Range Model Metadata Standards (RMMS) object

- [`sdm_metric()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_metric.md)
  : Metric Object

- [`sdm_predictor()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_predictor.md)
  : Predictor Object

- [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
  :

  Build the `sdm:` block of an Item or a Collection

- [`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md)
  : Review Object

- [`sdm_reviewer()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_reviewer.md)
  : Reviewer Object

- [`sdm_spatial_key()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_spatial_key.md)
  : Spatial Key Object

- [`sdm_taxon()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_taxon.md)
  : Taxon Object

## Convert

Surfaces to cloud-native files.

- [`sdm_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_cog.md)
  : Write a raster as a Cloud-Optimized GeoTIFF
- [`sdm_is_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_is_cog.md)
  : Test whether a GeoTIFF is cloud-optimized
- [`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md)
  : Write values keyed to existing geometry as plain Parquet
- [`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md)
  : Write polygons as GeoParquet and PMTiles
- [`sdm_tools()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_tools.md)
  : External tools the converters use

## Assemble

Items, Collections, Catalogs, a static catalog on disk and its item
index; an area or an expert review added to an Item that exists.

- [`sdm_add_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
  [`sdm_add_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
  : Add an area or an expert review to an Item
- [`sdm_asset()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_asset.md)
  : A STAC asset with its SDM fields
- [`sdm_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_catalog.md)
  : Build a STAC Catalog
- [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md)
  : Build a STAC Collection of SDM Items
- [`sdm_collection_merge()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection_merge.md)
  : Merge an Item into a Collection
- [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)
  : Build a STAC Item for an SDM surface
- [`sdm_item_from_raster()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_from_raster.md)
  : Build a STAC Item from a raster file
- [`sdm_item_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_index.md)
  : Write the one-file index of a Collection's Items
- [`sdm_link()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_link.md)
  : A STAC link
- [`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md)
  : Serialise a STAC document to JSON
- [`sdm_write()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write.md)
  : Write a STAC document or a diagnostics bundle as JSON
- [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
  : Write a Collection and its Items as a static catalog

## Diagnostics

The numbers behind response curves, variable importance and evaluation
curves.

- [`sdm_add_diagnostic()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_diagnostic.md)
  : Attach a diagnostic to an Item
- [`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md)
  : Build, validate and write a diagnostics bundle
- [`sdm_diagnostics_from()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics_from.md)
  : Diagnostics bundle from a fitted model
- [`sdm_response_curve()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_response_curve.md)
  : One response curve of a diagnostics bundle
- [`sdm_roc()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_roc.md)
  : Receiver operating characteristic curve from predictions

## Validate

Levels `valid` and `conformant`, and advice.

- [`sdm_conformance()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_conformance.md)
  : Conformance fixtures bundled with the package
- [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  : Validate a STAC document or a diagnostics bundle against the SDM
  extension

## ODMAP

Reporting-standard protocols through the specification’s crosswalk.

- [`sdm_odmap_check()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_check.md)
  : Check how complete an ODMAP protocol is
- [`sdm_odmap_crosswalk()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_crosswalk.md)
  : The ODMAP crosswalk of the specification
- [`sdm_odmap_draft()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_draft.md)
  : Draft an ODMAP protocol from a STAC document
- [`sdm_odmap_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_read.md)
  : Read an ODMAP protocol

## Publish

To a folder, a STAC API or the hosted publish API.

- [`sdm_check_quota()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_check_quota.md)
  : Check an upload against the quota
- [`sdm_me()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_me.md) :
  The account behind a publish token
- [`sdm_ping_harvester()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_ping_harvester.md)
  : Ask the community harvester to read a node now
- [`sdm_plans()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_plans.md)
  : The plans of the hosted API
- [`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md)
  : Publish a static catalog
- [`sdm_submit_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_submit_review.md)
  : Submit a published Item for review
- [`sdm_token_rotate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_token_rotate.md)
  : Replace the publish token
- [`sdm_unpublish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_unpublish.md)
  : Remove a published Item

## Read

- [`sdm_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read.md)
  : Read a STAC document or a diagnostics bundle
- [`sdm_read_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read_index.md)
  : Read the Items of an item index

## Utilities

- [`sdm_checksum()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_checksum.md)
  : Checksum of a file as the STAC file extension expects it
- [`sdm_example()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_example.md)
  : Examples bundled from the specification
- [`sdm_extension()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_extension.md)
  : Identifier of the SDM extension
- [`sdm_item_id()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_id.md)
  : Deterministic STAC Item id from its parts
- [`sdm_media_type()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_media_type.md)
  : Media type of a file from its extension
- [`sdm_slug()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_slug.md)
  : Make a URL and file-system safe identifier
- [`sdm_vocab()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_vocab.md)
  : Closed vocabularies of the SDM extension
- [`stacsdm4r`](https://oceanmetrics.io/stacsdm4r/reference/stacsdm4r-package.md)
  [`stacsdm4r-package`](https://oceanmetrics.io/stacsdm4r/reference/stacsdm4r-package.md)
  : stacsdm4r: species distribution models as STAC
