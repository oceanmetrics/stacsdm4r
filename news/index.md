# Changelog

## stacsdm4r 0.2.0

Follows the released version 1.1.0 of the `sdm` extension, which added
`sdm:areas` and `sdm:reviews` (specification `d90acca`; its schemas,
fixtures and crosswalk are those of the tag `v1.1.0`). The package is
experimental: its functions and arguments may still change.

- **Areas**:
  [`sdm_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_area.md)
  builds an Area Object for `sdm:areas`, the areas that limited a model:
  `roles` (`"background"`, where background or pseudo-absence points
  were drawn; `"mask"`, where the predicted surface is kept), `title`,
  `description`, `scheme`, `gazetteer` with `ids` (strings or whole
  numbers), `asset`, `href` and `citation`. The asset role `"area"` is
  for the polygons an area names by `asset`.
- **Expert reviews**:
  [`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md)
  builds a Review Object for `sdm:reviews` (`reviewer`, `date`, `rating`
  from 1 to 5, `comment`, `version`) and
  [`sdm_reviewer()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_reviewer.md)
  its reviewer (`name`, `id`, `affiliation`). `date` is a `Date`, a
  `POSIXct` or text, is written as `YYYY-MM-DD` and defaults to today. A
  review is public, so it holds no contact detail: an `@` in the name,
  id or affiliation, and an `id` that is not an `http(s)` URL, are
  refused with an error of class `sdm_contact_detail` that says to name
  the reviewer by an ORCID iD, an OceanExpert profile URL or a URL the
  publisher issues.
- [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
  takes `areas` and `reviews`: one object or a list of them, written as
  arrays either way. With `version = "1.0.0"` they are refused, as the
  fields came with 1.1.0.
- [`sdm_add_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
  and
  [`sdm_add_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
  append an area or a review to an Item or a Collection that exists and
  change nothing else. One the document already holds is not added
  twice, and a document that names the 1.0.0 identifier is refused.
- [`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md)
  and
  [`sdm_write()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write.md)
  keep the `ids` of an area an array at length one, as they do `roles`.
  One object written by hand in the place of `sdm:areas` or
  `sdm:reviews` is not made an array: it is invalid, as the same
  document is on disk.
- [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  advises (it is not an error) when an area gives no geometry a client
  can fetch, that is neither `gazetteer` with `ids`, nor `asset`, nor
  `href` (rule `area-geometry`), and when an area’s `asset` is not a key
  of the document’s assets (rule `area-asset`). The error for an `@` in
  a reviewer, or an `id` that is not a URL, says so in words.
- **ODMAP**: the crosswalk now maps *Background data* to `sdm:areas`
  with role `background` (partial), *Expert judgement* to `sdm:reviews`
  (direct, next to `sdm:evaluation.notes`) and *Post-processing* to
  `sdm:areas` with role `mask`; it holds 28 direct, 36 partial and 20
  unmapped elements.
  [`sdm_odmap_draft()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_draft.md)
  fills these elements from the areas of the matching role and from the
  reviews, as text, and the ODMAP coverage that
  [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  reports counts *Expert judgement*.
- The bundled specification is the released 1.1.0: 86 conformance
  fixtures, among them 16 for areas and reviews.
  [`sdm_conformance()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_conformance.md)
  lists them.
- Fixed: the ODMAP crosswalk
  (`inst/extdata/spec/docs/odmap-crosswalk.csv`) was left out of the
  repository by a `.gitignore` rule, so an install from GitHub had no
  crosswalk and
  [`sdm_odmap_crosswalk()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_crosswalk.md),
  [`sdm_odmap_check()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_check.md),
  [`sdm_odmap_draft()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_draft.md)
  and the advice of
  [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  on an Item stopped with “bundled specification file not found”.

## stacsdm4r 0.1.0

First version. Implements version 1.1.0 of the `sdm` extension of STAC,
and reads and validates documents written for 1.0.0.

- **Describe**:
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
  builds the `sdm:` block and checks it against the bundled JSON Schema;
  [`sdm_taxon()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_taxon.md),
  [`sdm_predictor()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_predictor.md),
  [`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md),
  [`sdm_metric()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_metric.md),
  [`sdm_aggregation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_aggregation.md)
  and
  [`sdm_spatial_key()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_spatial_key.md)
  build its objects;
  [`sdm_from_rmm()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_from_rmm.md)
  maps a range model metadata (RMMS) list to the block.
- [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
  has `check = TRUE` (`FALSE` returns the block without the schema
  check) and returns `sdm:env_datetime` as a character vector of length
  two (`NA` for an open end) that serialises as a JSON array. A year
  before 0001 or after 9999 (a paleo period) is refused with an error of
  class `sdm_no_representation` instead of being written: the
  specification has no representation for it.
- [`sdm_from_rmm()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_from_rmm.md)
  sets `sdm:value_range` only where the prediction block names a scale
  that is bounded by definition (a threshold, `cloglog`, `logistic`, a
  probability). It no longer takes it from
  `prediction$continuous$minVal` and `maxVal`, which are observed
  extrema (in some tools the values at the occurrence points), not the
  nominal domain the field holds.
- **Value column and uncertainty level** (specification `311fba4`):
  [`sdm_asset()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_asset.md)
  takes `value_column` (`sdm:value_column`, the column of a table asset
  that holds its value) and `uncertainty_level`
  (`sdm:uncertainty_level`, the level of a `ci_lower` or `ci_upper`
  bound or the probability of a `quantile`, between 0 and 1).
  [`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md)
  and
  [`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md)
  take `value_column`, `uncertainty` and `asset_key`, and return
  `assets`: one asset per value column, all with the `href` of the one
  file, the uncertainty columns with `sdm:uncertainty_type`, `sdm:of`
  and `sdm:uncertainty_level`.
  [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  advises (it is not an error) when a table asset with role `data` or
  `uncertainty` has no `sdm:value_column` or names a column that is not
  in `table:columns`, when a `ci_lower`, `ci_upper` or `quantile` asset
  has no `sdm:uncertainty_level`, and when the level is given for a type
  it does not apply to.
- **Versions**: `version` (`"1.1.0"` default, or `"1.0.0"`) on
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md),
  [`sdm_taxon()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_taxon.md)
  and
  [`sdm_asset()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_asset.md)
  chooses the schema the fields are checked against;
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)
  and
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md)
  take it as `sdm_version` (their `version` is the version of the
  document, from the version extension) and stamp the matching
  identifier. `stac_version` on
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md),
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md)
  and
  [`sdm_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_catalog.md)
  stamps STAC `"1.1.0"` (default) or `"1.0.0"`, where a Collection with
  `item_assets` lists the item-assets extension.
- **Convert**:
  [`sdm_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_cog.md)
  writes a Cloud-Optimized GeoTIFF and its EPSG:3857 copy, and with `sf`
  installed embeds the statistics of each band (minimum, maximum, mean,
  standard deviation, valid percent), which
  [`sdm_item_from_raster()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_from_raster.md)
  reports with `valid_percent`;
  [`sdm_is_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_is_cog.md)
  tests one,
  [`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md)
  writes GeoParquet and PMTiles (with `tippecanoe` or `freestiler`),
  [`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md)
  writes values keyed to H3 cells or places as Parquet,
  [`sdm_tools()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_tools.md)
  reports the external tools.
- **Assemble**:
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md),
  [`sdm_item_from_raster()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_from_raster.md),
  [`sdm_asset()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_asset.md),
  [`sdm_link()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_link.md),
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md),
  [`sdm_collection_merge()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection_merge.md),
  [`sdm_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_catalog.md);
  [`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md)
  and
  [`sdm_write()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write.md)
  keep arrays of length one as arrays, and with `arrays = "inline"`
  write an array of scalars (`bbox`, `stac_extensions`, …) on one line
  instead of one element per line (the default);
  [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
  lays out a static catalog and
  [`sdm_item_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_index.md)
  writes the Parquet index of a Collection’s Items
  ([`sdm_read_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read_index.md)
  reads it).
- **Diagnostics**:
  [`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md)
  builds and validates a diagnostics bundle,
  [`sdm_response_curve()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_response_curve.md)
  and
  [`sdm_roc()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_roc.md)
  its pieces,
  [`sdm_add_diagnostic()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_diagnostic.md)
  attaches a bundle or a figure, and
  [`sdm_diagnostics_from()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics_from.md)
  builds a bundle from a `maxnet`, `ENMevaluation` or
  [`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html) object, or a
  plain list.
- [`sdm_diagnostics_from()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics_from.md)
  also takes the models `maxent.jar` fits (`MaxEnt` of `dismo`,
  `MaxEnt_model` of `predicts`): the response curves are computed in R
  from the model’s `lambdas`, so neither Java nor the modelling package
  is needed. An `ENMevaluation` whose results have no `tune.args`
  (BIOCLIM) is handled: its models go by the names of the model list,
  else by row number.
- **Validate**:
  [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  at the levels `valid` (schema, with JSON Pointers) and `conformant`
  (assets exist, are cloud-optimized, answer range requests and match
  their size and checksum), with advice on what the specification
  recommends. The schema is the one whose identifier the document lists
  in `stac_extensions`; an Item or Collection that lists an unknown
  version of the extension, or none, is invalid at `/stac_extensions`
  and is not checked against another version. The address
  `https://oceanmetrics.io/stac-sdm/v1.0.0/schema.json` is a download
  location of the 1.0.0 schema and not an identifier.
  [`sdm_conformance()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_conformance.md)
  lists the bundled conformance fixtures.
- [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  has a third verdict, *not applicable*, for a Catalog and for an Item
  or a Collection that neither names the extension nor carries an `sdm:`
  field: `applicable = FALSE`, `ok = NA`, level `"not_applicable"`, no
  errors. Every other result has `applicable = TRUE`. (`sdm:` fields
  without the identifier are still invalid at `/stac_extensions`.)
- [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
  validates a JSON string or a file as the text it is, and recognises
  JSON text before it looks at the file system, so a long document no
  longer raises a path warning.
- **rashid**: when Portolan’s `rashid` (0.5.1 or later) is on the
  `PATH`, `sdm_validate(dir, level = "conformant")` runs it too. Its own
  severity decides: its errors are errors, its warnings and infos
  advice, in the rule families GEN, STR, EXT, DAT, ZAR and LIV; the
  findings of its Portolan metadata pass are left out. With `base_url`
  its live pass probes that server. An older `rashid` is named in a
  warning and not used.
- **ODMAP**:
  [`sdm_odmap_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_read.md),
  [`sdm_odmap_check()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_check.md)
  and
  [`sdm_odmap_draft()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_draft.md),
  driven by the crosswalk of the specification
  ([`sdm_odmap_crosswalk()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_crosswalk.md)).
- **Publish**:
  [`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md)
  to a folder (with absolute hrefs for a `base_url`), a STAC API
  (transaction extension) or the hosted Ocean Metrics publish API, where
  names, kinds of file and the quota are checked before anything is
  uploaded;
  [`sdm_me()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_me.md),
  [`sdm_check_quota()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_check_quota.md),
  [`sdm_submit_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_submit_review.md),
  [`sdm_unpublish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_unpublish.md),
  [`sdm_ping_harvester()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_ping_harvester.md),
  [`sdm_plans()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_plans.md),
  [`sdm_token_rotate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_token_rotate.md).
- A file that several assets of an Item share (the same `href`, as a
  table listed once per value column) is published once: the hosted
  target sends one part, named for the first of the sharing asset keys,
  and the quota and item-size checks, like the `bytes` every target
  reports, count it once. A folder, an object store and a STAC API get
  one copy as well.
- After a hosted publish, `items$bytes` and `quota` are the server’s
  figures (`bytes`, `used_bytes`, `quota_bytes` of its answers) and no
  longer the client’s estimate; a dry run reports the estimate and marks
  it (`quota$estimate`). The quota check before an upload adds 2 KiB an
  Item for what the server adds to the Item it stores. Sizes are printed
  in binary units labelled as such (`10 MiB`, `1 GiB`), as the server
  names its plans.
- [`sdm_slug()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_slug.md)
  (and with it
  [`sdm_item_id()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_id.md))
  returns a name that starts and ends with a letter or digit and has no
  `--` and no `..`, as the hosted API requires of Collection and Item
  names.
- Fixed: `sdm_publish(target = "hosted")` stopped with a `names` error
  for an Item none of whose assets is a local file.
- A Collection document over 256 KiB is not sent to the hosted API, with
  a warning of class `sdm_collection_not_sent`. A 422 `invalid_item`
  prints the server’s headline once and each problem once.
- Hosted publishing waits for a busy account: HTTP 409
  `publish_in_progress` is retried after the server’s `Retry-After`
  (else a growing wait), `tries = 3` times in all by default, in
  [`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md)
  and
  [`sdm_unpublish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_unpublish.md);
  after that the error has the class `sdm_api_publish_in_progress`. The
  client-side quota error (`sdm_quota_exceeded`) carries `upgrade_url`,
  from `GET /me` or else `GET /plans`. `sdm_publish(review = TRUE)`
  returns the answers to the review submissions in `$review`, named by
  Item id.
- **Read and utilities**:
  [`sdm_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read.md),
  [`sdm_example()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_example.md),
  [`sdm_extension()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_extension.md),
  [`sdm_vocab()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_vocab.md),
  [`sdm_slug()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_slug.md),
  [`sdm_item_id()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_id.md),
  [`sdm_checksum()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_checksum.md),
  [`sdm_media_type()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_media_type.md).
