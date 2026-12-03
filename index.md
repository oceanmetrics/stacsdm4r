# stacsdm4r

> **This package is experimental.** It is at an early stage of its
> [lifecycle](https://lifecycle.r-lib.org/articles/stages.html#experimental):
> functions, arguments and return values may change from one version to
> the next without a period of deprecation, and it is not on CRAN. If
> you depend on it, install a fixed commit and read `NEWS.md` before you
> update.

Describe, convert, assemble, validate and publish species distribution
models as [STAC](https://stacspec.org), with the [`sdm`
extension](https://github.com/oceanmetrics/stac-sdm) (version 1.1.0;
documents written for 1.0.0 are still read and validated). Native R: no
Python.

| Layer | What it does | Functions |
|----|----|----|
| describe | the `sdm:` block and its objects, checked against the schema as they are built | [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md), [`sdm_taxon()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_taxon.md), [`sdm_predictor()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_predictor.md), [`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md), [`sdm_metric()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_metric.md), [`sdm_aggregation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_aggregation.md), [`sdm_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_area.md), [`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md), [`sdm_reviewer()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_reviewer.md), [`sdm_spatial_key()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_spatial_key.md), [`sdm_from_rmm()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_from_rmm.md) |
| convert | rasters to Cloud-Optimized GeoTIFF, polygons to GeoParquet and PMTiles, keyed values to Parquet | [`sdm_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_cog.md), [`sdm_is_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_is_cog.md), [`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md), [`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md), [`sdm_tools()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_tools.md) |
| assemble | Items, Collections, Catalogs, a static catalog on disk, a Parquet index of Items | [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md), [`sdm_item_from_raster()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_from_raster.md), [`sdm_asset()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_asset.md), [`sdm_link()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_link.md), [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md), [`sdm_collection_merge()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection_merge.md), [`sdm_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_catalog.md), [`sdm_write()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write.md), [`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md), [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md), [`sdm_item_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_index.md), [`sdm_add_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md), [`sdm_add_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md) |
| diagnostics | the numbers behind response curves, variable importance and evaluation curves, from model objects | [`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md), [`sdm_response_curve()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_response_curve.md), [`sdm_roc()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_roc.md), [`sdm_add_diagnostic()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_diagnostic.md), [`sdm_diagnostics_from()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics_from.md) |
| validate | `valid` (the schema) and `conformant` (the files are what the catalog says), plus advice | [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md), [`sdm_conformance()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_conformance.md) |
| odmap | read, check and draft ODMAP protocols through the specification’s crosswalk | [`sdm_odmap_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_read.md), [`sdm_odmap_check()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_check.md), [`sdm_odmap_draft()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_draft.md), [`sdm_odmap_crosswalk()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_crosswalk.md) |
| publish | to a folder, a STAC API, or the hosted Ocean Metrics publish API | [`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md), [`sdm_me()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_me.md), [`sdm_check_quota()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_check_quota.md), [`sdm_submit_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_submit_review.md), [`sdm_unpublish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_unpublish.md), [`sdm_ping_harvester()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_ping_harvester.md), [`sdm_plans()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_plans.md), [`sdm_token_rotate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_token_rotate.md) |
| read | documents and item indexes | [`sdm_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read.md), [`sdm_read_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read_index.md) |

## Install

The package is not on CRAN. From GitHub:

``` r

# install.packages("remotes")
remotes::install_github("oceanmetrics/stacsdm4r")
```

Documentation: <https://oceanmetrics.io/stacsdm4r/> (function reference,
the quick-start article and the changelog). The specification is at
<https://oceanmetrics.io/stac-sdm/>, and the Python sibling at
<https://oceanmetrics.io/stacsdm4py/>.

`terra`, `sf` and `arrow` are optional: they are needed by the
converters and the item index, not by describing, assembling, validating
or publishing.

`jsonvalidate`, and with it `V8`, is a hard dependency. Every
constructor checks what it builds against the JSON Schema of the
extension, and
[`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md),
[`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md)
and
[`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md)
validate by default: with the validator only suggested, those checks
would be skipped, or fail, on an install without it, and a package whose
point is that a wrong value fails early would write unchecked documents.
`V8` installs from a binary on macOS and Windows; on Linux it builds
against the system `libv8` or a static build that its installer
downloads.

## Example

Every example on this page was run when the page was built; the data are
synthetic and the addresses are under `https://example.org/`.

``` r

library(stacsdm4r)

props <- sdm_props(
  response_type    = "probability",
  method           = "gam",
  source_authority = "Example Marine Institute",
  taxon            = sdm_taxon("Gadus morhua", "Atlantic cod", authorities = c(worms = 126436)),
  predictors       = c("depth", "bottom_temperature"),
  evaluation       = sdm_evaluation(sdm_metric("auc", 0.88, "cv")))

set.seed(1)
r    <- terra::rast(nrows = 60, ncols = 80, xmin = -71, xmax = -65, ymin = 40, ymax = 45,
                    crs = "EPSG:4326", vals = runif(4800))
work <- file.path(tempdir(), "readme")
cog  <- sdm_cog(r, file.path(work, "src", "gadus_morhua.tif"), web_mercator = FALSE)
item <- sdm_item_from_raster(cog, props, id = "example-gadus_morhua", datetime = "2019-01-01",
                             title = "Atlantic cod, probability of occurrence", version = "1")
str(item$assets$data[c("type", "proj:code", "proj:shape", "file:size", "file:checksum")])
#> List of 5
#>  $ type         : chr "image/tiff; application=geotiff; profile=cloud-optimized"
#>  $ proj:code    : chr "EPSG:4326"
#>  $ proj:shape   : num [1:2] 60 80
#>  $ file:size    : num 19095
#>  $ file:checksum: chr "12207daf2baf3e31d621ef103a914171a5474a8b237f9e190a8572264720d2e12b0b"
```

Write a static catalog and validate it. `conformant` opens the files;
advice lists what the specification recommends and the catalog lacks.

``` r

catalog <- file.path(work, "catalog")
sdm_write_catalog(catalog, sdm_collection("example", "Example distribution models", list(item)), list(item))
sdm_validate(catalog, level = "conformant", rashid = "never")
#> ✔ catalog directory: conformant (sdm-1.1.0)
#> 8 pieces of advice:
#> ℹ catalog.json (document): a Catalog carries no sdm: fields; its Collections and Items are what is
#>   validated
#> ℹ example/collection.json /assets: local file (items): range requests are not checked until the
#>   files are hosted [pass base_url to probe the server they will be served from]
#> ℹ example/items/example-gadus_morhua.json /assets: local file (data): range requests are not
#>   checked until the files are hosted [pass base_url to probe the server they will be served from]
#> ℹ example/items/example-gadus_morhua.json /assets: no response curve for predictors: depth,
#>   bottom_temperature [attach a figure with sdm:diagnostic response_curve and sdm:predictor, or a
#>   diagnostics bundle]
#> ℹ example/items/example-gadus_morhua.json /assets: no variable importance [give importance in each
#>   Predictor Object, or attach sdm:diagnostic variable_importance or a bundle]
#> ℹ example/items/example-gadus_morhua.json /assets: no evaluation curve (roc, precision_recall or
#>   calibration) [attach one computed on data the model was not fitted to, as a figure or in a
#>   diagnostics bundle]
#> ℹ example/items/example-gadus_morhua.json /assets: no reporting-standard record is attached [attach
#>   an ODMAP or RMMS record as an asset with role report and sdm:report_standard]
#> ℹ example/items/example-gadus_morhua.json (document): fills 10 of the 21 ODMAP elements the
#>   extension maps directly; not found: Authorship: Study link; Scale of Analysis: Temporal extent;
#>   Software: Software; Software: Code availability; Predictor variables: Data sources; Predictor
#>   variables: Temporal extent; Performance statistics: Performance on training data; Performance
#>   statistics: Performance on test data; Plausibility check: Response shapes; Plausibility check:
#>   Expert judgement; Prediction output: Prediction unit [see sdm_odmap_draft()]
```

An invalid document says where:

``` r

item$properties[["sdm:response_type"]] <- "abundance"
sdm_validate(item)$errors[, c("pointer", "message")]
#>                         pointer
#> 1 /properties/sdm:response_type
#>                                                                                                       message
#> 1 must be one of: occurrence, range, suitability, probability, density, biomass, mixed, richness, uncertainty
```

Values keyed to H3 cells need no geometry column; `sdm:spatial_key` says
where the geometry comes from and `sdm:value_column` which column holds
the value. A value and its uncertainty in one file are listed as assets
that share its `href`, one per column.

``` r

cells <- sdm_keyed_table(
  data.frame(h3 = c("85283473fffffff", "85283477fffffff"), density = c(0.12, 0.31),
             lo = c(0.08, 0.22), hi = c(0.17, 0.41)),
  key = "h3", scheme = "h3", resolution = 5,
  descriptions = c(h3 = "H3 cell index", density = "animals per square kilometre"),
  value_column = "density",
  uncertainty  = list(lo = list(type = "ci_lower", level = 0.95),
                      hi = list(type = "ci_upper", level = 0.95)))
str(cells$asset[c("type", "sdm:spatial_key", "sdm:value_column", "table:row_count")])
#> List of 4
#>  $ type            : chr "application/vnd.apache.parquet"
#>  $ sdm:spatial_key :List of 3
#>   ..$ column    : chr "h3"
#>   ..$ scheme    : chr "h3"
#>   ..$ resolution: int 5
#>  $ sdm:value_column: chr "density"
#>  $ table:row_count : int 2
str(lapply(cells$assets[-1], `[`, c("sdm:value_column", "sdm:uncertainty_type", "sdm:uncertainty_level", "sdm:of")))
#> List of 2
#>  $ data_lo:List of 4
#>   ..$ sdm:value_column     : chr "lo"
#>   ..$ sdm:uncertainty_type : chr "ci_lower"
#>   ..$ sdm:uncertainty_level: num 0.95
#>   ..$ sdm:of               : chr "data"
#>  $ data_hi:List of 4
#>   ..$ sdm:value_column     : chr "hi"
#>   ..$ sdm:uncertainty_type : chr "ci_upper"
#>   ..$ sdm:uncertainty_level: num 0.95
#>   ..$ sdm:of               : chr "data"
```

Diagnostics from a fitted model (`maxnet`, a `maxent.jar` model of
`dismo` or `predicts`, `ENMevaluation`,
[`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html), or a plain list):

``` r

set.seed(42)
d   <- data.frame(depth = runif(300, 0, 200), sst = runif(300, 5, 25))
d$p <- rbinom(300, 1, plogis(3 - 0.04 * d$depth + 0.05 * d$sst))
fit <- mgcv::gam(p ~ s(depth, k = 4) + s(sst, k = 4), data = d, family = binomial)
sdm_diagnostics_from(fit, n_points = 20)
#> <sdm_diagnostics> bundle
#> • response curves: depth, sst
#> • variable importance: 2 predictors
#> • evaluation: metrics, roc
```

Publish to a folder that is served over HTTPS:

``` r

out <- sdm_publish(catalog, file.path(work, "www"), base_url = "https://example.org/stac")
out$items$href
#> [1] "https://example.org/stac/example/items/example-gadus_morhua.json"
```

## Areas and expert reviews

A model is rarely fitted or shown over its whole bounding box.
`sdm:areas` names the areas that limited it, preferably by identifiers
of a gazetteer: where background points were drawn (role `background`)
and where the surface is kept (role `mask`). `sdm:reviews` records that
someone who knows the taxon or the region looked at the surface: who,
when, a rating from 1 to 5 and a comment.
[`sdm_add_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
and
[`sdm_add_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
add one to an Item that exists and change nothing else.

``` r

realms <- sdm_area(
  roles     = c("background", "mask"),
  title     = "Marine realms that hold at least one record",
  scheme    = "marine_realms",
  gazetteer = "https://example.org/places",
  ids       = c("marine_realms:3", "marine_realms:11"))

reviewed <- sdm_item(
  id       = "example-gadus_morhua-gam",
  props    = sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua",
                       areas = realms),
  assets   = list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
  bbox     = c(-71, 40, -65, 45),
  datetime = "2019-01-01",
  version  = "1")

reviewed <- sdm_add_review(reviewed, sdm_review(
  reviewer = sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097"),
  date     = "2026-11-20",
  rating   = 4,
  comment  = "Core range is right. Suitability at the southern edge is not supported by records.",
  version  = "1"))

cat(sdm_to_json(reviewed$properties[c("sdm:areas", "sdm:reviews")], arrays = "inline"))
#> {
#>   "sdm:areas": [
#>     {
#>       "roles": ["background", "mask"],
#>       "title": "Marine realms that hold at least one record",
#>       "scheme": "marine_realms",
#>       "gazetteer": "https://example.org/places",
#>       "ids": ["marine_realms:3", "marine_realms:11"]
#>     }
#>   ],
#>   "sdm:reviews": [
#>     {
#>       "reviewer": {
#>         "name": "Josiah Carberry",
#>         "id": "https://orcid.org/0000-0002-1825-0097"
#>       },
#>       "date": "2026-11-20",
#>       "rating": 4,
#>       "comment": "Core range is right. Suitability at the southern edge is not supported by records.",
#>       "version": "1"
#>     }
#>   ]
#> }
sdm_validate(reviewed)$ok
#> [1] TRUE
```

A STAC document is public, so a review holds no contact detail. The
reviewer is named by a persistent identifier (an ORCID iD, an
OceanExpert profile, or a URL the publisher issues), and an email
address is refused before it is written:

``` r

sdm_reviewer("Josiah Carberry", id = "reviewer@example.org")
#> Error:
#> ! Reviewer id holds an `@`, as an email address does: the schema rejects it.
#> ℹ A STAC document is public: keep email addresses and other contact details out of the record.
#> ℹ Name the reviewer by id: an ORCID iD (<https://orcid.org/0000-0002-1825-0097>), an OceanExpert
#>   profile URL, or a URL the publisher issues.
```

The same fields answer three elements of an ODMAP protocol:

``` r

draft <- sdm_odmap_draft(reviewed)
three <- draft[draft$element_id %in% c("d_bio_11", "a_plausibility_2", "p_output_2"), ]
data.frame(element = three$element, match = three$match, value = strtrim(three$value, 58))
#>            element   match                                                      value
#> 1  Background data partial Marine realms that hold at least one record, marine_realms
#> 2 Expert judgement  direct Josiah Carberry (https://orcid.org/0000-0002-1825-0097), 2
#> 3  Post-processing partial Marine realms that hold at least one record, marine_realms
```

## The hosted publish API

``` r

Sys.setenv(STACSDM_TOKEN = "...")   # or pass token =; it is never written to disk or printed
sdm_me()                                               # account, tier, quota
sdm_publish(catalog, "hosted", dry_run = TRUE)         # what would be sent, and whether it fits
sdm_publish(catalog, "hosted", review = TRUE)          # upload, then submit for review
```

Before anything is uploaded the client checks what the server would
refuse: Collection ids and Item ids the server does not take (lower-case
slugs, no `--`, never `v` and digits alone), kinds of file it does not
store (it stores COG/TIFF, Parquet, PMTiles, PNG, SVG, PDF, JSON and
CSV), and the quota, counting each Item document with its files. That
count is an estimate: the server stores a little more than it is sent
(it adds the address, size and checksum of each file to the Item), so
the check adds 2 KiB an Item, and what a publish returns and prints
(`items$bytes`, `quota`) are the server’s own figures. An asset with an
`https://` href stays where it is and costs nothing. Errors of the API
are classed conditions (`sdm_api_quota_exceeded`, `sdm_api_too_large`,
`sdm_api_invalid_item`, …) carrying the server’s own fields; the
client-side quota error (`sdm_quota_exceeded`) carries the address for
more room in `upgrade_url`. The server takes one publish or removal at a
time for an account and answers another with HTTP 409
`publish_in_progress`: the client waits (as long as `Retry-After` says)
and sends the request again, three times in all unless `tries` says
otherwise, and then stops with `sdm_api_publish_in_progress`. With
`review = TRUE` the answers to the review submissions come back in
`$review`. The base URL is `https://publish.oceanmetrics.io/v1`, or the
argument `api`, or the environment variable `STACSDM_API`.

## External tools

``` r

sdm_tools()[, c("tool", "available", "used_by")]
#>         tool available                                             used_by
#> 1      terra      TRUE     sdm_cog(), sdm_is_cog(), sdm_item_from_raster()
#> 2       gdal      TRUE                                           sdm_cog()
#> 3   gdal_cog      TRUE                                           sdm_cog()
#> 4         sf      TRUE                                      sdm_polygons()
#> 5      arrow      TRUE sdm_polygons(), sdm_keyed_table(), sdm_item_index()
#> 6 tippecanoe      TRUE                            sdm_polygons() (PMTiles)
#> 7 freestiler      TRUE sdm_polygons() (PMTiles, when tippecanoe is absent)
#> 8     rashid      TRUE   sdm_validate(level = "conformant") on a directory
```

PMTiles need `tippecanoe` on the `PATH` or the R package `freestiler`;
without either `sdm_polygons(pmtiles = FALSE)` still writes GeoParquet.
With `sf` installed,
[`sdm_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_cog.md)
embeds the statistics of each band in the file.

When Portolan’s [`rashid`](https://github.com/portolan-sdi/rashid) is on
the `PATH`, `sdm_validate(dir, level = "conformant")` runs it too
(`rashid check --json`). The minimum supported version is **0.5.1**; an
older one is named in a warning and not used. `rashid`’s own severity
decides: what it calls an error is an error, its warnings and infos are
advice, each with its rule id (`PTL-...`), JSON pointer and fix hint.
The rule families kept are GEN, STR, EXT, DAT, ZAR and LIV (readable
tree, valid STAC, declared extensions, asset bytes, hosting); the
findings of its metadata pass, which enforces Portolan’s own profile and
cannot be switched off, are left out. With `base_url` its live pass
probes that server for range requests and CORS. `rashid = "never"` skips
it.

## The specification is bundled

The JSON Schemas, the conformance fixtures, the examples and the ODMAP
crosswalk are copied from the `stac-sdm` repository by
`data-raw/sync_spec.R` into `inst/extdata/spec/`, with the commit
recorded in `SOURCE.json`. A test fails when the copy differs from a
`stac-sdm` checkout next to the package, and another asserts every
verdict of the conformance manifest:

``` r

fixtures <- sdm_conformance()
table(valid = fixtures$valid, schema = fixtures$schema)
#>        schema
#> valid   diagnostics-1.1.0 sdm-1.0.0 sdm-1.1.0
#>   FALSE                 6         4        57
#>   TRUE                  2         2        15
```

## Limits to know

Known gaps of the specification, which the package reports and does not
work around:

- A period before the year 0001 or after 9999 (a paleo or deep-time
  layer, such as the last glacial maximum at -21000) has no
  representation: `sdm:env_datetime` holds RFC 3339 date-times.
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
  refuses such a year with an error of class `sdm_no_representation` and
  does not write it; leave the field unset and name the period in
  `sdm:method_detail`.
- `sdm:temporal_interval` has no `weekly` or `daily` value.

Other limits:

- The curves of a `maxent.jar` model are computed in R from the model’s
  `lambdas`, without Java. The comparison with `maxent.jar`’s own
  predictions is a test that runs only where Java is installed.
- The dictionary of the ODMAP application is GPL-3 and is not bundled;
  [`sdm_odmap_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_read.md)
  reads the CSV a user exports from it.

## Licence

MIT. See `LICENSE`.
