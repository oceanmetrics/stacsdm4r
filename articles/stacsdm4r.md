# Quick start: from a raster to a published, validated STAC catalog

`stacsdm4r` implements the [`sdm`
extension](https://github.com/oceanmetrics/stac-sdm) of STAC for species
distribution models, in five layers: **describe** a surface, **convert**
it to a cloud-native file, **assemble** STAC documents, **validate**
them, and **publish** them. Everything below runs offline; the raster is
synthetic and every address is under `https://example.org/`.

``` r

library(stacsdm4r)
```

## Describe

[`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
builds the `sdm:` block and checks it against the JSON Schema of the
extension, so a wrong value stops here and not in a catalog.

``` r

props <- sdm_props(
  response_type     = "probability",
  method            = "gam",
  source_authority  = "Example Marine Institute",
  temporal_interval = "annual",
  taxon             = sdm_taxon("Gadus morhua", "Atlantic cod", authorities = c(worms = 126436)),
  value_unit        = "unitless",
  value_range       = c(0, 1),
  env_datetime      = c(2019, 2019),
  predictors        = list(
    sdm_predictor("depth", unit = "m", temporal = "static", importance = 0.62),
    sdm_predictor("bottom_temperature", unit = "degC", temporal = "dynamic", importance = 0.38)),
  evaluation        = sdm_evaluation(
    sdm_metric("auc", 0.93, "train"),
    sdm_metric("auc", 0.88, "cv")))
names(props)
#>  [1] "sdm:response_type"     "sdm:value_unit"        "sdm:value_range"       "sdm:method"           
#>  [5] "sdm:source_authority"  "sdm:predictors"        "sdm:temporal_interval" "sdm:taxon"            
#>  [9] "sdm:evaluation"        "sdm:env_datetime"
```

``` r

sdm_props("abundance", "gam", "Example Marine Institute")
#> Error:
#> ! Invalid sdm: block (SDM extension 1.1.0):
#> ✖ sdm:response_type: must be one of: occurrence, range, suitability, probability, density, biomass,
#>   mixed, richness, uncertainty
```

## Convert

A raster becomes a Cloud-Optimized GeoTIFF, with a second copy on the
web-map tile grid.

``` r

set.seed(1)
r <- terra::rast(nrows = 60, ncols = 80, xmin = -71, xmax = -65, ymin = 40, ymax = 45,
                 crs = "EPSG:4326", vals = runif(4800))
work <- file.path(tempdir(), "quickstart")
cog  <- sdm_cog(r, file.path(work, "src", "gadus_morhua_2019.tif"))
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> COMPRESS
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> BLOCKSIZE
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> OVERVIEWS
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> OVERVIEW_RESAMPLING
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> COMPRESS
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> BLOCKSIZE
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> OVERVIEWS
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> OVERVIEW_RESAMPLING
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> TILING_SCHEME
#> Warning in x@pntr$writeRaster(opt): GDAL Message 6: driver MEM does not support creation option
#> WARP_RESAMPLING
c(cog$is_cog, cog$web_mercator$is_cog)
#> [1] TRUE TRUE
```

Polygons go to GeoParquet and PMTiles with
[`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md),
and values keyed to H3 cells or gazetteer places to plain Parquet with
[`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md);
[`sdm_tools()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_tools.md)
reports which external tools are available.

## Assemble

The Item takes its footprint, projection and band statistics from the
file.

``` r

item <- sdm_item_from_raster(
  cog, props,
  id             = sdm_item_id("example", "Gadus morhua", "2019"),
  title          = "Probability of occurrence of Atlantic cod, 2019",
  start_datetime = "2019-01-01",
  end_datetime   = "2019-12-31",
  version        = "1")
item$id
#> [1] "example-gadus_morhua-2019"
names(item$assets)
#> [1] "data"   "visual"
```

The numbers behind the diagnostic figures travel as one JSON file, the
diagnostics bundle.
[`sdm_diagnostics_from()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics_from.md)
builds it from a fitted `maxnet`, `ENMevaluation` or
[`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html) object; here it is
built by hand.

``` r

bundle <- sdm_diagnostics(
  response_curves = list(
    sdm_response_curve("depth", x = c(0, 100, 200, 400), y = c(0.2, 0.7, 0.5, 0.1), type = "smooth", unit = "m"),
    sdm_response_curve("bottom_temperature", x = c(2, 6, 10, 14), y = c(0.6, 0.7, 0.4, 0.1), type = "smooth")),
  variable_importance = c(depth = 0.62, bottom_temperature = 0.38),
  evaluation = list(roc = sdm_roc(c(1, 1, 0, 1, 0, 0), c(0.9, 0.8, 0.7, 0.6, 0.3, 0.1), partition = "cv")),
  path = file.path(work, "src", "diagnostics.json"))
item <- sdm_add_diagnostic(item, bundle)
```

A Collection spans its Items, and
[`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
lays everything out as a static catalog with relative links, the asset
files next to their Item, and a Parquet index of the Items.

``` r

collection <- sdm_collection("example", "Example distribution models", list(item),
                             title = "Example models", license = "CC-BY-4.0")
catalog_dir <- file.path(work, "catalog")
sdm_write_catalog(catalog_dir, collection, list(item))
list.files(catalog_dir, recursive = TRUE)
#> [1] "catalog.json"                                 "example/collection.json"                     
#> [3] "example/items.parquet"                        "example/items/diagnostics.json"              
#> [5] "example/items/example-gadus_morhua-2019.json" "example/items/gadus_morhua_2019_3857.tif"    
#> [7] "example/items/gadus_morhua_2019.tif"
```

## Validate

Level `valid` checks the documents against the schema. Level
`conformant` also opens the files: a GeoTIFF must be cloud-optimized, a
Parquet file must have its footer, sizes and checksums must match.
Advice lists what the specification recommends and the documents lack;
it never fails a document.

``` r

v <- sdm_validate(catalog_dir, level = "conformant", rashid = "never")
v$ok
#> [1] TRUE
v$level
#> [1] "conformant"
v$advice[, c("file", "rule")]
#>                                           file              rule
#> 1                                 catalog.json catalog-no-fields
#> 2                      example/collection.json   http-not-probed
#> 3 example/items/example-gadus_morhua-2019.json   http-not-probed
#> 4 example/items/example-gadus_morhua-2019.json    report-missing
#> 5 example/items/example-gadus_morhua-2019.json    odmap-coverage
```

Errors come with a JSON Pointer:

``` r

bad <- item
bad$properties[["sdm:response_type"]] <- "abundance"
bad$properties[["sdm:colour"]]        <- "blue"
sdm_validate(bad)$errors[, c("pointer", "message")]
#>                         pointer
#> 1        /properties/sdm:colour
#> 2 /properties/sdm:response_type
#>                                                                                                       message
#> 1       unknown field 'sdm:colour': the sdm: namespace is closed, keep producer fields in their own namespace
#> 2 must be one of: occurrence, range, suitability, probability, density, biomass, mixed, richness, uncertainty
```

## Reporting standards

The crosswalk of the specification maps the elements of the ODMAP
protocol to fields of the catalog, so a protocol can be started from
what the Item already says, and a finished one can be checked for gaps.

``` r

draft <- sdm_odmap_draft(item)
head(draft[!is.na(draft$value), c("element", "value")], 6)
#>          element                                              value
#> 1    Study title    Probability of occurrence of Atlantic cod, 2019
#> 2   Author names                           Example Marine Institute
#> 6  Target output                                        probability
#> 7    Focal Taxon                        Gadus morhua (Atlantic cod)
#> 8       Location bbox: -71, 40, -65, 45; geometry: Polygon geometry
#> 9 Spatial extent bbox: -71, 40, -65, 45; geometry: Polygon geometry
```

## Publish

To a folder served over HTTPS: the catalog is copied, and with
`base_url` every asset href and `self` link is made absolute.

``` r

out <- sdm_publish(catalog_dir, file.path(work, "www"), base_url = "https://example.org/stac")
out$items[, c("collection", "id", "href")]
#>   collection                        id
#> 1    example example-gadus_morhua-2019
#>                                                                    href
#> 1 https://example.org/stac/example/items/example-gadus_morhua-2019.json
```

To a STAC API with the transaction extension, or to the hosted Ocean
Metrics publish API. The token is read from the environment variable
`STACSDM_TOKEN`; it is never written to disk or printed. The quota is
checked before anything is uploaded, from an estimate of what will be
stored; the sizes a publish returns are the server’s.

``` r

sdm_publish(catalog_dir, "https://stac.example.org/api", base_url = "https://example.org/stac")

sdm_me()$tier
sdm_publish(catalog_dir, "hosted", dry_run = TRUE)$quota$message
sdm_publish(catalog_dir, "hosted", review = TRUE, note = "First version.")
```

## Read

[`sdm_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read.md)
reads an Item, Collection or Catalog from a path or a URL, and
[`sdm_read_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read_index.md)
the Items of a Collection from its Parquet index, without opening one
file per Item.

``` r

items <- sdm_read_index(file.path(catalog_dir, "example", "items.parquet"))
items[[1]]$properties[["sdm:taxon"]]$scientific_name
#> [1] "Gadus morhua"
```

Catalogs behind a STAC API are searched with
[`rstac`](https://brazil-data-cube.github.io/rstac/); what it returns
can be validated as it is.

``` r

library(rstac)
found <- stac("https://stac.example.org/api") |>
  stac_search(collections = "example", bbox = c(-71, 40, -65, 45), limit = 10) |>
  get_request()
sdm_validate(found)$ok
vapply(found$features, function(f) f$properties[["sdm:method"]], character(1))
```
