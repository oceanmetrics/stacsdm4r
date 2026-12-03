# A STAC asset with its SDM fields

Fills `file:size` and `file:checksum` from the file when it is local,
guesses the media type from the extension and checks the `sdm:` fields
against the bundled schema.

## Usage

``` r
sdm_asset(
  href,
  roles = "data",
  title = NULL,
  description = NULL,
  type = sdm_media_type(href),
  path = NULL,
  ...,
  value_column = NULL,
  uncertainty_level = NULL,
  version = "1.1.0"
)
```

## Arguments

- href:

  where the asset is: a URL, or the path of a local file (which
  [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
  copies next to the Item and links relatively)

- roles:

  asset roles; the extension recommends `"data"`, `"uncertainty"`,
  `"observations"`, `"effort"`, `"predictor"`, `"model"`, `"code"`,
  `"diagnostic"`, `"report"`, `"taxa"`, and `"area"` for the polygons of
  an area that
  [`sdm_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_area.md)
  names by `asset`

- title, description:

  human-readable text

- type:

  media type; default from the extension of `href`

- path:

  local file to read size and checksum from; default `href` when that is
  a file

- ...:

  further fields: a name without a namespace gets the `sdm:` prefix
  (`uncertainty_type = "se"`, `of = "data"`, `diagnostic = "roc"`,
  `predictor = "depth"`, `report_standard = "odmap"`,
  `spatial_key = sdm_spatial_key(...)`, `month = 2`,
  `season = "winter"`); a namespaced name such as `"raster:bands"`
  passes through

- value_column:

  for a table asset (GeoParquet, or Parquet keyed by `sdm:spatial_key`):
  the one column that holds the value the asset stands for
  (`sdm:value_column`). A table with several value columns, such as a
  mean and its uncertainty, is listed as several assets with the same
  `href` and a different `value_column` each;
  [`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md)
  and
  [`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md)
  build them. Since 1.1.0.

- uncertainty_level:

  for an uncertainty asset of type `ci_lower` or `ci_upper`: the level
  of the interval (`0.95`); of type `quantile`: the probability of the
  quantile (`0.05`). A proportion greater than 0 and less than 1
  (`sdm:uncertainty_level`); it does not apply to `se`, `sd`, `cv` or
  `range`. Since 1.1.0.

- version:

  version of the extension to check the `sdm:` fields against: `"1.1.0"`
  (default) or `"1.0.0"`

## Value

a named list

## Examples

``` r
sdm_asset("https://example.org/sdm/probability_se.tif", roles = "uncertainty",
  title = "Standard error", uncertainty_type = "se", of = "data")
#> $href
#> [1] "https://example.org/sdm/probability_se.tif"
#> 
#> $type
#> [1] "image/tiff; application=geotiff; profile=cloud-optimized"
#> 
#> $title
#> [1] "Standard error"
#> 
#> $roles
#> $roles[[1]]
#> [1] "uncertainty"
#> 
#> 
#> $`sdm:uncertainty_type`
#> [1] "se"
#> 
#> $`sdm:of`
#> [1] "data"
#> 
```
