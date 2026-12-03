# Build a STAC Item from a raster file

Fills what can be read from the file, so it cannot disagree with it: the
bounding box and geometry, the projection extension (`proj:code`,
`proj:shape`, `proj:transform`, `proj:bbox`), the raster extension
(`raster:bands` with data type, nodata and statistics) and the file
extension (`file:size`, `file:checksum`).

## Usage

``` r
sdm_item_from_raster(
  x,
  props,
  id = NULL,
  href = NULL,
  asset_key = "data",
  asset_title = NULL,
  assets = list(),
  stats = TRUE,
  ...
)
```

## Arguments

- x:

  path of a GeoTIFF (ideally from
  [`sdm_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_cog.md)),
  or the list
  [`sdm_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_cog.md)
  returns, whose EPSG:3857 copy is then added as a second asset with
  role `visual`

- props:

  the `sdm:` block from
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)

- id:

  Item id; default the file name without its extension

- href:

  where the file will be served from; default the local path, which
  [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
  copies next to the Item and links relatively

- asset_key:

  key of the data asset

- asset_title:

  title of the data asset

- assets:

  further assets (named list of
  [`sdm_asset()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_asset.md)),
  e.g. uncertainty and diagnostics

- stats:

  whether to compute band statistics, which reads the whole raster

- ...:

  further arguments of
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md),
  such as `title`, `datetime`, `collection`

## Value

the Item as a nested list

## Examples

``` r
r   <- terra::rast(nrows = 20, ncols = 30, xmin = -71, xmax = -65, ymin = 40, ymax = 45,
  crs = "EPSG:4326", vals = runif(600))
cog <- sdm_cog(r, tempfile(fileext = ".tif"), web_mercator = FALSE)
#> Warning: GDAL Message 6: driver MEM does not support creation option COMPRESS
#> Warning: GDAL Message 6: driver MEM does not support creation option BLOCKSIZE
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEWS
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEW_RESAMPLING
item <- sdm_item_from_raster(cog,
  props = sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
  id = "example-gadus_morhua", datetime = "2019-01-01")
item$assets$data[["proj:shape"]]
#> [1] 20 30
```
