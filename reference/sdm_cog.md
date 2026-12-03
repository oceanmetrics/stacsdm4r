# Write a raster as a Cloud-Optimized GeoTIFF

Uses GDAL's COG driver through `terra` (DEFLATE compression, 256 pixel
blocks, overviews rebuilt), and can write a second copy reprojected to
EPSG:3857 on the web-map tile grid
(`TILING_SCHEME=GoogleMapsCompatible`), which tile servers and web maps
read without resampling. The result is verified with
[`sdm_is_cog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_is_cog.md).

## Usage

``` r
sdm_cog(
  src,
  dst,
  web_mercator = TRUE,
  overwrite = TRUE,
  datatype = NULL,
  resampling = "AVERAGE"
)
```

## Arguments

- src:

  a `SpatRaster`, a `Raster*` object or the path of a raster file; a
  raster without a coordinate reference system is taken to be longitude
  and latitude (EPSG:4326), with a warning

- dst:

  path of the GeoTIFF to write

- web_mercator:

  whether to also write `<dst>_3857.tif`, the EPSG:3857 copy

- overwrite:

  whether to replace existing files

- datatype:

  `terra` data type such as `"FLT4S"`; default that of `src`

- resampling:

  resampling of the overviews and of the EPSG:3857 copy: `"AVERAGE"`
  suits continuous surfaces, `"NEAREST"` categories and thresholded
  ranges

## Value

list with `path`, `bytes`, `is_cog`, `driver`, `statistics` (whether the
full band statistics were embedded) and, when written, `web_mercator` (a
list with the same elements)

## Details

When the `sf` package is installed, each band carries its statistics in
the file (minimum, maximum, mean, standard deviation and the share of
valid cells), which viewers use to stretch the values without reading
the whole raster and which Portolan's `rashid` validator requires of a
Cloud-Optimized GeoTIFF. Without `sf` the file has only the minimum and
maximum.

## Examples

``` r
r <- terra::rast(nrows = 20, ncols = 30, xmin = -71, xmax = -65, ymin = 40, ymax = 45,
  crs = "EPSG:4326", vals = runif(600))
out <- sdm_cog(r, tempfile(fileext = ".tif"))
#> Warning: GDAL Message 6: driver MEM does not support creation option COMPRESS
#> Warning: GDAL Message 6: driver MEM does not support creation option BLOCKSIZE
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEWS
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEW_RESAMPLING
#> Warning: GDAL Message 6: driver MEM does not support creation option COMPRESS
#> Warning: GDAL Message 6: driver MEM does not support creation option BLOCKSIZE
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEWS
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEW_RESAMPLING
#> Warning: GDAL Message 6: driver MEM does not support creation option TILING_SCHEME
#> Warning: GDAL Message 6: driver MEM does not support creation option WARP_RESAMPLING
out$is_cog
#> [1] TRUE
out$web_mercator$path
#> [1] "/tmp/RtmpjKL7ym/file26244a92ee35_3857.tif"
```
