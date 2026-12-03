# Test whether a GeoTIFF is cloud-optimized

Inspects what GDAL reports: a file is accepted when GDAL says
`LAYOUT=COG`, or, for a file written without the COG driver, when it is
tiled and carries overviews (or is too small to need them: at most 512
pixels on its longer side).

## Usage

``` r
sdm_is_cog(path)
```

## Arguments

- path:

  path of a GeoTIFF, or its URL (read through GDAL's `/vsicurl/`)

## Value

`TRUE` or `FALSE`

## Examples

``` r
r <- terra::rast(nrows = 20, ncols = 30, vals = runif(600))
sdm_is_cog(sdm_cog(r, tempfile(fileext = ".tif"), web_mercator = FALSE)$path)
#> Warning: GDAL Message 6: driver MEM does not support creation option COMPRESS
#> Warning: GDAL Message 6: driver MEM does not support creation option BLOCKSIZE
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEWS
#> Warning: GDAL Message 6: driver MEM does not support creation option OVERVIEW_RESAMPLING
#> [1] TRUE
```
