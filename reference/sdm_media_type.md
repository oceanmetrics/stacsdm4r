# Media type of a file from its extension

Media type of a file from its extension

## Usage

``` r
sdm_media_type(path)
```

## Arguments

- path:

  file name, path or URL

## Value

the media type, or `NULL` when the extension is not known

## Examples

``` r
sdm_media_type("surface.tif")
#> [1] "image/tiff; application=geotiff; profile=cloud-optimized"
sdm_media_type("cells.parquet")
#> [1] "application/vnd.apache.parquet"
```
