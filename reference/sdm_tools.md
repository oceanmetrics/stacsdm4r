# External tools the converters use

Checks at run time what is available: the GDAL COG driver (through
`terra`), `tippecanoe` or the `freestiler` package for PMTiles, `arrow`
and `sf` for Parquet and GeoParquet, and Portolan's `rashid` validator
(version 0.5.1 or later; an older one is listed as not available, with
its version).

## Usage

``` r
sdm_tools()
```

## Value

data frame with `tool`, `available`, `detail` (version or path) and
`used_by`

## Examples

``` r
sdm_tools()
#>         tool available     detail
#> 1      terra      TRUE     1.9.60
#> 2       gdal      TRUE     3.12.2
#> 3   gdal_cog      TRUE COG driver
#> 4         sf      TRUE      1.1.3
#> 5      arrow      TRUE   26.0.1.1
#> 6 tippecanoe     FALSE       <NA>
#> 7 freestiler      TRUE      0.3.0
#> 8     rashid     FALSE       <NA>
#>                                               used_by
#> 1     sdm_cog(), sdm_is_cog(), sdm_item_from_raster()
#> 2                                           sdm_cog()
#> 3                                           sdm_cog()
#> 4                                      sdm_polygons()
#> 5 sdm_polygons(), sdm_keyed_table(), sdm_item_index()
#> 6                            sdm_polygons() (PMTiles)
#> 7 sdm_polygons() (PMTiles, when tippecanoe is absent)
#> 8   sdm_validate(level = "conformant") on a directory
```
