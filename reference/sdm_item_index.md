# Write the one-file index of a Collection's Items

A Parquet file with one row per Item, so a harvester or a client reads a
whole Collection in one request instead of one per Item. It follows the
layout of stac-geoparquet for the columns a catalog is filtered by
(`id`, `collection`, `geometry` as WKB with GeoParquet metadata, `bbox`,
`datetime`, `start_datetime`, `end_datetime`, and the scalar `sdm:`
fields under their own names), and keeps the complete Item as a JSON
string in the column `item`, from which
[`sdm_read_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read_index.md)
restores it exactly. `assets` and `links` are JSON strings too.

## Usage

``` r
sdm_item_index(items, path)
```

## Arguments

- items:

  list of Items

- path:

  Parquet file to write

## Value

`path`, invisibly

## Details

Link the file from the Collection as an asset with the key `items`, the
media type `application/vnd.apache.parquet` and the role
`collection-mirror`;
[`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
does that.

## Examples

``` r
item <- sdm_read(sdm_example("item-am-static.json"))
f <- sdm_item_index(list(item), tempfile(fileext = ".parquet"))
names(arrow::read_parquet(f))
#>  [1] "type"                  "stac_version"          "id"                   
#>  [4] "stac_extensions"       "collection"            "datetime"             
#>  [7] "start_datetime"        "end_datetime"          "title"                
#> [10] "sdm:response_type"     "sdm:method"            "sdm:source_authority" 
#> [13] "sdm:temporal_interval" "sdm:value_unit"        "sdm:taxon"            
#> [16] "assets"                "links"                 "item"                 
#> [19] "bbox"                  "geometry"             
```
