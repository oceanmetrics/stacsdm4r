# Read the Items of an item index

Read the Items of an item index

## Usage

``` r
sdm_read_index(path)
```

## Arguments

- path:

  path of a Parquet file written by
  [`sdm_item_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_index.md)
  (any Parquet file with the complete Item as JSON in a column `item`)

## Value

list of Items

## Examples

``` r
item <- sdm_read(sdm_example("item-am-static.json"))
f <- sdm_item_index(list(item), tempfile(fileext = ".parquet"))
sdm_read_index(f)[[1]]$id
#> [1] "msens-v7-am_0.05-Gadus_morhua"
```
