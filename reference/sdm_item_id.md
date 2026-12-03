# Deterministic STAC Item id from its parts

Slugs each part with
[`sdm_slug()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_slug.md)
and joins them with a dash. The same inputs always give the same id, so
publishing the same surface again overwrites it instead of duplicating
it.

## Usage

``` r
sdm_item_id(...)
```

## Arguments

- ...:

  character parts, e.g. producer, taxon, method, variant; `NULL` and
  empty parts are dropped

## Value

a string

## Examples

``` r
sdm_item_id("example", "Gadus morhua", "gam", 2019)
#> [1] "example-gadus_morhua-gam-2019"
```
