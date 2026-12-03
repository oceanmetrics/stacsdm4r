# Read a STAC document or a diagnostics bundle

A thin helper over `jsonlite`: arrays stay lists, so that
[`sdm_write()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write.md)
writes back what was read. The place the document was read from is kept
in the attribute `sdm_source`, which
[`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
uses to resolve relative asset hrefs.

## Usage

``` r
sdm_read(x)
```

## Arguments

- x:

  path or URL of a JSON document, or a JSON string

## Value

the document as a nested list

## Examples

``` r
item <- sdm_read(sdm_example("item-am-static.json"))
item$properties[["sdm:method"]]
#> [1] "env_envelope"
```
