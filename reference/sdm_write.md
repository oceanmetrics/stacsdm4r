# Write a STAC document or a diagnostics bundle as JSON

Write a STAC document or a diagnostics bundle as JSON

## Usage

``` r
sdm_write(x, path, pretty = TRUE, arrays = c("expanded", "inline"))
```

## Arguments

- x:

  a document as a nested list

- path:

  file to write; folders are created

- pretty:

  indent the output

- arrays:

  layout of arrays of scalars, `"expanded"` (default) or `"inline"`; see
  [`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md)

## Value

`path`, invisibly

## See also

[`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md)
for the rules that keep arrays arrays

## Examples

``` r
f <- tempfile(fileext = ".json")
sdm_write(sdm_catalog("example", "An example catalog"), f)
sdm_read(f)$type
#> [1] "Catalog"
```
