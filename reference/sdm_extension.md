# Identifier of the SDM extension

The URL a document lists in `stac_extensions`, taken from the bundled
specification.

## Usage

``` r
sdm_extension(version = "1.1.0")
```

## Arguments

- version:

  `"1.1.0"` (default) or `"1.0.0"`

## Value

a URL

## Examples

``` r
sdm_extension()
#> [1] "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"
sdm_extension("1.0.0")
#> [1] "https://marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json"
```
