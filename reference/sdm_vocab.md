# Closed vocabularies of the SDM extension

Read from the bundled JSON Schema, so they cannot drift from what
[`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
accepts.

## Usage

``` r
sdm_vocab(field = NULL, version = "1.1.0")
```

## Arguments

- field:

  one of `"response_type"`, `"temporal_interval"`, `"season"`,
  `"uncertainty_type"`, `"redlist_code"`, `"predictor_temporal"`; `NULL`
  (default) returns all of them as a list

- version:

  version of the extension

## Value

a character vector, or a named list of them

## Examples

``` r
sdm_vocab("response_type")
#> [1] "occurrence"  "range"       "suitability" "probability" "density"    
#> [6] "biomass"     "mixed"       "richness"    "uncertainty"
sdm_vocab("temporal_interval", version = "1.0.0")
#> [1] "static"   "monthly"  "seasonal"
```
