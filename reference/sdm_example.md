# Examples bundled from the specification

Examples bundled from the specification

## Usage

``` r
sdm_example(name = NULL)
```

## Arguments

- name:

  file name of an example, e.g. `"item-gam-diagnostics.json"`; `NULL`
  (default) lists the available names

## Value

a path, or the vector of names

## Examples

``` r
sdm_example()
#> [1] "collection.json"                  "diagnostics/gam-diagnostics.json"
#> [3] "item-am-static.json"              "item-gam-diagnostics.json"       
#> [5] "item-gm-monthly.json"             "item-h3-zonal.json"              
#> [7] "item-nc-seasonal.json"            "item-range-polygons.json"        
#> [9] "item-richness-seasonal.json"     
sdm_validate(sdm_example("item-am-static.json"))$ok
#> [1] TRUE
```
