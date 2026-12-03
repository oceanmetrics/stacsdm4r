# Taxon Object

Taxon Object

## Usage

``` r
sdm_taxon(
  scientific_name,
  common_name = NULL,
  authorities = NULL,
  group = NULL,
  redlist_code = NULL,
  version = "1.1.0",
  check = TRUE
)
```

## Arguments

- scientific_name:

  accepted scientific name

- common_name:

  common name

- authorities:

  identifiers keyed by authority (`worms`, `gbif`, `itis`, `iucn`,
  `botw`), as a named vector or list

- group:

  coarse group, e.g. `"fish"`, `"bird"`, `"mammal"`, `"reptile"`,
  `"invertebrate"`

- redlist_code:

  IUCN Red List code; see `sdm_vocab("redlist_code")`

- version:

  version of the extension to check against: `"1.1.0"` (default) or
  `"1.0.0"`

- check:

  whether to check the object against the JSON Schema of `version`

## Value

a named list

## Examples

``` r
sdm_taxon("Gadus morhua", "Atlantic cod", c(worms = 126436, gbif = 2218468), "fish", "VU")
#> $scientific_name
#> [1] "Gadus morhua"
#> 
#> $common_name
#> [1] "Atlantic cod"
#> 
#> $group
#> [1] "fish"
#> 
#> $authorities
#> $authorities$worms
#> [1] 126436
#> 
#> $authorities$gbif
#> [1] 2218468
#> 
#> 
#> $redlist_code
#> [1] "VU"
#> 
```
