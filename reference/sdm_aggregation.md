# Aggregation Object

How a multi-taxon value, such as species richness, was formed from
per-taxon surfaces.

## Usage

``` r
sdm_aggregation(
  method = "sum",
  of = NULL,
  level = NULL,
  group = NULL,
  n_taxa = NULL
)
```

## Arguments

- method:

  how the per-taxon surfaces were combined (open vocabulary): `"sum"`,
  `"mean"`, `"max"`, `"min"`, `"weighted_sum"`, `"weighted_mean"`

- of:

  the per-taxon quantity that was combined, preferably a response type

- level:

  taxonomic or thematic level that defines the set (open vocabulary):
  `"all"`, `"group"`, a rank such as `"family"`, or `"redlist"`

- group:

  name of the set at that level, e.g. `"shark"`, `"Cetacea"`, `"VU"`

- n_taxa:

  number of taxa combined

## Value

a named list

## Examples

``` r
sdm_aggregation("sum", of = "probability", level = "group", group = "shark", n_taxa = 12)
#> $method
#> [1] "sum"
#> 
#> $of
#> [1] "probability"
#> 
#> $level
#> [1] "group"
#> 
#> $group
#> [1] "shark"
#> 
#> $n_taxa
#> [1] 12
#> 
```
