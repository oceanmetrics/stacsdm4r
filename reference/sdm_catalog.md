# Build a STAC Catalog

The root of a static catalog: a node of the federation keeps one at
`catalog.json`.

## Usage

``` r
sdm_catalog(
  id,
  description,
  title = NULL,
  children = list(),
  links = list(),
  stac_version = "1.1.0"
)
```

## Arguments

- id:

  Catalog id

- description:

  what the Catalog holds

- title:

  human-readable title

- children:

  Collections (from
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md))
  or their ids, linked as `./<id>/collection.json`

- links:

  further links from
  [`sdm_link()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_link.md)

- stac_version:

  STAC version to stamp: `"1.1.0"` (default) or `"1.0.0"`

## Value

the Catalog as a nested list

## Examples

``` r
sdm_catalog("example", "SDM surfaces of the Example Marine Institute", children = "ranges")$links
#> [[1]]
#> [[1]]$rel
#> [1] "root"
#> 
#> [[1]]$href
#> [1] "./catalog.json"
#> 
#> [[1]]$type
#> [1] "application/json"
#> 
#> 
#> $ranges
#> $ranges$rel
#> [1] "child"
#> 
#> $ranges$href
#> [1] "./ranges/collection.json"
#> 
#> $ranges$type
#> [1] "application/json"
#> 
#> 
```
