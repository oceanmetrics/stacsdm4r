# A STAC link

A STAC link

## Usage

``` r
sdm_link(rel, href, type = NULL, title = NULL, ...)
```

## Arguments

- rel:

  relation, e.g. `"self"`, `"canonical"`, `"via"`, `"describedby"`,
  `"pmtiles"`

- href:

  target

- type:

  media type of the target

- title:

  human-readable title

- ...:

  further fields, e.g. `"pmtiles:layers" = "range"`

## Value

a named list

## Examples

``` r
sdm_link("pmtiles", "https://example.org/range.pmtiles", "application/vnd.pmtiles",
  "pmtiles:layers" = "range")
#> $rel
#> [1] "pmtiles"
#> 
#> $href
#> [1] "https://example.org/range.pmtiles"
#> 
#> $type
#> [1] "application/vnd.pmtiles"
#> 
#> $`pmtiles:layers`
#> [1] "range"
#> 
```
