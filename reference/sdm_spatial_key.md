# Spatial Key Object

Names the identifier column of a table that has no geometry column,
because the geometry of each cell or place is known elsewhere.
[`sdm_keyed_table()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_keyed_table.md)
builds it while writing the table.

## Usage

``` r
sdm_spatial_key(column, scheme = NULL, resolution = NULL, href = NULL)
```

## Arguments

- column:

  name of the identifier column

- scheme:

  identifier scheme (open vocabulary): `"h3"` and `"s2"` (give
  `resolution`), `"places"` and `"grid"` (give `href`)

- resolution:

  for a discrete global grid: the resolution of the identifiers

- href:

  where the geometries live, when they cannot be computed from the
  identifier

## Value

a named list

## Examples

``` r
sdm_spatial_key("h3", "h3", resolution = 5)
#> $column
#> [1] "h3"
#> 
#> $scheme
#> [1] "h3"
#> 
#> $resolution
#> [1] 5
#> 
sdm_spatial_key("place_id", "places", href = "https://example.org/places/sanctuaries.parquet")
#> $column
#> [1] "place_id"
#> 
#> $scheme
#> [1] "places"
#> 
#> $href
#> [1] "https://example.org/places/sanctuaries.parquet"
#> 
```
