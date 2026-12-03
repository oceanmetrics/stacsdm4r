# Write values keyed to existing geometry as plain Parquet

The representation of the extension for cells or places whose geometry
already exists elsewhere: an H3 cell, whose shape follows from its
identifier, or a place in a gazetteer. The table has no geometry column;
`sdm:spatial_key` names the identifier column and says where the
geometry comes from.

## Usage

``` r
sdm_keyed_table(
  df,
  key,
  scheme,
  resolution = NULL,
  href = NULL,
  path = tempfile(fileext = ".parquet"),
  descriptions = NULL,
  value_column = NULL,
  uncertainty = NULL,
  asset_key = "data"
)
```

## Arguments

- df:

  data frame with the identifier column and one or more value columns;
  an `sf` object is refused, because a keyed table has no geometry

- key:

  name of the identifier column

- scheme:

  identifier scheme: `"h3"`, `"s2"` (give `resolution`), `"places"`,
  `"grid"` (give `href`), or another (open vocabulary)

- resolution:

  resolution of the identifiers of a discrete global grid

- href:

  where the geometries live, when they cannot be computed from the
  identifier

- path:

  Parquet file to write

- descriptions:

  named character vector or list: a description for each column

- value_column:

  name of the column that holds the value (`sdm:value_column`), or
  several: the file is then listed once per value column, as assets that
  share its `href`

- uncertainty:

  which value columns are an uncertainty of another, named by column:
  the `sdm:uncertainty_type` alone (`c(se = "se")`), or a list with
  `type` and optionally `level` (`sdm:uncertainty_level`), `of` (the
  value column it qualifies; default the first that is not an
  uncertainty) and `title`, e.g.
  `list(lo = list(type = "ci_lower", level = 0.95), hi = list(type = "ci_upper", level = 0.95))`

- asset_key:

  key of the data asset in `assets`

## Value

list with `path`, `bytes`, `spatial_key` (the `sdm:spatial_key` object),
`asset` (the `data` asset with `sdm:spatial_key`, `table:columns`,
`table:row_count`, size, checksum and, when given, `sdm:value_column`)
and `assets` (every asset of the file, named by key, as
[`sdm_polygons()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_polygons.md)
returns them; pass it as the `assets` of
[`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md))

## Details

Name the column that holds the value with `value_column`
(`sdm:value_column`), and describe the columns with `descriptions`,
which are written to `table:columns`. A table that holds a value and its
uncertainty as columns is one file listed as several assets: give every
value column, and say in `uncertainty` which of them qualify another.

## Examples

``` r
df  <- data.frame(h3 = c("85283473fffffff", "85283477fffffff"), value = c(0.12, 0.31),
  lo = c(0.08, 0.22), hi = c(0.17, 0.41))
out <- sdm_keyed_table(df, key = "h3", scheme = "h3", resolution = 5,
  descriptions = c(h3 = "H3 cell index", value = "mean density (animals_km2)"),
  value_column = "value",
  uncertainty  = list(lo = list(type = "ci_lower", level = 0.95),
                      hi = list(type = "ci_upper", level = 0.95)))
str(out$spatial_key)
#> List of 3
#>  $ column    : chr "h3"
#>  $ scheme    : chr "h3"
#>  $ resolution: int 5
names(out$assets)
#> [1] "data"    "data_lo" "data_hi"
out$assets$data_lo[c("roles", "sdm:value_column", "sdm:uncertainty_level", "sdm:of")]
#> $roles
#> $roles[[1]]
#> [1] "uncertainty"
#> 
#> 
#> $`sdm:value_column`
#> [1] "lo"
#> 
#> $`sdm:uncertainty_level`
#> [1] 0.95
#> 
#> $`sdm:of`
#> [1] "data"
#> 
```
