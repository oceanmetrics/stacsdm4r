# Area Object

One area that limited the model, for `sdm:areas`: where background or
pseudo-absence points were drawn (role `background`), or where the
predicted surface is kept (role `mask`). With it a reader does not take
"no value here" for "not suitable here".

## Usage

``` r
sdm_area(
  roles,
  title = NULL,
  description = NULL,
  scheme = NULL,
  gazetteer = NULL,
  ids = NULL,
  asset = NULL,
  href = NULL,
  citation = NULL
)
```

## Arguments

- roles:

  what the area was used for (open vocabulary), one or more of
  `"background"` (background or pseudo-absence points were drawn inside
  it) and `"mask"` (the predicted surface is kept only inside it)

- title:

  name of the area or of the set of areas

- description:

  how the area was chosen or made, e.g. the regions that hold at least
  one record, or a buffer distance

- scheme:

  the set of areas it comes from (open vocabulary): `"marine_realms"`,
  `"fao_areas"`, `"iucn_range"`, `"worms_distribution"`, `"eez"`,
  `"lme"`, `"meow"`, and for areas computed from the records `"buffer"`,
  `"convex_hull"`

- gazetteer:

  URL of the gazetteer in which `ids` resolve to geometries

- ids:

  identifiers of the areas within the gazetteer: a character vector,
  whole numbers (written as integers), or a list that mixes the two

- asset:

  key of an asset in the same Item or Collection, with role `"area"`,
  that holds the geometry

- href:

  URL of the geometry, or of the dataset it was taken from

- citation:

  reference for the set of areas, with its DOI where there is one

## Value

a named list; `roles` and `ids` are lists, so that they are written as
JSON arrays whatever their length

## Details

Give the geometry in a form a client can fetch: `gazetteer` with `ids`
when the areas are entries of a gazetteer (preferred: the same
identifiers then mean the same polygons in every catalog), otherwise
`asset` (the key of an asset with role `area`) or `href`.
[`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md)
advises when an area has none of them.

## See also

[`sdm_add_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
to add one to an Item that exists

## Examples

``` r
sdm_area(c("background", "mask"), title = "Marine realms that hold at least one record",
  scheme = "marine_realms", gazetteer = "https://example.org/places",
  ids = c("marine_realms:3", "marine_realms:11"))
#> $roles
#> $roles[[1]]
#> [1] "background"
#> 
#> $roles[[2]]
#> [1] "mask"
#> 
#> 
#> $title
#> [1] "Marine realms that hold at least one record"
#> 
#> $scheme
#> [1] "marine_realms"
#> 
#> $gazetteer
#> [1] "https://example.org/places"
#> 
#> $ids
#> $ids[[1]]
#> [1] "marine_realms:3"
#> 
#> $ids[[2]]
#> [1] "marine_realms:11"
#> 
#> 
sdm_area("mask", scheme = "iucn_range", asset = "range")
#> $roles
#> $roles[[1]]
#> [1] "mask"
#> 
#> 
#> $scheme
#> [1] "iucn_range"
#> 
#> $asset
#> [1] "range"
#> 
```
