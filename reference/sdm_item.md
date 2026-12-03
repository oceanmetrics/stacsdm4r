# Build a STAC Item for an SDM surface

Assembles a STAC Item (1.1.0 unless `stac_version` says otherwise)
around a `sdm:` block and validates it. The structural extensions in use
(projection, raster, table, file, scientific, processing, version,
datacube, web-map-links) are recognised from the fields and listed in
`stac_extensions`.

## Usage

``` r
sdm_item(
  id,
  props,
  assets = list(),
  bbox = NULL,
  geometry = NULL,
  datetime = NULL,
  start_datetime = NULL,
  end_datetime = NULL,
  title = NULL,
  description = NULL,
  collection = NULL,
  links = list(),
  version = NULL,
  extensions = NULL,
  ...,
  sdm_version = "1.1.0",
  stac_version = "1.1.0"
)
```

## Arguments

- id:

  Item id; see
  [`sdm_item_id()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_id.md)

- props:

  the `sdm:` block from
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
  or
  [`sdm_from_rmm()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_from_rmm.md)

- assets:

  named list of assets from
  [`sdm_asset()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_asset.md)

- bbox:

  `c(west, south, east, north)` in longitude and latitude

- geometry:

  a GeoJSON geometry as a list; default the polygon of `bbox`

- datetime:

  the single date-time of the Item: a string, `Date` or `POSIXct`. STAC
  needs either this or both `start_datetime` and `end_datetime`; when
  neither is given, now

- start_datetime, end_datetime:

  the observation window; `datetime` is then written as `null`

- title, description:

  human-readable text

- collection:

  id of the Collection the Item belongs to

- links:

  list of links from
  [`sdm_link()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_link.md)

- version:

  version of the Item itself, the `version` field of the version
  extension (a data version such as `"v7"`); not the version of the SDM
  extension, which is `sdm_version`

- extensions:

  further extension identifiers to list

- ...:

  further properties, e.g. `"sci:citation" = "..."`,
  `"processing:lineage" = "..."`

- sdm_version:

  version of the SDM extension the Item is written for: `"1.1.0"`
  (default) or `"1.0.0"`. It decides the identifier in `stac_extensions`
  and with it the schema the Item is checked against. Build `props` with
  the same `version` in
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md).

- stac_version:

  STAC version to stamp: `"1.1.0"` (default) or `"1.0.0"`

## Value

the Item as a nested list; write it with
[`sdm_write()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write.md)

## Examples

``` r
item <- sdm_item(
  id     = sdm_item_id("example", "Gadus morhua", "gam"),
  props  = sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
  assets = list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
  bbox   = c(-71, 40, -65, 45),
  datetime = "2019-01-01")
item$stac_extensions
#> [[1]]
#> [1] "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"
#> 
```
