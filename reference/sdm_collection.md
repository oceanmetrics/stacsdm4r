# Build a STAC Collection of SDM Items

The extent is the union of the Items, which are linked as
`./items/<id>.json` (the layout
[`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
writes). `summaries` list the values the Items take for the required
`sdm:` fields and their taxa, which is also what declares the extension
on a Collection that has no `sdm:` block of its own.

## Usage

``` r
sdm_collection(
  id,
  description,
  items = list(),
  title = NULL,
  props = NULL,
  license = "CC-BY-4.0",
  providers = NULL,
  keywords = NULL,
  links = list(),
  assets = NULL,
  item_assets = NULL,
  version = NULL,
  ...,
  sdm_version = "1.1.0",
  stac_version = "1.1.0"
)
```

## Arguments

- id:

  Collection id

- description:

  what the Collection holds

- items:

  list of Items from
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)

- title:

  human-readable title

- props:

  an `sdm:` block from
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
  for a Collection whose Items share it; `NULL` leaves the top level
  without `sdm:` fields

- license:

  SPDX identifier

- providers:

  list of providers, each a list with `name`, `roles`, `url`

- keywords:

  character vector

- links:

  further links from
  [`sdm_link()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_link.md)

- assets, item_assets:

  named lists of assets and asset definitions

- version:

  version of the Collection itself, the `version` field of the version
  extension; not the version of the SDM extension, which is
  `sdm_version`

- ...:

  further top-level fields, e.g. `"sci:citation" = "..."`

- sdm_version:

  version of the SDM extension the Collection is written for: `"1.1.0"`
  (default) or `"1.0.0"`; see
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)

- stac_version:

  STAC version to stamp: `"1.1.0"` (default) or `"1.0.0"`. Under 1.0.0
  `item_assets` is not a core field, so the identifier of the
  item-assets extension is listed when it is used.

## Value

the Collection as a nested list

## Examples

``` r
item <- sdm_item("example-gadus_morhua",
  sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
  list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
  bbox = c(-71, 40, -65, 45), datetime = "2019-01-01")
coll <- sdm_collection("example", "Example surfaces", list(item))
coll$summaries[["sdm:method"]]
#> [[1]]
#> [1] "gam"
#> 
```
