# Merge an Item into a Collection

Adds the Item link (or replaces it, by id), widens the spatial and
temporal extent and adds the Item's values to `summaries`. A pure
function: merging the same Item twice changes nothing, which is what
makes publishing idempotent.

## Usage

``` r
sdm_collection_merge(collection, item)
```

## Arguments

- collection:

  Collection from
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md)
  or
  [`sdm_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read.md)

- item:

  Item from
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)

## Value

the updated Collection

## Examples

``` r
mk <- function(id, bbox) sdm_item(id,
  sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
  list(data = sdm_asset("https://example.org/sdm/surface.tif")), bbox = bbox,
  datetime = "2019-01-01")
coll <- sdm_collection("example", "Example surfaces", list(mk("a", c(-71, 40, -65, 45))))
coll <- sdm_collection_merge(coll, mk("b", c(-60, 30, -50, 42)))
unlist(coll$extent$spatial$bbox)
#> [1] -71  30 -50  45
```
