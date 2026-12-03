# Write a Collection and its Items as a static catalog

Lays the files out the way a federation node serves them:

## Usage

``` r
sdm_write_catalog(
  dir,
  collection,
  items = list(),
  catalog = NULL,
  index = TRUE
)
```

## Arguments

- dir:

  folder to write to

- collection:

  Collection from
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md)

- items:

  list of Items from
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md);
  default none beyond those the Collection links

- catalog:

  Catalog from
  [`sdm_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_catalog.md)
  for a new folder; default a minimal one

- index:

  whether to write the item index with
  [`sdm_item_index()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_index.md)
  (needs the `arrow` package; skipped with a message when it is missing)

## Value

invisibly, the paths written, as a list with `catalog`, `collection`,
`items`, `index`, `assets`

## Details

    <dir>/catalog.json
    <dir>/<collection id>/collection.json
    <dir>/<collection id>/items.parquet          the item index
    <dir>/<collection id>/items/<item id>.json
    <dir>/<collection id>/items/<asset files>

An asset whose `href` is a local file is copied next to its Item and
linked relatively; a URL is left as it is. Links between the nodes are
relative, so the folder works wherever it is served from;
[`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md)
adds absolute `self` links for a known address. An existing
`catalog.json` is kept and gets the Collection as a child (once); an
existing `collection.json` is replaced.

## Examples

``` r
item <- sdm_item("example-gadus_morhua",
  sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
  list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
  bbox = c(-71, 40, -65, 45), datetime = "2019-01-01")
dir <- file.path(tempdir(), "example-catalog")
out <- sdm_write_catalog(dir, sdm_collection("example", "Example surfaces", list(item)),
  list(item), index = FALSE)
list.files(dir, recursive = TRUE)
#> [1] "catalog.json"                           
#> [2] "example/collection.json"                
#> [3] "example/items/example-gadus_morhua.json"
```
