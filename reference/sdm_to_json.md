# Serialise a STAC document to JSON

Arrays stay arrays: `jsonlite` turns every vector of length one into a
scalar when it unboxes, so `roles = "data"` would be written as a
string. Here the keys that STAC and the extension define as arrays
(`stac_extensions`, `roles`, `bbox`, `keywords`, `links`,
`sdm:predictors`, `sdm:derived_from`, `raster:bands`, the `roles` and
`ids` of an area, the arrays of a diagnostics bundle, every entry of
`summaries`, ...) are written as arrays whatever their length, and so is
anything wrapped in [`I()`](https://rdrr.io/r/base/AsIs.html). An array
of objects, such as `sdm:areas` and `sdm:reviews`, is an unnamed list,
which is an array at any length:
[`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md),
[`sdm_add_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
and
[`sdm_add_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
build it from one object or several. An object, such as the `reviewer`
of a review, stays an object. Empty `assets` and `properties` are
written as objects, `NULL` as `null`, and numbers with full precision.

## Usage

``` r
sdm_to_json(x, pretty = TRUE, arrays = c("expanded", "inline"))
```

## Arguments

- x:

  a document as a nested list

- pretty:

  indent the output

- arrays:

  layout of an array of scalars (`bbox`, `stac_extensions`, `roles`,
  `sdm:value_range`, a coordinate pair, ...) in pretty output:
  `"expanded"` (default) writes one element per line, `"inline"` writes
  the array on one line. Arrays of objects and of arrays are laid out
  the same either way, and the two layouts parse to the same document.

## Value

a JSON string

## Examples

``` r
doc <- list(type = "Feature", stac_extensions = sdm_extension(), bbox = c(-71, 40, -65, 45),
  assets = list(data = list(href = "https://example.org/surface.tif", roles = "data")))
sdm_to_json(doc)
#> [1] "{\n  \"type\": \"Feature\",\n  \"stac_extensions\": [\n    \"https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json\"\n  ],\n  \"bbox\": [\n    -71,\n    40,\n    -65,\n    45\n  ],\n  \"assets\": {\n    \"data\": {\n      \"href\": \"https://example.org/surface.tif\",\n      \"roles\": [\n        \"data\"\n      ]\n    }\n  }\n}"
cat(sdm_to_json(doc, arrays = "inline"))
#> {
#>   "type": "Feature",
#>   "stac_extensions": ["https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json"],
#>   "bbox": [-71, 40, -65, 45],
#>   "assets": {
#>     "data": {
#>       "href": "https://example.org/surface.tif",
#>       "roles": ["data"]
#>     }
#>   }
#> }
```
