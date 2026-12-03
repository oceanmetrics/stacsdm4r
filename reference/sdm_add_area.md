# Add an area or an expert review to an Item

Appends to `sdm:areas` or `sdm:reviews` of an Item (in its `properties`)
or of a Collection (at its top level) that exists, for example one read
with
[`sdm_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read.md).
Nothing else of the document changes: not its `version`, its date-times
or its `stac_extensions`. An area or a review the document already
holds, the same in every field, is not added a second time.

## Usage

``` r
sdm_add_area(item, area)

sdm_add_review(item, review)
```

## Arguments

- item:

  Item (or Collection) as a list

- area:

  one
  [`sdm_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_area.md)
  object, or a list of them

- review:

  one
  [`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md)
  object, or a list of them

## Value

the document with the area or the review added

## Details

Both fields came with version 1.1.0 of the extension: a document that
names the 1.0.0 identifier is refused, with the identifier to replace it
by.

A review is of one version of a surface. `sdm_add_review()` does not
guess which: give `version` to
[`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md).

## Examples

``` r
item <- sdm_read(sdm_example("item-nc-seasonal.json"))
item <- sdm_add_area(item, sdm_area("mask", scheme = "eez",
  gazetteer = "https://example.org/places", ids = "eez:8456"))
item <- sdm_add_review(item, sdm_review(
  sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097"),
  date = "2026-11-20", rating = 4, comment = "Core range is right."))
str(item$properties[c("sdm:areas", "sdm:reviews")])
#> List of 2
#>  $ sdm:areas  :List of 1
#>   ..$ :List of 4
#>   .. ..$ roles    :List of 1
#>   .. .. ..$ : chr "mask"
#>   .. ..$ scheme   : chr "eez"
#>   .. ..$ gazetteer: chr "https://example.org/places"
#>   .. ..$ ids      :List of 1
#>   .. .. ..$ : chr "eez:8456"
#>  $ sdm:reviews:List of 1
#>   ..$ :List of 4
#>   .. ..$ reviewer:List of 2
#>   .. .. ..$ name: chr "Josiah Carberry"
#>   .. .. ..$ id  : chr "https://orcid.org/0000-0002-1825-0097"
#>   .. ..$ date    : chr "2026-11-20"
#>   .. ..$ rating  : int 4
#>   .. ..$ comment : chr "Core range is right."
sdm_validate(item)$ok
#> [1] TRUE
```
