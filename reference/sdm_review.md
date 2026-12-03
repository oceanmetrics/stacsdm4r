# Review Object

One expert review of a surface, for `sdm:reviews`: a judgement by
someone who knows the taxon or the region on whether the map is
believable, next to the statistics of
[`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md).
A review with neither `rating` nor `comment` only states that the
surface was looked at.

## Usage

``` r
sdm_review(
  reviewer,
  date = Sys.Date(),
  rating = NULL,
  comment = NULL,
  version = NULL
)
```

## Arguments

- reviewer:

  who reviewed: a
  [`sdm_reviewer()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_reviewer.md)
  object, or one string, taken as the `id` when it is an `http(s)` URL
  and as the `name` otherwise. No contact details: see
  [`sdm_reviewer()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_reviewer.md).

- date:

  day of the review: a `Date`, a `POSIXct` (its day in its own time
  zone) or text that starts with `YYYY-MM-DD`; default today. It is
  written as `YYYY-MM-DD`.

- rating:

  stars, a whole number from `1` (the surface does not match what the
  reviewer knows of the distribution) to `5` (it matches it)

- comment:

  what the reviewer found: where the surface is right, where it is wrong

- version:

  the `version` of the Item that was reviewed (version extension)

## Value

a named list

## Details

A review does not carry over to a new run of the model: give `version`,
the `version` of the Item that was reviewed.

## See also

[`sdm_add_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_add_area.md)
to add one to an Item that exists

## Examples

``` r
sdm_review(
  sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097"),
  date = "2026-11-20", rating = 4, version = "7",
  comment = "Core range is right. Suitability at the southern edge is not supported by records.")
#> $reviewer
#> $reviewer$name
#> [1] "Josiah Carberry"
#> 
#> $reviewer$id
#> [1] "https://orcid.org/0000-0002-1825-0097"
#> 
#> 
#> $date
#> [1] "2026-11-20"
#> 
#> $rating
#> [1] 4
#> 
#> $comment
#> [1] "Core range is right. Suitability at the southern edge is not supported by records."
#> 
#> $version
#> [1] "7"
#> 
```
