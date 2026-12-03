# Build the `sdm:` block of an Item or a Collection

Assembles the fields of the SDM extension from plain arguments and
checks them against the bundled JSON Schema, so that a wrong value fails
here and not at publication.

## Usage

``` r
sdm_props(
  response_type,
  method,
  source_authority,
  temporal_interval = "static",
  value_unit = NULL,
  value_range = NULL,
  method_detail = NULL,
  derived_from = NULL,
  predictors = NULL,
  env_datetime = NULL,
  climatological = NULL,
  month = NULL,
  season = NULL,
  taxon = NULL,
  taxa = NULL,
  aggregation = NULL,
  evaluation = NULL,
  sql_template = NULL,
  areas = NULL,
  reviews = NULL,
  ...,
  version = "1.1.0",
  check = TRUE
)
```

## Arguments

- response_type:

  what the per-cell value represents; see `sdm_vocab("response_type")`

- method:

  modeling approach (open vocabulary), e.g. `"gam"`, `"maxent"`,
  `"env_envelope"`, `"expert_range_polygon"`, `"density_surface_model"`,
  `"derived_merge"`

- source_authority:

  originating authority or provider (open vocabulary)

- temporal_interval:

  length of the period one surface represents; see
  `sdm_vocab("temporal_interval")`

- value_unit:

  unit of the value, e.g. `"unitless"`, `"percent"`, `"animals_km2"`,
  `"species"`

- value_range:

  nominal `c(min, max)` domain of the value

- method_detail:

  free text on algorithm settings or the merge rule

- derived_from:

  identifiers of the contributing datasets of a derived product

- predictors:

  character vector of predictor names, or a list of
  [`sdm_predictor()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_predictor.md)
  objects (and names)

- env_datetime:

  `c(start, end)` vintage of the environmental layers: RFC 3339 strings,
  `Date`s, `POSIXct`s or years (0001 to 9999); `NA` for an open end. A
  year outside of that range (a paleo period such as `-21000`) is
  refused with an error of class `sdm_no_representation`: the
  specification has no representation for it. The field is returned as a
  character vector of length two (`NA` for an open end) wrapped in
  [`I()`](https://rdrr.io/r/base/AsIs.html), which both
  [`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md)
  and
  [`jsonlite::toJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)
  write as a JSON array (`NA` as `null`).

- climatological:

  `TRUE` when the interval is a representative recurring period

- month:

  month `1`-`12` of the interval

- season:

  one of `sdm_vocab("season")`

- taxon:

  the predicted taxon: a scientific name or a
  [`sdm_taxon()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_taxon.md)
  object

- taxa:

  the taxa behind a multi-taxon surface: a character vector of
  scientific names or a list of
  [`sdm_taxon()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_taxon.md)
  objects; not together with `taxon`

- aggregation:

  a
  [`sdm_aggregation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_aggregation.md)
  object

- evaluation:

  a
  [`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md)
  object

- sql_template:

  parameterized query that retrieves the surface from a backing store

- areas:

  the areas that limited the model (`sdm:areas`): one
  [`sdm_area()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_area.md)
  object or a list of them. Since 1.1.0.

- reviews:

  expert reviews of the surface (`sdm:reviews`): one
  [`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md)
  object or a list of them. Since 1.1.0.

- ...:

  further fields: a name without a namespace gets the `sdm:` prefix and
  is checked (the `sdm:` namespace is closed); a namespaced name such as
  `"myapp:review_status"` passes through

- version:

  version of the extension to check against: `"1.1.0"` (default) or
  `"1.0.0"`. Pass the same one as `sdm_version` to
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)
  and
  [`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md).

- check:

  whether to check the block against the JSON Schema of `version`
  (default `TRUE`). With `FALSE` the block is returned as built, for a
  caller that validates the whole document later with
  [`sdm_validate()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_validate.md);
  an `env_datetime` that cannot be written and a reviewer with a contact
  detail are refused either way.

## Value

a named list of `sdm:` fields, ready for
[`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)
or
[`sdm_collection()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_collection.md)

## Examples

``` r
sdm_props("probability", "gam", "Example Marine Institute", "annual",
  value_range  = c(0, 1),
  taxon        = sdm_taxon("Gadus morhua", "Atlantic cod", authorities = c(worms = 126436)),
  predictors   = list(sdm_predictor("depth", unit = "m", temporal = "static"), "salinity"),
  env_datetime = c(2019, 2019),
  evaluation   = sdm_evaluation(sdm_metric("auc", 0.88, "cv")),
  areas        = sdm_area("mask", scheme = "fao_areas",
    gazetteer = "https://example.org/places", ids = c("fao:21", "fao:27")),
  reviews      = sdm_review(
    sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097"),
    date = "2026-11-20", rating = 4))
#> $`sdm:response_type`
#> [1] "probability"
#> 
#> $`sdm:value_range`
#> [1] 0 1
#> 
#> $`sdm:method`
#> [1] "gam"
#> 
#> $`sdm:source_authority`
#> [1] "Example Marine Institute"
#> 
#> $`sdm:predictors`
#> $`sdm:predictors`[[1]]
#> $`sdm:predictors`[[1]]$name
#> [1] "depth"
#> 
#> $`sdm:predictors`[[1]]$unit
#> [1] "m"
#> 
#> $`sdm:predictors`[[1]]$temporal
#> [1] "static"
#> 
#> 
#> $`sdm:predictors`[[2]]
#> [1] "salinity"
#> 
#> 
#> $`sdm:temporal_interval`
#> [1] "annual"
#> 
#> $`sdm:taxon`
#> $`sdm:taxon`$scientific_name
#> [1] "Gadus morhua"
#> 
#> $`sdm:taxon`$common_name
#> [1] "Atlantic cod"
#> 
#> $`sdm:taxon`$authorities
#> $`sdm:taxon`$authorities$worms
#> [1] 126436
#> 
#> 
#> 
#> $`sdm:evaluation`
#> $`sdm:evaluation`$metrics
#> $`sdm:evaluation`$metrics[[1]]
#> $`sdm:evaluation`$metrics[[1]]$name
#> [1] "auc"
#> 
#> $`sdm:evaluation`$metrics[[1]]$value
#> [1] 0.88
#> 
#> $`sdm:evaluation`$metrics[[1]]$partition
#> [1] "cv"
#> 
#> 
#> 
#> 
#> $`sdm:areas`
#> $`sdm:areas`[[1]]
#> $`sdm:areas`[[1]]$roles
#> $`sdm:areas`[[1]]$roles[[1]]
#> [1] "mask"
#> 
#> 
#> $`sdm:areas`[[1]]$scheme
#> [1] "fao_areas"
#> 
#> $`sdm:areas`[[1]]$gazetteer
#> [1] "https://example.org/places"
#> 
#> $`sdm:areas`[[1]]$ids
#> $`sdm:areas`[[1]]$ids[[1]]
#> [1] "fao:21"
#> 
#> $`sdm:areas`[[1]]$ids[[2]]
#> [1] "fao:27"
#> 
#> 
#> 
#> 
#> $`sdm:reviews`
#> $`sdm:reviews`[[1]]
#> $`sdm:reviews`[[1]]$reviewer
#> $`sdm:reviews`[[1]]$reviewer$name
#> [1] "Josiah Carberry"
#> 
#> $`sdm:reviews`[[1]]$reviewer$id
#> [1] "https://orcid.org/0000-0002-1825-0097"
#> 
#> 
#> $`sdm:reviews`[[1]]$date
#> [1] "2026-11-20"
#> 
#> $`sdm:reviews`[[1]]$rating
#> [1] 4
#> 
#> 
#> 
#> $`sdm:env_datetime`
#> [1] "2019-01-01T00:00:00Z" "2019-12-31T23:59:59Z"
#> 
```
