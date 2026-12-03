# The plans of the hosted API

`GET /plans` of the hosted API: the plans and the room each gives. Needs
no token.

## Usage

``` r
sdm_plans(api = NULL)
```

## Arguments

- api:

  base URL of the API; default the environment variable `STACSDM_API`,
  then `https://publish.oceanmetrics.io/v1`

## Value

list with `billing`, `upgrade_url` and `plans`, a data frame with
`plan`, `quota_bytes` (`Inf` for an unlimited plan), `unlimited` and
`for_sale`

## Examples

``` r
if (FALSE) { # \dontrun{
sdm_plans()$plans
} # }
```
