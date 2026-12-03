# The account behind a publish token

`GET /me` of the hosted Ocean Metrics publish API.

## Usage

``` r
sdm_me(token = NULL, api = NULL)
```

## Arguments

- token:

  bearer token; default the environment variable `STACSDM_TOKEN`. The
  token is never written to disk or printed.

- api:

  base URL of the API; default the environment variable `STACSDM_API`,
  then `https://publish.oceanmetrics.io/v1`

## Value

list with `user`, `name`, `tier`, `quota_bytes`, `used_bytes` (the
stored Items and their files, Item documents included), `items`,
`max_item_bytes` (the most one Item may hold, document and files
together), `unlimited` (when `TRUE` the account has no quota and
`quota_bytes` is only a very large number), and any further fields the
server adds

## Examples

``` r
if (FALSE) { # \dontrun{
me <- sdm_me()
me$quota_bytes - me$used_bytes
} # }
```
