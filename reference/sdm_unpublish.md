# Remove a published Item

`DELETE /collections/<user>/<collection>/items/<item>` of the hosted
API.

## Usage

``` r
sdm_unpublish(user, collection, item, token = NULL, api = NULL, tries = 3)
```

## Arguments

- user, collection, item:

  the account, Collection id and Item id. The server takes `user` and
  `collection` as lower-case slugs (letters, digits, `_ . -`, no `--`)
  and none of the three may be `v` and digits alone; other names are
  refused before anything is sent.

- token:

  bearer token; default the environment variable `STACSDM_TOKEN`. The
  token is never written to disk or printed.

- api:

  base URL of the API; default the environment variable `STACSDM_API`,
  then `https://publish.oceanmetrics.io/v1`

- tries:

  for `"hosted"`: how many times a request is sent while another publish
  or removal of the same account is in progress. The server takes one at
  a time for an account and answers the others HTTP 409
  `publish_in_progress`; the request is sent again after the wait the
  server names (`Retry-After`), or a growing one, and after `tries`
  attempts the call stops with an error of class
  `sdm_api_publish_in_progress`. Default 3.

## Value

the response body as a list, invisibly

## Examples

``` r
if (FALSE) { # \dontrun{
sdm_unpublish("example", "ranges", "example-gadus_morhua")
} # }
```
