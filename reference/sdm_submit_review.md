# Submit a published Item for review

`POST /review/<user>/<collection>/<item>` of the hosted API.

## Usage

``` r
sdm_submit_review(
  user,
  collection,
  item,
  note = NULL,
  token = NULL,
  api = NULL
)
```

## Arguments

- user, collection, item:

  the account, Collection id and Item id. The server takes `user` and
  `collection` as lower-case slugs (letters, digits, `_ . -`, no `--`)
  and none of the three may be `v` and digits alone; other names are
  refused before anything is sent.

- note:

  optional note to the reviewer

- token:

  bearer token; default the environment variable `STACSDM_TOKEN`. The
  token is never written to disk or printed.

- api:

  base URL of the API; default the environment variable `STACSDM_API`,
  then `https://publish.oceanmetrics.io/v1`

## Value

the response body as a list, invisibly

## Examples

``` r
if (FALSE) { # \dontrun{
sdm_submit_review("example", "ranges", "example-gadus_morhua", note = "First version.")
} # }
```
