# Replace the publish token

`POST /token/rotate` of the hosted API: the server issues a new token
**once** and the old one stops working. The new token is returned
invisibly and is not printed; keep it at once (for example in
`.Renviron` or a keyring), because it cannot be read again.

## Usage

``` r
sdm_token_rotate(token = NULL, api = NULL, set_env = TRUE)
```

## Arguments

- token:

  bearer token; default the environment variable `STACSDM_TOKEN`. The
  token is never written to disk or printed.

- api:

  base URL of the API; default the environment variable `STACSDM_API`,
  then `https://publish.oceanmetrics.io/v1`

- set_env:

  whether to put the new token in the environment variable
  `STACSDM_TOKEN` of this session (in memory only), so the session keeps
  working

## Value

the new token, invisibly

## Examples

``` r
if (FALSE) { # \dontrun{
new_token <- sdm_token_rotate()
} # }
```
