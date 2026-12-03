# Ask the community harvester to read a node now

`POST /harvest/<node>` of the hosted API. The harvester polls every
registered node on its own schedule; this asks for a read right after a
publication.

## Usage

``` r
sdm_ping_harvester(node, token = NULL, api = NULL)
```

## Arguments

- node:

  id of the node in the registry

- token:

  bearer token; default the environment variable `STACSDM_TOKEN`. The
  token is never written to disk or printed.

- api:

  base URL of the API; default the environment variable `STACSDM_API`,
  then `https://publish.oceanmetrics.io/v1`

## Value

`TRUE` invisibly when the request was accepted

## Examples

``` r
if (FALSE) { # \dontrun{
sdm_ping_harvester("example-node")
} # }
```
