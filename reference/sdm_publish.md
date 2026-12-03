# Publish a static catalog

One function for three kinds of target:

## Usage

``` r
sdm_publish(
  dir,
  target = "hosted",
  base_url = NULL,
  collection = NULL,
  token = NULL,
  api = NULL,
  review = FALSE,
  note = NULL,
  harvest = NULL,
  validate = TRUE,
  dry_run = FALSE,
  tries = 3
)
```

## Arguments

- dir:

  folder holding the static catalog, as
  [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)
  writes it

- target:

  `"hosted"`, the address of a STAC API, a folder, or an `s3://` address

- base_url:

  address the files are (or will be) served from

- collection:

  ids of the Collections to publish; default all

- token:

  bearer token. For `"hosted"` the default is the environment variable
  `STACSDM_TOKEN`; for a STAC API a token is only sent when given here.
  Never printed.

- api:

  base URL of the hosted API; see
  [`sdm_me()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_me.md)

- review:

  for `"hosted"`: also submit every Item for review
  ([`sdm_submit_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_submit_review.md));
  `note` goes with it

- note:

  see `review`

- harvest:

  for `"hosted"`: id of a registered node to ping afterwards
  ([`sdm_ping_harvester()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_ping_harvester.md))

- validate:

  whether to validate the catalog first

- dry_run:

  do everything except writing to the target: returns what would be
  sent. For `"hosted"` the sizes are then the client's estimate: each
  Item document and its files (a shared file once). The server stores a
  little more than is sent, because it adds the address, size and
  checksum of every stored file and the links of the Item, so the quota
  check before an upload adds 2 KiB an Item to the estimate. The
  server's figures are authoritative: after a publish, `items$bytes` and
  `quota` (`bytes`, `used`, `quota`) are those of its answers, and
  `quota$estimate` is `FALSE`.

- tries:

  for `"hosted"`: how many times a request is sent while another publish
  or removal of the same account is in progress. The server takes one at
  a time for an account and answers the others HTTP 409
  `publish_in_progress`; the request is sent again after the wait the
  server names (`Retry-After`), or a growing one, and after `tries`
  attempts the call stops with an error of class
  `sdm_api_publish_in_progress`. Default 3.

## Value

list of class `sdm_published` with `target`, `kind` (`"static"`, `"api"`
or `"hosted"`), `items` (data frame with `collection`, `id`, `bytes`,
`href`; for `"hosted"` `bytes` is the size the server stored, as its
answer gives it, and in a dry run the client's estimate), and for
`"hosted"` the `user`, the `responses` of the server (a list named by
Item id), with `review = TRUE` the answers to the review submissions in
`review` (named the same way), and the `quota` check. When the quota
check fails nothing is sent and the error, of class
`sdm_quota_exceeded`, carries the check in `quota` and, when the server
names one, the address for more room in `upgrade_url`.

## Details

- **a folder** (`target` is a path, or an `s3://` address): the catalog
  is copied there as static files. With `base_url` (the address the
  folder is served from) every document gets an absolute `self` link and
  its asset hrefs are made absolute, so a harvested copy still finds the
  files; the item index is rewritten to match. An `s3://` target is
  staged in a temporary folder and synchronised with the `aws` program.

- **a STAC API** (`target` is its `https://` address): Collections and
  Items are created or updated through the transaction extension. An API
  stores metadata, not files: publish the files to a folder first and
  give its address as `base_url`.

- **the hosted Ocean Metrics publish API** (`target = "hosted"`): each
  Item is sent in one request with the descriptive fields of its
  Collection and its asset files. Before anything is uploaded the names,
  the kinds of file and the quota of the account are checked: the server
  stores COG/TIFF, Parquet, PMTiles, PNG, SVG, PDF, JSON and CSV (not
  `.rds` or other files), counts the Item document and its files against
  the quota, and takes Collection ids that are lower-case slugs. An
  asset with an `https://` href stays where it is: it is not uploaded
  and costs no quota.

Whatever the target, the catalog is validated first and nothing is sent
when it has errors.

## Examples

``` r
item <- sdm_item("example-gadus_morhua",
  sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
  list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
  bbox = c(-71, 40, -65, 45), datetime = "2019-01-01")
src <- file.path(tempdir(), "catalog-src")
sdm_write_catalog(src, sdm_collection("example", "Example surfaces", list(item)), list(item),
  index = FALSE)
out <- sdm_publish(src, file.path(tempdir(), "catalog-www"), base_url = "https://example.org/stac")
out$items
#>   collection                   id bytes
#> 1    example example-gadus_morhua     0
#>                                                               href
#> 1 https://example.org/stac/example/items/example-gadus_morhua.json
```
