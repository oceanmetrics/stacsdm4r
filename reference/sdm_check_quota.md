# Check an upload against the quota

The check
[`sdm_publish()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_publish.md)
makes before it uploads anything to the hosted API, so that an upload
that cannot fit is refused at once and with a clear message.

## Usage

``` r
sdm_check_quota(
  bytes,
  used = 0,
  quota = FREE_QUOTA_BYTES,
  max_item = NULL,
  largest_item = bytes
)
```

## Arguments

- bytes:

  size of the upload in bytes: for each Item its document and the files
  it brings (the server counts both; an asset that stays at its own
  `https://` address counts nothing)

- used:

  bytes already stored for the account (`used_bytes` of
  [`sdm_me()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_me.md))

- quota:

  quota of the account in bytes (`quota_bytes` of
  [`sdm_me()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_me.md));
  the free tier has 10 MiB. `Inf` for an account without a quota
  (`unlimited` of
  [`sdm_me()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_me.md)).

- max_item:

  largest single Item the server accepts (`max_item_bytes`), with
  `largest_item` the largest one about to be sent

- largest_item:

  see `max_item`

## Value

list with `ok`, `bytes`, `used`, `quota`, `remaining` (after the upload)
and `message`

## Examples

``` r
sdm_check_quota(4 * 1024^2, used = 3 * 1024^2)$message
#> [1] "Upload of 4 MiB fits the quota (3 MiB used of 10 MiB; 3 MiB left after)."
sdm_check_quota(8 * 1024^2, used = 3 * 1024^2)$ok
#> [1] FALSE
```
