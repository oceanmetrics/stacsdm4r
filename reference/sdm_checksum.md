# Checksum of a file as the STAC file extension expects it

A multihash: the SHA-256 digest in hex, prefixed by `1220` (the code of
the function and the length of the digest).

## Usage

``` r
sdm_checksum(path)
```

## Arguments

- path:

  path to a file

## Value

a string of 68 hex characters

## Examples

``` r
f <- tempfile()
writeLines("abc", f)
sdm_checksum(f)
#> [1] "1220edeaaff3f1774ad2888673770c6d64097e391bc362d7d6fb34982ddf0efd18cb"
```
