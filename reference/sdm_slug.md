# Make a URL and file-system safe identifier

Lowercases, replaces anything that is not a letter, digit, dot or dash
with an underscore and collapses repeats, so the same input always
yields the same slug. The slug starts and ends with a letter or digit
and holds no `--` and no `..`, which is what the hosted publish API
takes as the name of a Collection or an Item.

## Usage

``` r
sdm_slug(x = character())
```

## Arguments

- x:

  character vector

## Value

character vector of the same length

## Examples

``` r
sdm_slug("Gadus morhua")
#> [1] "gadus_morhua"
```
