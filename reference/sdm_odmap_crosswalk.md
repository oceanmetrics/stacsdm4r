# The ODMAP crosswalk of the specification

How each of the 84 elements of the ODMAP protocol (Zurell et al. 2020)
maps to `sdm:` fields, to STAC core and other extensions, and to RMMS.
It is the file `docs/odmap-crosswalk.csv` of the specification
repository, bundled with the package.

## Usage

``` r
sdm_odmap_crosswalk()
```

## Value

data frame with `section`, `subsection`, `element`, `element_id`,
`optional` (logical), `match` (`direct`, `partial` or `none`), `sdm`,
`stac`, `rmms`, `note`

## Examples

``` r
cw <- sdm_odmap_crosswalk()
table(cw$section, cw$match)
#>             
#>              direct none partial
#>   Assessment      5    0       0
#>   Data            8    9      16
#>   Model           1    5       8
#>   Overview       13    5       7
#>   Prediction      1    1       5
```
