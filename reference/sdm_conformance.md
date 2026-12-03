# Conformance fixtures bundled with the package

The fixtures of the specification repository with their expected
verdicts, as a data frame. Every implementation of the extension must
agree with the `valid` column.

## Usage

``` r
sdm_conformance()
```

## Value

data frame with the columns `path` (relative), `file` (absolute),
`schema`, `valid`, `rule`, `description`, `error_pointer` (`NA` for
valid fixtures) and `schema_valid`

## Examples

``` r
fx <- sdm_conformance()
table(fx$schema, fx$valid)
#>                    
#>                     FALSE TRUE
#>   diagnostics-1.1.0     6    2
#>   sdm-1.0.0             4    2
#>   sdm-1.1.0            57   15
```
