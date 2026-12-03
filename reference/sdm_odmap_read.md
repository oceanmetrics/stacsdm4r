# Read an ODMAP protocol

Reads the CSV that the ODMAP application exports (columns `section`,
`subsection`, `element`, `Value`) and matches each row to an element of
the crosswalk.

## Usage

``` r
sdm_odmap_read(csv)
```

## Arguments

- csv:

  path of the CSV file

## Value

data frame with `section`, `subsection`, `element`, `element_id` (`NA`
for a row the crosswalk does not know) and `value` (`NA` when empty)

## Examples

``` r
f <- tempfile(fileext = ".csv")
write.csv(data.frame(
  section = "Overview", subsection = "Authorship", element = "Study title",
  Value = "An example"), f, row.names = FALSE)
sdm_odmap_read(f)
#>    section subsection     element     element_id      value
#> 1 Overview Authorship Study title o_authorship_1 An example
```
