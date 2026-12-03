# Check how complete an ODMAP protocol is

Reports, element by element, whether the protocol answers it. The result
is advice: nothing here makes a document invalid.

## Usage

``` r
sdm_odmap_check(odmap, objective = NULL)
```

## Arguments

- odmap:

  protocol from
  [`sdm_odmap_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_odmap_read.md),
  or the path of the CSV

- objective:

  `"inference"`, `"prediction"` or `"projection"` (or the names the
  ODMAP application uses); default the value of the protocol's "Model
  objective" element

## Value

data frame of class `sdm_odmap_check`, one row per element of the
crosswalk, with `element_id`, `section`, `subsection`, `element`,
`optional`, `status` (`filled`, `missing`, `optional` for an empty
optional element, `not_applicable`) and `sdm`, `stac` (where the same
answer belongs in a STAC document). The attribute `objective` holds the
objective used.

## Details

Which elements apply depends on the objective of the model. The ODMAP
application leaves the elements that do not apply to the chosen
objective out of its export, so an element that is absent from a
protocol with a known objective counts as not applicable; for the
objective `"inference"` the whole Prediction section does not apply. The
crosswalk does not carry ODMAP's per-objective flags, so a protocol
written by hand for another objective is checked against every element
it lists.

## Examples

``` r
f <- tempfile(fileext = ".csv")
write.csv(data.frame(
  section = "Overview", subsection = c("Authorship", "Model objective"),
  element = c("Study title", "Model objective"),
  Value = c("An example", "Prediction and mapping")), f, row.names = FALSE)
chk <- sdm_odmap_check(f)
table(chk$status)
#> 
#>         filled not_applicable 
#>              2             82 
```
