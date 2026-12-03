# The `sdm:` block from a Range Model Metadata Standards (RMMS) object

Maps a `rangeModelMetadata` list (Merow et al. 2019) to the fields of
the extension. The package `rangeModelMetadata` is not needed: any list
with the same nesting works. The full record still belongs in the
catalog as an asset with role `report` and
`sdm:report_standard: "rmms"`.

## Usage

``` r
sdm_from_rmm(
  rmm,
  source_authority = NULL,
  response_type = NULL,
  temporal_interval = "static",
  ...
)
```

## Arguments

- rmm:

  a `rangeModelMetadata` object, or a list of the same shape

- source_authority:

  originating authority; default the RMMS `authorship$names`

- response_type:

  default `"range"` when a threshold rule is recorded, else
  `"suitability"`

- temporal_interval:

  see
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)

- ...:

  further arguments of
  [`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md),
  which take precedence over the mapping

## Value

a named list of `sdm:` fields, as
[`sdm_props()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_props.md)
returns

## Details

Mapping: `data$occurrence$taxon` to `sdm:taxon` (or `sdm:taxa`),
`data$environment$variableNames` to `sdm:predictors`,
`data$environment$yearMin`/`yearMax` to `sdm:env_datetime`,
`model$algorithms` to `sdm:method`, algorithm settings, partition and
threshold rules to `sdm:method_detail`, `prediction$continuous$units` to
`sdm:value_unit`, and the numeric statistics of
`assessment$trainingDataStats`, `testingDataStats` and
`evaluationDataStats` to `sdm:evaluation` metrics with the partitions
`train`, `validation` and `test`.

`sdm:value_range` is the nominal domain of the value, and is set only
where the prediction block names it: `c(0, 1)` for a thresholded
prediction and for a scale that is bounded by definition
(`prediction$continuous$units`, or `prediction$notes`, naming `cloglog`,
`logistic` or a probability). `prediction$continuous$minVal` and
`maxVal` are not used: they are extrema that were observed (some tools
record there the values at the occurrence points only), not the domain;
the observed extrema of a raster go in `raster:bands` statistics, which
[`sdm_item_from_raster()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item_from_raster.md)
fills. Give `value_range` as an argument for another scale.

A `yearMin` or `yearMax` before 0001 or after 9999 (a paleo layer)
cannot be written as `sdm:env_datetime` and is refused; pass
`env_datetime = NULL` to leave the field unset.

## Examples

``` r
rmm <- list(
  authorship = list(names = "Example Marine Institute"),
  data = list(
    occurrence  = list(taxon = "Gadus morhua"),
    environment = list(variableNames = c("depth", "sst"), yearMin = 2000, yearMax = 2019)),
  model = list(algorithms = "maxnet", partition = list(partitionRule = "block")),
  prediction = list(continuous = list(units = "cloglog", minVal = 0, maxVal = 1)),
  assessment = list(trainingDataStats = list(AUC = 0.91), testingDataStats = list(AUC = 0.84)))
str(sdm_from_rmm(rmm))
#> List of 11
#>  $ sdm:response_type    : chr "suitability"
#>  $ sdm:value_unit       : chr "cloglog"
#>  $ sdm:value_range      : 'AsIs' num [1:2] 0 1
#>  $ sdm:method           : chr "maxent"
#>  $ sdm:method_detail    : chr "algorithm maxnet; partition block"
#>  $ sdm:source_authority : chr "Example Marine Institute"
#>  $ sdm:predictors       :List of 2
#>   ..$ : chr "depth"
#>   ..$ : chr "sst"
#>  $ sdm:temporal_interval: chr "static"
#>  $ sdm:taxon            :List of 1
#>   ..$ scientific_name: chr "Gadus morhua"
#>  $ sdm:evaluation       :List of 1
#>   ..$ metrics:List of 2
#>   .. ..$ :List of 3
#>   .. .. ..$ name     : chr "auc"
#>   .. .. ..$ value    : num 0.91
#>   .. .. ..$ partition: chr "train"
#>   .. ..$ :List of 3
#>   .. .. ..$ name     : chr "auc"
#>   .. .. ..$ value    : num 0.84
#>   .. .. ..$ partition: chr "validation"
#>  $ sdm:env_datetime     : 'AsIs' chr [1:2] "2000-01-01T00:00:00Z" "2019-12-31T23:59:59Z"
```
