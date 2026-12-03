# Evaluation Object

A summary of model evaluation for catalog search and a headline in a
viewer. Curves do not go here: put them in a diagnostics bundle with
[`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md).

## Usage

``` r
sdm_evaluation(..., metrics = NULL, notes = NULL)
```

## Arguments

- ...:

  [`sdm_metric()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_metric.md)
  objects

- metrics:

  the metrics another way: a list of
  [`sdm_metric()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_metric.md)
  objects, or a data frame with the columns `name`, `value` and
  optionally `partition`, `threshold`

- notes:

  free text on the evaluation and its known limits. A dated judgement of
  an expert, with a rating, goes in `sdm:reviews`: see
  [`sdm_review()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_review.md).

## Value

a named list

## Examples

``` r
sdm_evaluation(
  sdm_metric("auc", 0.93, "train"),
  sdm_metric("auc", 0.88, "cv"),
  notes = "Cross-validation folds are 50 km spatial blocks.")
#> $metrics
#> $metrics[[1]]
#> $metrics[[1]]$name
#> [1] "auc"
#> 
#> $metrics[[1]]$value
#> [1] 0.93
#> 
#> $metrics[[1]]$partition
#> [1] "train"
#> 
#> 
#> $metrics[[2]]
#> $metrics[[2]]$name
#> [1] "auc"
#> 
#> $metrics[[2]]$value
#> [1] 0.88
#> 
#> $metrics[[2]]$partition
#> [1] "cv"
#> 
#> 
#> 
#> $notes
#> [1] "Cross-validation folds are 50 km spatial blocks."
#> 
```
