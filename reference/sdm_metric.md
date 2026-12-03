# Metric Object

One named evaluation metric, for
[`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md)
and for the diagnostics bundle.

## Usage

``` r
sdm_metric(name, value, partition = NULL, threshold = NULL)
```

## Arguments

- name:

  metric name (open vocabulary, lower case recommended): `"auc"`,
  `"tss"`, `"boyce"`, `"kappa"`, `"sensitivity"`, `"specificity"`,
  `"rmse"`, `"deviance_explained"`

- value:

  its value

- partition:

  data the metric was computed on (open vocabulary): `"train"`,
  `"validation"`, `"test"`, `"cv"`

- threshold:

  threshold on the predicted value used for a threshold-dependent metric

## Value

a named list

## Examples

``` r
sdm_metric("tss", 0.61, partition = "cv", threshold = 0.35)
#> $name
#> [1] "tss"
#> 
#> $value
#> [1] 0.61
#> 
#> $partition
#> [1] "cv"
#> 
#> $threshold
#> [1] 0.35
#> 
```
