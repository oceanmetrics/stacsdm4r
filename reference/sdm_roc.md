# Receiver operating characteristic curve from predictions

Receiver operating characteristic curve from predictions

## Usage

``` r
sdm_roc(observed, predicted, partition = NULL, max_points = 101)
```

## Arguments

- observed:

  0/1 (or logical) observations: presence and absence, or presence and
  background

- predicted:

  predicted values, higher for presence

- partition:

  data the curve was computed on: `"train"`, `"validation"`, `"test"`,
  `"cv"`

- max_points:

  the curve is thinned to at most this many points, so the bundle stays
  small

## Value

list with `fpr`, `tpr`, `thresholds` (arrays of equal length), `auc` and
`partition`, as the diagnostics bundle expects

## Examples

``` r
roc <- sdm_roc(c(1, 1, 0, 1, 0, 0), c(0.9, 0.8, 0.7, 0.6, 0.3, 0.1), partition = "test")
roc$auc
#> [1] 0.8888889
```
