# Build, validate and write a diagnostics bundle

A diagnostics bundle is one JSON file with the numbers behind the
diagnostic figures of a model, so a viewer can draw them in its own
style: response curves, variable importance and evaluation curves. The
bundle is validated against the bundled schema and the reader checks
(the arrays of one curve have equal length) before it is written.

## Usage

``` r
sdm_diagnostics(
  response_curves = NULL,
  variable_importance = NULL,
  evaluation = NULL,
  path = NULL,
  title = NULL,
  description = NULL,
  ...
)
```

## Arguments

- response_curves:

  a list of
  [`sdm_response_curve()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_response_curve.md)
  objects, a named list of data frames (one per predictor, with `x`, `y`
  and optionally `lower`, `upper`, `density`, `type`, `unit`), or one
  data frame with a `predictor` column

- variable_importance:

  a named numeric vector, a data frame with `predictor`, `value` and
  optionally `sd`, `metric`, or a list of such objects

- evaluation:

  list with any of `metrics` (as in
  [`sdm_evaluation()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_evaluation.md)),
  `roc` (from
  [`sdm_roc()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_roc.md)),
  `precision_recall`, `calibration`

- path:

  JSON file to write; `NULL` (default) only builds and validates

- title, description:

  human-readable text

- ...:

  further top-level keys: a producer can add diagnostics of its own

## Value

the bundle as a nested list of class `sdm_diagnostics`; when written,
its path is in the attribute `path`

## Examples

``` r
bundle <- sdm_diagnostics(
  response_curves     = list(sdm_response_curve("depth", c(0, 100, 200), c(0.1, 0.6, 0.3))),
  variable_importance = c(depth = 0.41, salinity = 0.22),
  evaluation          = list(metrics = list(sdm_metric("auc", 0.88, "cv"))))
names(bundle)
#> [1] "$schema"             "response_curves"     "variable_importance"
#> [4] "evaluation"         
```
