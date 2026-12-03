# Diagnostics bundle from a fitted model

An S3 generic that pulls response curves, variable importance and
evaluation out of a model object and returns a diagnostics bundle (see
[`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md)).
Methods:

## Usage

``` r
sdm_diagnostics_from(x, path = NULL, ...)

# Default S3 method
sdm_diagnostics_from(x, path = NULL, ...)

# S3 method for class 'list'
sdm_diagnostics_from(x, path = NULL, ...)

# S3 method for class 'maxnet'
sdm_diagnostics_from(
  x,
  path = NULL,
  data = NULL,
  p = NULL,
  type = "cloglog",
  n_points = 50,
  n_permutations = 5,
  ...
)

# S3 method for class 'MaxEnt'
sdm_diagnostics_from(
  x,
  path = NULL,
  type = c("cloglog", "logistic", "raw"),
  n_points = 50,
  ...
)

# S3 method for class 'MaxEnt_model'
sdm_diagnostics_from(
  x,
  path = NULL,
  type = c("cloglog", "logistic", "raw"),
  n_points = 50,
  ...
)

# S3 method for class 'ENMevaluation'
sdm_diagnostics_from(x, path = NULL, model = NULL, n_points = 50, ...)

# S3 method for class 'gam'
sdm_diagnostics_from(x, path = NULL, n_points = 50, n_permutations = 5, ...)
```

## Arguments

- x:

  a fitted model object

- path:

  JSON file to write; `NULL` (default) only builds and validates

- ...:

  arguments of the methods, and of
  [`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md)
  (`title`, `description`)

- data:

  for `maxnet`: data frame of the predictors at the presence and
  background points

- p:

  for `maxnet`: the 0/1 vector that goes with `data` (1 presence, 0
  background)

- type:

  scale of the response. For `maxnet` one of `"cloglog"`, `"logistic"`,
  `"exponential"`, `"link"`; for a `maxent.jar` model one of
  `"cloglog"`, `"logistic"`, `"raw"`

- n_points:

  number of points of a response curve

- n_permutations:

  repeats of the permutation importance

- model:

  for `ENMevaluation`: which model, as a value of `tune.args` (or,
  without that column, a name of the model list) or a row number of the
  results table; default the one with the lowest AICc, else the first

## Value

a bundle of class `sdm_diagnostics`

## Details

- `maxnet`: marginal response curves (each predictor over its training
  range, the others at their sample means). With `data` and `p`, also
  permutation importance and the training ROC curve and AUC.

- `MaxEnt` (package dismo) and `MaxEnt_model` (package predicts), the
  models `maxent.jar` fits: marginal response curves, computed in R from
  the features and coefficients the model object holds (its `lambdas`),
  so that neither Java nor the modelling package is needed; the variable
  importance and the AUC that `maxent.jar` reported.

- `ENMevaluation` (package ENMeval): the metrics of the chosen model
  from the results table (training AUC, validation AUC, the continuous
  Boyce index), the variable importance ENMeval recorded, and for a
  `maxnet` or a `maxent.jar` model its response curves. An evaluation
  whose results have no `tune.args` (an algorithm without tuning, such
  as BIOCLIM) names its models by the names of the model list, else by
  row number.

- `gam` (package mgcv): each one-dimensional smooth as a curve of type
  `smooth` with an interval of two standard errors, deviance explained,
  and for a binomial model the training ROC curve, AUC and permutation
  importance.

- `list`: a plain list with any of `response_curves`,
  `variable_importance`, `evaluation`, in the forms
  [`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md)
  takes.

Metrics and curves from the data a model was fitted to are labelled with
the partition `train`; the extension recommends adding one from held-out
data.

## Examples

``` r
sdm_diagnostics_from(list(variable_importance = c(depth = 0.6, sst = 0.4)))
#> <sdm_diagnostics> bundle
#> • response curves: none
#> • variable importance: 2 predictors
#> • evaluation: none
```
