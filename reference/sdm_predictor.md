# Predictor Object

One environmental predictor of the model and where its surface can be
read.

## Usage

``` r
sdm_predictor(
  name,
  title = NULL,
  description = NULL,
  unit = NULL,
  temporal = NULL,
  depth = NULL,
  importance = NULL,
  importance_metric = NULL,
  asset = NULL,
  href = NULL,
  variable = NULL
)
```

## Arguments

- name:

  short name, unique within `sdm:predictors`

- title:

  human-readable name

- description:

  free-text detail, such as source and processing

- unit:

  unit of the predictor values

- temporal:

  how the predictor relates to time; see
  `sdm_vocab("predictor_temporal")`

- depth:

  depth in metres below the surface, or a named level such as
  `"surface"`, `"bottom"`

- importance:

  overall importance in the model: a number, or
  `list(value =, metric =)`

- importance_metric:

  what `importance` measures (open vocabulary), e.g. `"permutation"`,
  `"contribution"`, `"deviance_explained"`, `"gain"`, `"shap"`

- asset:

  key of an asset in the same Item or Collection that holds the
  predictor surface

- href:

  link to an external STAC Item or Collection, or a file, that holds the
  surface

- variable:

  variable name when the source is a data cube

## Value

a named list

## Examples

``` r
sdm_predictor("bottom_temperature", unit = "degC", temporal = "dynamic", depth = "bottom",
  importance = 0.37, importance_metric = "permutation")
#> $name
#> [1] "bottom_temperature"
#> 
#> $unit
#> [1] "degC"
#> 
#> $temporal
#> [1] "dynamic"
#> 
#> $depth
#> [1] "bottom"
#> 
#> $importance
#> $importance$value
#> [1] 0.37
#> 
#> $importance$metric
#> [1] "permutation"
#> 
#> 
```
