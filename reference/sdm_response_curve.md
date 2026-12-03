# One response curve of a diagnostics bundle

One response curve of a diagnostics bundle

## Usage

``` r
sdm_response_curve(
  predictor,
  x,
  y,
  type = NULL,
  unit = NULL,
  lower = NULL,
  upper = NULL,
  density = NULL
)
```

## Arguments

- predictor:

  name of the predictor, as in `sdm:predictors`

- x:

  predictor values: numbers, or category labels for a categorical
  predictor

- y:

  response at each `x`

- type:

  one of `"marginal"` (other predictors held at a reference value),
  `"partial"` (partial dependence), `"ale"` (accumulated local effects),
  `"smooth"` (a fitted additive term)

- unit:

  unit of `x`

- lower, upper:

  bounds of an interval around `y`

- density:

  share of the training records at each `x`, for a rug

## Value

a named list

## Examples

``` r
sdm_response_curve("depth", x = c(0, 100, 200), y = c(0.1, 0.6, 0.3), type = "marginal", unit = "m")
#> $predictor
#> [1] "depth"
#> 
#> $unit
#> [1] "m"
#> 
#> $type
#> [1] "marginal"
#> 
#> $x
#> [1]   0 100 200
#> 
#> $y
#> [1] 0.1 0.6 0.3
#> 
```
