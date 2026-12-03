# Attach a diagnostic to an Item

Adds an asset with the role `diagnostic` and the field `sdm:diagnostic`:
a figure, or a diagnostics bundle (`kind = "bundle"`), which is
validated before it is attached.

## Usage

``` r
sdm_add_diagnostic(
  item,
  path,
  kind = "bundle",
  predictor = NULL,
  key = NULL,
  href = NULL,
  title = NULL
)
```

## Arguments

- item:

  Item from
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)

- path:

  the file: a local path (copied next to the Item by
  [`sdm_write_catalog()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_write_catalog.md)),
  or a bundle returned by
  [`sdm_diagnostics()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_diagnostics.md)
  that was written to a file

- kind:

  what the asset shows (open vocabulary): `"bundle"`,
  `"response_curve"`, `"variable_importance"`, `"roc"`,
  `"precision_recall"`, `"calibration"`, `"residuals"`, `"spatial_cv"`

- predictor:

  for a per-predictor diagnostic such as a response curve: the
  predictor's name

- key:

  asset key; default from `kind` and `predictor`

- href:

  where the file will be served from; default `path`

- title:

  human-readable title

## Value

the Item with the asset added

## Examples

``` r
item <- sdm_read(sdm_example("item-am-static.json"))
f <- tempfile(fileext = ".json")
sdm_diagnostics(variable_importance = c(depth = 0.6, sst = 0.4), path = f)
#> <sdm_diagnostics> bundle
#> • response curves: none
#> • variable importance: 2 predictors
#> • evaluation: none
#> written to /tmp/RtmpjKL7ym/file262479394a59.json
item <- sdm_add_diagnostic(item, f, "bundle")
item$assets$diagnostics[["sdm:diagnostic"]]
#> [1] "bundle"
```
