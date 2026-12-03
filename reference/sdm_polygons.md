# Write polygons as GeoParquet and PMTiles

The representation of the extension for custom polygons, such as expert
ranges: the full-resolution polygons as GeoParquet with the geometry in
EPSG:4326 for analysis, and a PMTiles archive of vector tiles for
display.

## Usage

``` r
sdm_polygons(
  x,
  dir,
  name = "polygons",
  layer = name,
  pmtiles = TRUE,
  min_zoom = 0,
  max_zoom = NULL,
  value_column = NULL,
  uncertainty = NULL,
  asset_key = "data"
)
```

## Arguments

- x:

  an `sf` object, or the path of a vector file that `sf` reads

- dir:

  folder to write to

- name:

  file name without extension

- layer:

  name of the layer in the PMTiles archive

- pmtiles:

  whether to write the PMTiles archive: `TRUE` stops with instructions
  when no tiler is available, `FALSE` writes GeoParquet only

- min_zoom, max_zoom:

  zoom range of the tiles; `max_zoom = NULL` lets the tiler choose

- value_column:

  name of the column that holds the value (`sdm:value_column`), or
  several: the file is then listed once per value column, as assets that
  share its `href`

- uncertainty:

  which value columns are an uncertainty of another, named by column:
  the `sdm:uncertainty_type` alone (`c(se = "se")`), or a list with
  `type` and optionally `level` (`sdm:uncertainty_level`), `of` (the
  value column it qualifies; default the first that is not an
  uncertainty) and `title`, e.g.
  `list(lo = list(type = "ci_lower", level = 0.95), hi = list(type = "ci_upper", level = 0.95))`

- asset_key:

  key of the data asset in `assets`

## Value

list with `parquet` and `pmtiles` (each a list with `path` and `bytes`;
`pmtiles` is `NULL` when not written), `bbox`, `layer`, `tiler`, and
ready-made STAC pieces: `asset` (the `data` asset with `table:columns`,
`table:primary_geometry`, `table:row_count`, `proj:code`, size, checksum
and, when given, `sdm:value_column`), `assets` (every asset of the file,
named by key: `asset` under `asset_key`, or one per value column as
`<asset_key>_<column>` when several hold a value, and each uncertainty
column as `<key of its data asset>_<column>` with
`sdm:uncertainty_type`, `sdm:of` and `sdm:uncertainty_level`; pass it as
the `assets` of
[`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md))
and `link` (the web-map-links `pmtiles` link)

## Details

GeoParquet is written with `sf` and `arrow` (geometry as WKB, GeoParquet
1.1 metadata with a `bbox` covering column, so readers can skip row
groups; the coordinate reference system is left out of the metadata,
which by the GeoParquet specification means longitude and latitude on
WGS 84). PMTiles needs the program `tippecanoe` on the `PATH`, or the
`freestiler` package.

## Examples

``` r
square <- sf::st_polygon(list(rbind(c(-71, 40), c(-65, 40), c(-65, 45), c(-71, 45), c(-71, 40))))
x <- sf::st_sf(season = "summer", geometry = sf::st_sfc(square, crs = 4326))
out <- sdm_polygons(x, tempdir(), name = "range", pmtiles = FALSE)
out$asset[["table:primary_geometry"]]
#> [1] "geometry"
```
