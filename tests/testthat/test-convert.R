# tools ----
test_that("the tool report names every external tool once", {
  t <- sdm_tools()
  expect_named(t, c("tool", "available", "detail", "used_by"))
  expect_setequal(t$tool, c("terra", "gdal", "gdal_cog", "sf", "arrow", "tippecanoe", "freestiler", "rashid"))
  expect_type(t$available, "logical")
  expect_true(all(is.na(t$detail[!t$available & t$tool != "rashid"])))
})

test_that("rashid counts as available from the supported version on, and an older one is named", {
  skip_on_os("windows")
  put <- function(version, env = parent.frame()) {
    dir <- fx_dir(env)
    exe <- file.path(dir, "rashid")
    writeLines(c("#!/bin/sh", sprintf('echo "rashid, version %s"', version)), exe)
    Sys.chmod(exe, "755")
    dir
  }
  withr::with_path(put("0.1.8"), action = "prefix", {
    t <- sdm_tools()
    expect_false(t$available[t$tool == "rashid"])
    expect_equal(t$detail[t$tool == "rashid"], "0.1.8 (needs 0.5.1 or later)")
  })
  withr::with_path(put("0.5.1"), action = "prefix", {
    t <- sdm_tools()
    expect_true(t$available[t$tool == "rashid"])
    expect_equal(t$detail[t$tool == "rashid"], "0.5.1")
  })
})

# cog ----
test_that("a raster becomes a valid COG, with a web-mercator copy on the tile grid", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  out <- sdm_cog(fx_raster(), file.path(dir, "sub", "gadus.tif"))
  expect_true(file.exists(out$path))
  expect_true(out$is_cog)
  expect_equal(out$bytes, file.size(out$path))
  expect_equal(out$driver, "COG")
  expect_equal(basename(out$web_mercator$path), "gadus_3857.tif")
  expect_true(out$web_mercator$is_cog)
  wm <- terra::rast(out$web_mercator$path)
  expect_equal(terra::crs(wm, describe = TRUE)$code, "3857")
  # on the web-map tile grid: the pixel size is that of a zoom level
  zoom <- log2(2 * pi * 6378137 / 256 / terra::res(wm)[1])
  expect_equal(zoom, round(zoom), tolerance = 1e-6)
  # the values of the source are kept
  expect_equal(terra::values(terra::rast(out$path))[, 1], terra::values(fx_raster())[, 1], tolerance = 1e-6)
})

test_that("each band carries its statistics in the file, valid percent included", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  dir <- fx_dir()
  r   <- fx_raster()
  r[1:10] <- NA
  r   <- c(r, r * 2)
  out <- sdm_cog(r, file.path(dir, "stats.tif"))
  expect_true(out$statistics)
  expect_true(out$is_cog && out$web_mercator$is_cog)
  tags <- function(path) {
    info <- grep("STATISTICS_", terra::describe(path), value = TRUE)
    v    <- as.numeric(sub(".*=", "", info))
    split(stats::setNames(v, sub("^\\s*STATISTICS_([A-Z_]+)=.*", "\\1", info)), rep(1:2, each = length(v) / 2))
  }
  t <- tags(out$path)
  v <- terra::values(r)
  expect_setequal(names(t[[1]]), c("MINIMUM", "MAXIMUM", "MEAN", "STDDEV", "VALID_PERCENT"))
  expect_equal(t[[1]][["MEAN"]], mean(v[, 1], na.rm = TRUE), tolerance = 1e-6)
  expect_equal(t[[2]][["MAXIMUM"]], max(v[, 2], na.rm = TRUE), tolerance = 1e-6)
  expect_equal(t[[1]][["VALID_PERCENT"]], 100 * (1 - 10 / terra::ncell(r)), tolerance = 1e-5)
  # population standard deviation, as gdal computes it
  expect_equal(t[[1]][["STDDEV"]], sqrt(mean((v[, 1] - mean(v[, 1], na.rm = TRUE))^2, na.rm = TRUE)), tolerance = 1e-6)
  # the copy on the tile grid has statistics of its own cells, most of which lie outside the data
  w <- tags(out$web_mercator$path)
  expect_setequal(names(w[[2]]), names(t[[2]]))
  expect_lt(w[[1]][["VALID_PERCENT"]], 100)
  # the values are those terra wrote, and the item reports the same statistics
  expect_equal(terra::values(terra::rast(out$path)), v, tolerance = 1e-6, ignore_attr = TRUE)
  band <- sdm_item_from_raster(out, fx_props(), datetime = "2019-01-01")$assets$data[["raster:bands"]][[1]]
  expect_equal(band$statistics$valid_percent, t[[1]][["VALID_PERCENT"]], tolerance = 1e-5)
  expect_equal(band$statistics$stddev, t[[1]][["STDDEV"]], tolerance = 1e-6)
})

test_that("without sf the COG is still written, with the statistics terra gives", {
  skip_if_not_installed("terra")
  local_mocked_bindings(has_pkg = function(pkg) !identical(pkg, "sf"))
  out <- sdm_cog(fx_raster(), file.path(fx_dir(), "plain.tif"), web_mercator = FALSE)
  expect_false(out$statistics)
  expect_true(out$is_cog)
})

test_that("web_mercator = FALSE writes one file; a path is accepted as the source", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  src <- file.path(dir, "src.tif")
  terra::writeRaster(fx_raster(), src)
  out <- sdm_cog(src, file.path(dir, "out.tif"), web_mercator = FALSE, datatype = "INT2S", resampling = "NEAREST")
  expect_null(out$web_mercator)
  expect_equal(list.files(dir), c("out.tif", "src.tif"))
  expect_true(any(grepl("Type=Int16", terra::describe(out$path), fixed = TRUE)))
  expect_error(sdm_cog(file.path(dir, "absent.tif"), file.path(dir, "x.tif")), "SpatRaster")
})

test_that("a raster without a coordinate reference system is taken as lon/lat, with a warning", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  r <- fx_raster(crs = "")
  expect_warning(out <- sdm_cog(r, file.path(dir, "nocrs.tif"), web_mercator = FALSE), "no coordinate reference system")
  expect_equal(terra::crs(terra::rast(out$path), describe = TRUE)$code, "4326")
})

test_that("a striped GeoTIFF is not a COG; a tiled one with overviews is", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  big <- terra::rast(nrows = 600, ncols = 800, xmin = -71, xmax = -65, ymin = 40, ymax = 45, crs = "EPSG:4326", vals = 1:480000)
  striped <- file.path(dir, "striped.tif")
  terra::writeRaster(big, striped, gdal = "TILED=NO")
  expect_false(sdm_is_cog(striped))
  tiled <- file.path(dir, "tiled.tif")
  terra::writeRaster(big, tiled, gdal = c("TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"))
  expect_false(sdm_is_cog(tiled))
  expect_true(sdm_cog(big, file.path(dir, "cog.tif"), web_mercator = FALSE)$is_cog)
  expect_error(sdm_is_cog(file.path(dir, "absent.tif")), "file not found")
})

test_that("a multi-layer raster keeps its layers", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  r   <- c(fx_raster(), fx_raster() * 2)
  names(r) <- c("mean", "se")
  out <- sdm_cog(r, file.path(dir, "two.tif"), web_mercator = FALSE)
  expect_true(out$is_cog)
  expect_equal(terra::nlyr(terra::rast(out$path)), 2)
})

# polygons ----
fx_sf <- function() {
  sq <- function(x0, y0) sf::st_polygon(list(rbind(c(x0, y0), c(x0 + 3, y0), c(x0 + 3, y0 + 2), c(x0, y0 + 2), c(x0, y0))))
  sf::st_sf(season = c("summer", "winter"), area_km2 = c(10.5, 20), geometry = sf::st_sfc(sq(-71, 40), sq(-68, 43), crs = 4326))
}

test_that("polygons are written as GeoParquet with the geo metadata and table fields", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")
  dir <- fx_dir()
  out <- sdm_polygons(fx_sf(), dir, name = "range", pmtiles = FALSE)
  expect_equal(basename(out$parquet$path), "range.parquet")
  expect_null(out$pmtiles)
  expect_null(out$link)
  expect_equal(out$bbox, c(-71, 40, -65, 45))
  tbl <- arrow::read_parquet(out$parquet$path, as_data_frame = FALSE)
  expect_equal(tbl$num_rows, 2)
  expect_equal(names(tbl), c("season", "area_km2", "bbox", "geometry"))
  geo <- jsonlite::fromJSON(tbl$metadata$geo, simplifyVector = FALSE)
  expect_equal(geo$version, "1.1.0")
  expect_equal(geo$primary_column, "geometry")
  expect_equal(geo$columns$geometry$encoding, "WKB")
  expect_equal(geo$columns$geometry$geometry_types, list("Polygon"))
  expect_equal(unlist(geo$columns$geometry$bbox), c(-71, 40, -65, 45))
  expect_equal(geo$columns$geometry$covering$bbox$xmin, list("bbox", "xmin"))
  expect_null(geo$columns$geometry$crs)
  # the geometry reads back
  df  <- as.data.frame(tbl)
  g   <- sf::st_as_sfc(structure(as.list(df$geometry), class = "WKB"), crs = 4326)
  expect_equal(as.numeric(sf::st_bbox(g)), c(-71, 40, -65, 45))
  expect_equal(df$bbox$xmin, c(-71, -68))
  a <- out$asset
  expect_equal(a$type, "application/vnd.apache.parquet")
  expect_equal(a[["proj:code"]], "EPSG:4326")
  expect_equal(a[["table:primary_geometry"]], "geometry")
  expect_equal(a[["table:row_count"]], 2)
  expect_equal(vapply(a[["table:columns"]], `[[`, "", "name"), c("season", "area_km2", "bbox", "geometry"))
  expect_equal(a[["table:columns"]][[1]]$type, "string")
  expect_equal(a[["file:checksum"]], sdm_checksum(out$parquet$path))
})

test_that("polygons in another projection are stored in EPSG:4326; a missing crs is refused", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")
  dir <- fx_dir()
  x   <- sf::st_transform(fx_sf(), 3857)
  out <- sdm_polygons(x, dir, pmtiles = FALSE)
  expect_equal(out$bbox, c(-71, 40, -65, 45), tolerance = 1e-6)
  no_crs <- fx_sf()
  sf::st_crs(no_crs) <- NA
  expect_error(sdm_polygons(no_crs, dir, pmtiles = FALSE), "no coordinate reference system")
  expect_error(sdm_polygons(data.frame(a = 1), dir, pmtiles = FALSE), "sf object")
  named_bbox <- fx_sf()
  named_bbox$bbox <- 1
  expect_error(sdm_polygons(named_bbox, dir, pmtiles = FALSE), "reserves")
})

test_that("polygons are tiled as PMTiles and make a valid range Item", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")
  skip_if(!nzchar(Sys.which("tippecanoe")) && !requireNamespace("freestiler", quietly = TRUE), "no tiler (tippecanoe or freestiler)")
  dir <- fx_dir()
  out <- sdm_polygons(fx_sf(), dir, name = "range", layer = "range", max_zoom = 4)
  expect_true(file.exists(out$pmtiles$path))
  expect_true(out$tiler %in% c("tippecanoe", "freestiler"))
  # magic number of a pmtiles v3 archive
  head <- readBin(out$pmtiles$path, "raw", 8)
  expect_equal(rawToChar(head[1:7]), "PMTiles")
  expect_equal(as.integer(head[8]), 3L)
  expect_equal(out$link$rel, "pmtiles")
  expect_equal(out$link$type, "application/vnd.pmtiles")
  expect_equal(out$link[["pmtiles:layers"]], list("range"))
  item <- sdm_item("example-range", sdm_props("range", "expert_range", "Example Marine Institute", taxon = "Eubalaena glacialis"),
                   assets = list(data = out$asset), bbox = out$bbox, datetime = "2024-01-01", links = list(out$link))
  expect_true(sdm_validate(item)$ok)
  ext <- unlist(item$stac_extensions)
  expect_true(all(c("https://stac-extensions.github.io/table/v1.2.0/schema.json",
                    "https://stac-extensions.github.io/web-map-links/v1.2.0/schema.json") %in% ext))
  expect_match(sdm_to_json(item, pretty = FALSE), '"pmtiles:layers":["range"]', fixed = TRUE)
})

test_that("the freestiler path writes PMTiles too", {
  skip_if_not_installed("sf")
  skip_if_not_installed("freestiler")
  f <- file.path(fx_dir(), "range.pmtiles")
  stacsdm4r:::write_pmtiles(fx_sf(), f, "range", "freestiler", 0, 4)
  expect_equal(rawToChar(readBin(f, "raw", 7)), "PMTiles")
})

test_that("without a tiler the error says what to install", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")
  local_mocked_bindings(find_tiler = function() {
    cli::cli_abort("No tiler found to write PMTiles.", class = "sdm_missing_tool", call = NULL)
  })
  expect_error(sdm_polygons(fx_sf(), fx_dir()), class = "sdm_missing_tool")
})

# keyed table ----
test_that("a keyed table is plain Parquet with sdm:spatial_key and column descriptions", {
  skip_if_not_installed("arrow")
  df  <- data.frame(h3 = c("85283473fffffff", "85283477fffffff"), value = c(0.12, 0.31), n = c(4L, 9L))
  out <- sdm_keyed_table(df, "h3", "h3", resolution = 5, path = file.path(fx_dir(), "cells.parquet"),
                         descriptions = c(h3 = "H3 cell index", value = "mean density (animals_km2)"))
  expect_equal(out$spatial_key, list(column = "h3", scheme = "h3", resolution = 5L))
  expect_equal(out$bytes, file.size(out$path))
  back <- as.data.frame(arrow::read_parquet(out$path))
  expect_equal(back, df, ignore_attr = TRUE)
  expect_null(arrow::read_parquet(out$path, as_data_frame = FALSE)$metadata$geo)
  a <- out$asset
  expect_equal(a[["sdm:spatial_key"]], out$spatial_key)
  expect_equal(a[["table:row_count"]], 2)
  expect_equal(a[["table:columns"]], list(
    list(name = "h3", type = "string", description = "H3 cell index"),
    list(name = "value", type = "double", description = "mean density (animals_km2)"),
    list(name = "n", type = "int32")))
  expect_null(a[["table:primary_geometry"]])
  item <- sdm_item("example-cells", sdm_props("density", "density_surface_model", "Example Marine Institute", value_unit = "animals_km2"),
                   assets = list(data = a), bbox = c(-125, 30, -115, 40), datetime = "2024-01-01")
  v <- sdm_validate(item)
  expect_true(v$ok)
  expect_false(any(grepl("^spatial-key", v$advice$rule)))
})

test_that("places need an href; the key must exist and be complete; geometry is refused", {
  skip_if_not_installed("arrow")
  df <- data.frame(place = c("a", "b"), value = c(1, 2))
  out <- sdm_keyed_table(df, "place", "places", href = "https://example.org/places.parquet")
  expect_equal(out$spatial_key$href, "https://example.org/places.parquet")
  expect_warning(sdm_keyed_table(df, "place", "places"), "href")
  expect_warning(sdm_keyed_table(df, "place", "h3"), "resolution")
  expect_error(sdm_keyed_table(df, "cell", "h3", 5), "not a column")
  expect_error(sdm_keyed_table(data.frame(place = c("a", NA), value = 1:2), "place", "places", href = "https://example.org/p"), "missing values")
  skip_if_not_installed("sf")
  expect_error(sdm_keyed_table(fx_sf(), "season", "places"), "no geometry column")
})

# value columns ----
test_that("a keyed table names its value column, and lists a value and its uncertainty as assets of one file", {
  skip_if_not_installed("arrow")
  df <- data.frame(h3 = c("85283473fffffff", "85283477fffffff"), value = c(0.12, 0.31), lo = c(0.08, 0.22),
                   hi = c(0.17, 0.41), se = c(0.02, 0.05))
  one <- sdm_keyed_table(df, "h3", "h3", 5, path = file.path(fx_dir(), "cells.parquet"), value_column = "value")
  expect_equal(one$asset[["sdm:value_column"]], "value")
  expect_named(one$assets, "data")
  expect_identical(one$assets$data, one$asset)
  # without it nothing changes
  none <- sdm_keyed_table(df, "h3", "h3", 5)
  expect_null(none$asset[["sdm:value_column"]])
  expect_named(none$assets, "data")

  out <- sdm_keyed_table(df, "h3", "h3", 5, path = file.path(fx_dir(), "cells.parquet"), value_column = "value", asset_key = "h3",
                         uncertainty = list(lo = list(type = "ci_lower", level = 0.95), hi = list(type = "ci_upper", level = 0.95), se = "se"))
  expect_named(out$assets, c("h3", "h3_lo", "h3_hi", "h3_se"))
  expect_identical(out$asset, out$assets$h3)
  # one file: the same href, size and checksum, and the same spatial key
  expect_length(unique(vapply(out$assets, `[[`, "", "href")), 1)
  expect_length(unique(vapply(out$assets, `[[`, "", "file:checksum")), 1)
  expect_true(all(vapply(out$assets, function(a) identical(a[["sdm:spatial_key"]], out$spatial_key), logical(1))))
  expect_equal(unname(vapply(out$assets, `[[`, "", "sdm:value_column")), c("value", "lo", "hi", "se"))
  expect_equal(out$assets$h3$roles, list("data"))
  lo <- out$assets$h3_lo
  expect_equal(lo$roles, list("uncertainty"))
  expect_equal(lo[c("sdm:uncertainty_type", "sdm:uncertainty_level", "sdm:of")],
               list(`sdm:uncertainty_type` = "ci_lower", `sdm:uncertainty_level` = 0.95, `sdm:of` = "h3"))
  # the level is only where it applies; the columns are described once, on the data asset
  expect_null(out$assets$h3_se[["sdm:uncertainty_level"]])
  expect_equal(out$assets$h3_se[["sdm:uncertainty_type"]], "se")
  expect_false(is.null(out$assets$h3[["table:columns"]]))
  expect_null(lo[["table:columns"]])
  # an Item of them is valid, gets no advice on these fields, and is written with one copy of the file
  item <- sdm_item("example-cells", sdm_props("density", "density_surface_model", "x"), out$assets,
                   bbox = c(-125, 30, -115, 40), datetime = "2024-01-01")
  v <- sdm_validate(item)
  expect_true(v$ok)
  expect_false(any(grepl("^value-column|^uncertainty", v$advice$rule)))
  dir <- fx_dir()
  sdm_write_catalog(dir, sdm_collection("example", "Cells", list(item)), list(item), index = FALSE)
  written <- sdm_read(file.path(dir, "example/items/example-cells.json"))
  expect_equal(unique(vapply(written$assets, `[[`, "", "href")), "./cells.parquet")
  expect_equal(sdm_validate(dir, level = "conformant", rashid = "never")$level, "conformant")
})

test_that("several value columns are several data assets; of says which one an uncertainty qualifies", {
  skip_if_not_installed("arrow")
  df  <- data.frame(place = c("a", "b"), mean = c(1, 2), median = c(1.5, 2.5), mean_sd = c(0.1, 0.2), median_sd = c(0.3, 0.4))
  out <- sdm_keyed_table(df, "place", "places", href = "https://example.org/places.parquet", value_column = c("mean", "median"),
                         uncertainty = list(mean_sd = "sd", median_sd = list(type = "sd", of = "median", title = "SD of the median")))
  expect_named(out$assets, c("data_mean", "data_median", "data_mean_mean_sd", "data_median_median_sd"))
  expect_equal(out$assets$data_mean_mean_sd[["sdm:of"]], "data_mean")
  expect_equal(out$assets$data_median_median_sd[["sdm:of"]], "data_median")
  expect_equal(out$assets$data_median_median_sd$title, "SD of the median")
  expect_identical(out$asset, out$assets$data_mean)
  expect_true(sdm_validate(sdm_item("x", sdm_props("density", "gam", "x"), out$assets, datetime = "2024-01-01"))$ok)
  # wrong input is refused before a file is written
  f <- file.path(fx_dir(), "never.parquet")
  kt <- function(...) sdm_keyed_table(df, "place", "places", href = "https://example.org/places.parquet", path = f, ...)
  expect_error(kt(value_column = "density"), "names no column of the table: density")
  expect_error(kt(value_column = "place"), "names no column of the table: place")
  expect_error(kt(uncertainty = c(mean_sd = "sd")), "every value column is an uncertainty")
  expect_error(kt(value_column = "mean", uncertainty = list(mean_sd = list(type = "sd", of = "median"))), "`of` must be a value column")
  expect_error(kt(value_column = "mean", uncertainty = list(mean_sd = list(type = "variance"))), "uncertainty_type", class = "sdm_invalid")
  expect_error(kt(value_column = "mean", uncertainty = list(mean_sd = list(type = "ci_lower", level = 95))), "uncertainty_level", class = "sdm_invalid")
  expect_error(kt(value_column = "mean", uncertainty = list("sd")), "named by column")
  expect_error(kt(value_column = "mean", uncertainty = list(mean_sd = list(kind = "sd"))), "each entry of `uncertainty`")
  expect_false(file.exists(f))
})

test_that("polygons name their value column and list an uncertainty column of the same file", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")
  x <- fx_sf()
  x$suitability <- seq(0.2, 0.8, length.out = nrow(x))
  x$q05         <- x$suitability - 0.1
  out <- sdm_polygons(x, fx_dir(), name = "range", pmtiles = FALSE, value_column = "suitability",
                      uncertainty = list(q05 = list(type = "quantile", level = 0.05)))
  expect_named(out$assets, c("data", "data_q05"))
  expect_identical(out$asset, out$assets$data)
  expect_equal(out$asset[["sdm:value_column"]], "suitability")
  expect_equal(out$asset[["table:primary_geometry"]], "geometry")
  q <- out$assets$data_q05
  expect_equal(q[c("sdm:uncertainty_type", "sdm:uncertainty_level", "sdm:of", "sdm:value_column")],
               list(`sdm:uncertainty_type` = "quantile", `sdm:uncertainty_level` = 0.05, `sdm:of` = "data", `sdm:value_column` = "q05"))
  expect_equal(q$href, out$asset$href)
  expect_equal(q[["table:primary_geometry"]], "geometry")
  item <- sdm_item("example-range", sdm_props("suitability", "expert_range", "x"), out$assets, bbox = out$bbox, datetime = "2024-01-01")
  v <- sdm_validate(item)
  expect_true(v$ok)
  expect_false(any(grepl("^value-column|^uncertainty", v$advice$rule)))
  # the geometry and bbox columns hold no value; without the argument the asset is as before
  expect_error(sdm_polygons(x, fx_dir(), pmtiles = FALSE, value_column = "geometry"), "names no column of the table")
  plain <- sdm_polygons(x, fx_dir(), pmtiles = FALSE)
  expect_null(plain$asset[["sdm:value_column"]])
  expect_named(plain$assets, "data")
  expect_true("value-column" %in% sdm_validate(sdm_item("p", sdm_props("range", "expert_range", "x"), plain$assets,
                                                        bbox = plain$bbox, datetime = "2024-01-01"))$advice$rule)
})
