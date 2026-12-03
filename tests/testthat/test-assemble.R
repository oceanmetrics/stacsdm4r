# json ----
test_that("arrays of length one stay arrays", {
  doc <- list(
    type = "Feature", stac_extensions = sdm_extension(), id = "x", bbox = c(1, 2, 3, 4),
    properties = list(`sdm:predictors` = "depth", `sdm:derived_from` = "source-a", keywords = "sdm",
                      `proj:shape` = c(1, 1), title = "a scalar stays a scalar", `sdm:month` = 2L),
    links = list(), assets = list(data = list(href = "https://example.org/a.tif", roles = "data",
                                              `pmtiles:layers` = "range", `raster:bands` = list(list(data_type = "float32")))))
  o <- jsonlite::fromJSON(sdm_to_json(doc), simplifyVector = FALSE)
  expect_type(o$stac_extensions, "list")
  expect_type(o$assets$data$roles, "list")
  expect_equal(o$assets$data$roles, list("data"))
  expect_equal(o$properties[["sdm:predictors"]], list("depth"))
  expect_equal(o$properties[["sdm:derived_from"]], list("source-a"))
  expect_equal(o$properties$keywords, list("sdm"))
  expect_equal(o$assets$data[["pmtiles:layers"]], list("range"))
  expect_equal(o$properties$title, "a scalar stays a scalar")
  expect_identical(o$properties[["sdm:month"]], 2L)
  expect_length(o$bbox, 4)
  expect_match(sdm_to_json(doc, pretty = FALSE), '"roles":["data"]', fixed = TRUE)
  expect_match(sdm_to_json(doc, pretty = FALSE), '"stac_extensions":["https://oceanmetrics.io', fixed = TRUE)
})

test_that("roles and ids of an area, sdm:areas and sdm:reviews stay arrays at length one; a reviewer stays an object", {
  # written by hand, with scalars where the specification has arrays of scalars
  doc <- fx_item()
  doc$properties[["sdm:areas"]]   <- list(list(roles = "mask", gazetteer = "https://example.org/places", ids = 3L))
  doc$properties[["sdm:reviews"]] <- list(list(reviewer = list(name = "Josiah Carberry"), date = "2026-11-20", rating = 4L))
  doc$assets$range                <- list(href = "https://example.org/range.parquet", roles = "area")
  j <- sdm_to_json(doc, pretty = FALSE)
  expect_match(j, '"sdm:areas":[{"roles":["mask"],"gazetteer":"https://example.org/places","ids":[3]}]', fixed = TRUE)
  expect_match(j, '"sdm:reviews":[{"reviewer":{"name":"Josiah Carberry"},"date":"2026-11-20","rating":4}]', fixed = TRUE)
  expect_match(j, '"roles":["area"]', fixed = TRUE)
  expect_true(sdm_validate(doc)$ok)
  # one string id stays a string in an array; several areas and reviews are written as they are
  doc$properties[["sdm:areas"]]   <- list(list(roles = c("background", "mask"), ids = "fao:21"), list(roles = "mask", asset = "range"))
  doc$properties[["sdm:reviews"]] <- list(list(reviewer = list(id = "https://example.org/reviewers/r-0042"), date = "2026-11-21"))
  j <- sdm_to_json(doc, pretty = FALSE)
  expect_match(j, '"sdm:areas":[{"roles":["background","mask"],"ids":["fao:21"]},{"roles":["mask"],"asset":"range"}]', fixed = TRUE)
  expect_match(j, '"sdm:reviews":[{"reviewer":{"id":"https://example.org/reviewers/r-0042"},"date":"2026-11-21"}]', fixed = TRUE)
  expect_true(sdm_validate(doc)$ok)
  # with arrays on one line the document is the same
  expect_equal(jsonlite::fromJSON(sdm_to_json(doc, arrays = "inline"), simplifyVector = FALSE), jsonlite::fromJSON(j, simplifyVector = FALSE))
  expect_match(sdm_to_json(doc, arrays = "inline"), '"roles": ["background", "mask"]', fixed = TRUE)
  # in summaries too
  s <- sdm_to_json(list(summaries = list(`sdm:areas` = list(list(roles = "mask", ids = "fao:21")))), pretty = FALSE)
  expect_equal(s, '{"summaries":{"sdm:areas":[{"roles":["mask"],"ids":["fao:21"]}]}}')
})

test_that("one object in the place of sdm:areas or sdm:reviews is not made an array: it is invalid, as it is on disk", {
  # the constructors wrap one object; the serialiser does not repair a document
  doc <- fx_item()
  doc$properties[["sdm:areas"]] <- list(roles = "mask", ids = 3L)
  expect_match(sdm_to_json(doc, pretty = FALSE), '"sdm:areas":{"roles":["mask"],"ids":[3]}', fixed = TRUE)
  expect_equal(sdm_validate(doc)$errors$pointer, "/properties/sdm:areas")
  doc$properties[["sdm:areas"]]   <- NULL
  doc$properties[["sdm:reviews"]] <- list(reviewer = list(name = "Josiah Carberry"), date = "2026-11-20")
  expect_equal(sdm_validate(doc)$errors$pointer, "/properties/sdm:reviews")
  # the same object through sdm_props is an array of one
  ok <- fx_item(props = fx_props(reviews = list(reviewer = list(name = "Josiah Carberry"), date = "2026-11-20")))
  expect_match(sdm_to_json(ok, pretty = FALSE), '"sdm:reviews":[{"reviewer":{"name":"Josiah Carberry"},"date":"2026-11-20"}]', fixed = TRUE)
})

test_that("the conformance fixtures of areas and reviews survive a read and a write unchanged", {
  fx <- sdm_conformance()
  for (f in fx$file[fx$path %in% c("valid/item-areas.json", "valid/item-reviews.json")]) {
    original <- jsonlite::fromJSON(f, simplifyVector = FALSE)
    expect_identical(jsonlite::fromJSON(sdm_to_json(sdm_read(f)), simplifyVector = FALSE), original, info = basename(f))
  }
  areas <- sdm_read(fx$file[fx$path == "valid/item-areas.json"])$properties[["sdm:areas"]]
  # a mixed array of identifiers keeps the kind of each entry
  expect_identical(areas[[1]]$ids, list("marine_realms:3", 11L))
})

test_that("summaries, I() and data frames are arrays; empty objects stay objects; NULL is null", {
  j <- sdm_to_json(list(
    summaries = list(`sdm:method` = "gam", `sdm:month` = 1L), custom = I("one"), plain = "one",
    assets = list(), properties = list(), links = list(), datetime = NULL,
    metrics = data.frame(name = c("auc", "tss"), value = c(0.9, 0.6), partition = c("cv", NA))), pretty = FALSE)
  expect_match(j, '"sdm:method":["gam"]', fixed = TRUE)
  expect_match(j, '"sdm:month":[1]', fixed = TRUE)
  expect_match(j, '"custom":["one"],"plain":"one"', fixed = TRUE)
  expect_match(j, '"assets":{},"properties":{},"links":[]', fixed = TRUE)
  expect_match(j, '"datetime":null', fixed = TRUE)
  expect_match(j, '"metrics":[{"name":"auc","value":0.9,"partition":"cv"},{"name":"tss","value":0.6}]', fixed = TRUE)
})

test_that("numbers keep their precision and NA becomes null", {
  j <- sdm_to_json(list(a = 0.1234567890123, b = 1843200, c = 100000, y = I(c(1.5, NA, 3))), pretty = FALSE)
  expect_equal(j, '{"a":0.1234567890123,"b":1843200,"c":100000,"y":[1.5,null,3]}')
})

test_that("every bundled example survives a read and a write unchanged", {
  for (name in sdm_example()) {
    path <- sdm_example(name)
    a    <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    f    <- tempfile(fileext = ".json")
    sdm_write(sdm_read(path), f)
    expect_identical(jsonlite::fromJSON(f, simplifyVector = FALSE), a, info = name)
  }
})

test_that("sdm_read keeps where the document came from, and sdm_write drops it", {
  path <- sdm_example("item-am-static.json")
  item <- sdm_read(path)
  expect_equal(attr(item, "sdm_source"), normalizePath(path))
  expect_null(attr(sdm_read(sdm_to_json(item)), "sdm_source"))
  expect_error(sdm_read(file.path(tempdir(), "no-such.json")), "not found")
})

test_that("arrays of scalars can be written on one line, and parse to the same document", {
  item <- fx_item(props = sdm_props("probability", "gam", "x", value_range = c(0, 1), env_datetime = c(2019, NA),
                                    predictors = list(sdm_predictor("depth"), "sst")))
  wide <- sdm_to_json(item, arrays = "inline")
  tall <- sdm_to_json(item)
  expect_identical(tall, sdm_to_json(item, arrays = "expanded"))
  expect_identical(jsonlite::fromJSON(wide, simplifyVector = FALSE), jsonlite::fromJSON(tall, simplifyVector = FALSE))
  expect_lt(length(strsplit(wide, "\n")[[1]]), length(strsplit(tall, "\n")[[1]]))
  expect_match(wide, '"bbox": [-71, 40, -65, 45]', fixed = TRUE)
  expect_match(wide, '"sdm:value_range": [0, 1]', fixed = TRUE)
  expect_match(wide, '"sdm:env_datetime": ["2019-01-01T00:00:00Z", null]', fixed = TRUE)
  expect_match(wide, sprintf('"stac_extensions": ["%s"]', sdm_extension()), fixed = TRUE)
  # an array of one stays an array; coordinates are pairs on a line
  expect_match(wide, '"roles": ["data"]', fixed = TRUE)
  expect_match(wide, "[-71, 40]", fixed = TRUE)
  # the default layout has one element per line
  expect_match(tall, '"bbox": \\[\n\\s+-71,\n')
  # arrays of objects, and arrays that mix strings with objects, are laid out as before
  expect_match(wide, '"sdm:predictors": \\[\n\\s+\\{')
  # an array that mixes kinds of scalars cannot be a vector and keeps every value
  mixed <- sdm_to_json(list(values = list("a", 1, TRUE, NULL)), arrays = "inline")
  expect_identical(jsonlite::fromJSON(mixed, simplifyVector = FALSE)$values, list("a", 1L, TRUE, NULL))
  expect_match(sdm_to_json(list(interval = list(list(NULL, NULL))), arrays = "inline", pretty = FALSE), '{"interval":[[null,null]]}', fixed = TRUE)
  expect_match(sdm_to_json(list(keywords = list()), arrays = "inline", pretty = FALSE), '{"keywords":[]}', fixed = TRUE)
  expect_error(sdm_to_json(item, arrays = "compact"), "should be one of")
  # the file writer takes the same option, and the result validates as it stands
  f <- file.path(fx_dir(), "item.json")
  sdm_write(item, f, arrays = "inline")
  expect_identical(paste(readLines(f), collapse = "\n"), wide)
  expect_true(sdm_validate(f)$ok)
})

# versions ----
test_that("sdm_version and stac_version stamp an Item and a Collection for a 1.0.0 writer", {
  props <- sdm_props("suitability", "gam", "Example Marine Institute", version = "1.0.0")
  asset <- sdm_asset("https://example.org/sdm/gadus_morhua.tif", version = "1.0.0")
  item  <- sdm_item("example-gadus_morhua", props, list(data = asset), bbox = c(-71, 40, -65, 45), datetime = "2019-01-01",
                    sdm_version = "1.0.0", stac_version = "1.0.0")
  expect_equal(item$stac_version, "1.0.0")
  expect_equal(unlist(item$stac_extensions), sdm_extension("1.0.0"))
  expect_equal(sdm_validate(item)$schema, "sdm-1.0.0")
  # the Item gets the checks of the version it names: richness came with 1.1.0
  rich <- sdm_props("richness", "derived_merge", "x")
  expect_error(sdm_item("r", rich, bbox = c(0, 0, 1, 1), datetime = "2019-01-01", sdm_version = "1.0.0"), "response_type", class = "sdm_invalid")
  expect_equal(sdm_item("r", rich, bbox = c(0, 0, 1, 1), datetime = "2019-01-01")$stac_version, "1.1.0")
  # under stac 1.0.0 item_assets is an extension, under 1.1.0 a core field
  ia   <- list(data = list(type = "image/tiff; application=geotiff; profile=cloud-optimized", roles = list("data")))
  coll <- sdm_collection("example", "Example surfaces", list(item), item_assets = ia, sdm_version = "1.0.0", stac_version = "1.0.0")
  expect_equal(coll$stac_version, "1.0.0")
  expect_true("https://stac-extensions.github.io/item-assets/v1.0.0/schema.json" %in% unlist(coll$stac_extensions))
  expect_equal(utils::tail(unlist(coll$stac_extensions), 1), sdm_extension("1.0.0"))
  expect_equal(sdm_validate(coll)$schema, "sdm-1.0.0")
  new <- sdm_collection("example", "Example surfaces", list(fx_item()), item_assets = ia)
  expect_false(any(grepl("item-assets", unlist(new$stac_extensions))))
  # a static catalog written for stac 1.0.0 gets a root catalog of the same version
  dir <- fx_dir()
  sdm_write_catalog(dir, coll, list(item), index = FALSE)
  expect_equal(sdm_read(file.path(dir, "catalog.json"))$stac_version, "1.0.0")
  expect_true(sdm_validate(dir)$ok)
  expect_equal(sdm_catalog("node", "A node", stac_version = "1.0.0")$stac_version, "1.0.0")
  expect_equal(sdm_catalog("node", "A node")$stac_version, "1.1.0")
  expect_error(sdm_item("r", rich, datetime = "2019-01-01", stac_version = "0.9.0"), "`stac_version` must be one of: 1.1.0, 1.0.0")
  expect_error(sdm_collection("example", "x", list(item), stac_version = "2.0"), "stac_version")
  expect_error(sdm_item("r", rich, datetime = "2019-01-01", sdm_version = "3.0.0"), "released version of the SDM extension")
})

test_that("an asset is checked against the version asked for", {
  # the spatial key came with 1.1.0
  key <- sdm_spatial_key("h3", "h3", resolution = 5)
  expect_equal(sdm_asset("https://example.org/cells.parquet", spatial_key = key)[["sdm:spatial_key"]]$scheme, "h3")
  expect_error(sdm_asset("https://example.org/cells.parquet", spatial_key = key, version = "1.0.0"), "spatial_key", class = "sdm_invalid")
  expect_equal(sdm_asset("https://example.org/se.tif", roles = "uncertainty", version = "1.0.0")$roles, list("uncertainty"))
  expect_error(sdm_asset("https://example.org/se.tif", version = "1.2.0"), "released version")
})

test_that("an asset takes value_column and uncertainty_level as arguments, checked by the schema", {
  a <- sdm_asset("https://example.org/sdm/cells.parquet", value_column = "density")
  expect_equal(a[["sdm:value_column"]], "density")
  u <- sdm_asset("https://example.org/sdm/cells.parquet", roles = "uncertainty", value_column = "lo",
                 uncertainty_type = "ci_lower", uncertainty_level = 0.95, of = "data")
  expect_equal(u[c("sdm:value_column", "sdm:uncertainty_level", "sdm:uncertainty_type", "sdm:of")],
               list(`sdm:value_column` = "lo", `sdm:uncertainty_level` = 0.95, `sdm:uncertainty_type` = "ci_lower", `sdm:of` = "data"))
  expect_true(sdm_validate(fx_item(assets = list(data = a, data_lo = u)))$ok)
  # a proportion strictly between 0 and 1, and a non-empty column name
  for (level in list(0, 1, 95, "0.95")) {
    expect_error(sdm_asset("https://example.org/lo.tif", uncertainty_type = "ci_lower", uncertainty_level = level),
                 "sdm:uncertainty_level", class = "sdm_invalid")
  }
  expect_error(sdm_asset("https://example.org/sdm/cells.parquet", value_column = ""), "sdm:value_column", class = "sdm_invalid")
  expect_error(sdm_asset("https://example.org/sdm/cells.parquet", value_column = 2), "sdm:value_column", class = "sdm_invalid")
  # both fields came with 1.1.0
  expect_error(sdm_asset("https://example.org/sdm/cells.parquet", value_column = "density", version = "1.0.0"), class = "sdm_invalid")
  expect_error(sdm_asset("https://example.org/lo.tif", uncertainty_level = 0.95, version = "1.0.0"), class = "sdm_invalid")
})

# pieces ----
test_that("an asset gets its sdm fields prefixed, and size and checksum from a local file", {
  a <- sdm_asset("https://example.org/se.tif", roles = "uncertainty", title = "SE", uncertainty_type = "se", of = "data", month = 2)
  expect_equal(a[["sdm:uncertainty_type"]], "se")
  expect_equal(a[["sdm:of"]], "data")
  expect_identical(a[["sdm:month"]], 2L)
  expect_equal(a$roles, list("uncertainty"))
  expect_equal(a$type, "image/tiff; application=geotiff; profile=cloud-optimized")
  expect_null(a[["file:size"]])
  expect_error(sdm_asset("https://example.org/se.tif", uncertainty_type = "variance"), "uncertainty_type")
  expect_error(sdm_asset("https://example.org/a.tif", value_col = "v"), "namespace is closed")
  f <- tempfile(fileext = ".csv")
  writeBin(charToRaw("abc"), f)
  b <- sdm_asset(f, roles = "report", report_standard = "odmap", "table:row_count" = 1)
  expect_equal(b[["file:size"]], 3)
  expect_equal(b[["file:checksum"]], sdm_checksum(f))
  expect_equal(b$type, "text/csv")
  expect_equal(b[["table:row_count"]], 1)
})

# item ----
test_that("an asset with role area holds the polygons an area names by its key", {
  a <- sdm_asset("https://example.org/sdm/range.parquet", roles = "area", title = "IUCN range")
  expect_equal(a$roles, list("area"))
  expect_equal(a$type, "application/vnd.apache.parquet")
  item <- fx_item(props = fx_props(areas = sdm_area("mask", scheme = "iucn_range", asset = "range")),
                  assets = list(data = sdm_asset("https://example.org/sdm/p.tif"), range = a))
  expect_true(sdm_validate(item)$ok)
  expect_false(any(grepl("^area-", sdm_validate(item)$advice$rule)))
})

test_that("an Item has the STAC core fields and lists the extensions its fields need", {
  item <- fx_item(title = "Cod", description = "d", version = 2, collection = "example",
                  links = list(sdm_link("describedby", "https://example.org/rmms.json")),
                  "sci:citation" = "Example (2026).")
  expect_equal(item$type, "Feature")
  expect_equal(item$stac_version, "1.1.0")
  expect_equal(item$bbox, c(-71, 40, -65, 45))
  expect_equal(item$geometry$coordinates[[1]][[3]], c(-65, 45))
  expect_equal(item$properties$datetime, "2019-01-01T00:00:00Z")
  expect_equal(item$properties$version, "2")
  expect_equal(item$collection, "example")
  ext <- unlist(item$stac_extensions)
  expect_true(all(c("https://stac-extensions.github.io/version/v1.2.0/schema.json",
                    "https://stac-extensions.github.io/scientific/v1.0.0/schema.json") %in% ext))
  expect_equal(ext[length(ext)], sdm_extension())
  expect_true(sdm_validate(item)$ok)
  expect_equal(unlist(fx_item(sdm_version = "1.0.0", props = sdm_props("suitability", "gam", "x", version = "1.0.0"))$stac_extensions),
               sdm_extension("1.0.0"))
})

test_that("an observation window writes datetime as null; a missing date-time defaults to now", {
  item <- fx_item(datetime = NULL, start_datetime = "2003-01-01", end_datetime = as.Date("2019-12-31"))
  expect_true("datetime" %in% names(item$properties))
  expect_null(item$properties$datetime)
  expect_equal(item$properties$end_datetime, "2019-12-31T23:59:59Z")
  expect_match(sdm_to_json(item, pretty = FALSE), '"datetime":null,"start_datetime":"2003-01-01T00:00:00Z"', fixed = TRUE)
  expect_error(fx_item(datetime = NULL, start_datetime = "2003-01-01"), "both")
  expect_match(fx_item(datetime = NULL)$properties$datetime, "^[0-9]{4}-[0-9]{2}-[0-9]{2}T")
})

test_that("an Item without a bbox has a null geometry; invalid input is refused", {
  item <- fx_item(bbox = NULL)
  expect_true("geometry" %in% names(item))
  expect_null(item$geometry)
  expect_false("bbox" %in% names(item))
  expect_error(fx_item(props = list(`sdm:method` = "gam")), "missing required property 'sdm:response_type'")
  expect_error(fx_item(assets = list(sdm_asset("https://example.org/a.tif"))), "named by asset key")
  expect_error(fx_item(bbox = c(1, 2)), "west, south, east, north")
  expect_error(fx_item("sdm:method" = "glm"), "given twice")
})

test_that("an Item from a raster is filled from the file", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  cog <- sdm_cog(fx_raster(), file.path(dir, "gadus.tif"))
  item <- sdm_item_from_raster(cog, fx_props(value_unit = "unitless"), datetime = "2019-01-01", title = "Cod", asset_title = "Surface")
  a <- item$assets$data
  expect_equal(item$id, "gadus")
  expect_equal(item$properties$title, "Cod")
  expect_equal(a$title, "Surface")
  expect_equal(item$bbox, c(-71, 40, -65, 45))
  expect_equal(a[["proj:code"]], "EPSG:4326")
  expect_equal(a[["proj:shape"]], c(40, 60))
  expect_equal(a[["proj:transform"]], c(0.1, 0, -71, 0, -0.125, 45, 0, 0, 1))
  expect_equal(a[["proj:bbox"]], c(-71, 40, -65, 45))
  expect_equal(a$type, "image/tiff; application=geotiff; profile=cloud-optimized")
  expect_equal(a[["file:size"]], file.size(cog$path))
  expect_equal(a[["file:checksum"]], sdm_checksum(cog$path))
  band <- a[["raster:bands"]][[1]]
  expect_equal(band$data_type, "float32")
  expect_equal(band$nodata, "nan")
  expect_equal(band$unit, "unitless")
  vals <- terra::values(terra::rast(cog$path))[, 1]
  expect_equal(band$statistics$minimum, min(vals))
  expect_equal(band$statistics$maximum, max(vals))
  expect_equal(band$statistics$mean, mean(vals), tolerance = 1e-6)
  # the web-mercator copy is a second asset that is not the data asset
  expect_equal(item$assets$visual$roles, list("visual"))
  expect_equal(item$assets$visual[["proj:code"]], "EPSG:3857")
  ext <- unlist(item$stac_extensions)
  expect_true(all(c("https://stac-extensions.github.io/projection/v2.0.0/schema.json",
                    "https://stac-extensions.github.io/raster/v1.1.0/schema.json",
                    "https://stac-extensions.github.io/file/v2.1.0/schema.json") %in% ext))
})

test_that("a projected raster gets a longitude and latitude bbox", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 500000, xmax = 600000, ymin = 4500000, ymax = 4600000,
                   crs = "EPSG:32619", vals = 1:100)
  f <- file.path(dir, "utm.tif")
  terra::writeRaster(r, f)
  item <- sdm_item_from_raster(f, fx_props(), datetime = "2019-01-01", stats = FALSE)
  expect_equal(item$assets$data[["proj:code"]], "EPSG:32619")
  expect_true(all(item$bbox[c(1, 3)] > -70 & item$bbox[c(1, 3)] < -67))
  expect_true(all(item$bbox[c(2, 4)] > 40 & item$bbox[c(2, 4)] < 42))
  expect_equal(item$assets$data[["proj:bbox"]], c(500000, 4500000, 600000, 4600000))
  expect_null(item$assets$data[["raster:bands"]][[1]]$statistics)
  expect_equal(item$assets$data$type, "image/tiff; application=geotiff")
})

# collection and catalog ----
item_a <- fx_item()
item_b <- fx_item("example-other", bbox = c(-60, 20, -50, 30), datetime = "2020-06-01",
                  props = sdm_props("density", "density_surface_model", "Another Institute", "seasonal", taxon = "Stenella frontalis"))

# areas and reviews of an Item that exists ----
test_that("sdm_add_review appends a review and changes nothing else", {
  item   <- fx_item(version = "7", props = fx_props(reviews = sdm_review("Josiah Carberry", "2026-11-20", rating = 4, version = "7")))
  second <- sdm_review(sdm_reviewer(id = "https://example.org/reviewers/r-0042"), "2026-11-21")
  out    <- sdm_add_review(item, second)
  expect_length(out$properties[["sdm:reviews"]], 2)
  expect_equal(out$properties[["sdm:reviews"]][[1]], item$properties[["sdm:reviews"]][[1]])
  expect_equal(out$properties[["sdm:reviews"]][[2]], second)
  # everything but the field is as it was: version, date-times, extensions, assets, links
  rest <- function(x) { x$properties[["sdm:reviews"]] <- NULL; x }
  expect_identical(rest(out), rest(item))
  expect_identical(names(out$properties), names(item$properties))
  expect_true(sdm_validate(out)$ok)
  # the same review again is not a second review; a review that differs in one field is
  expect_identical(sdm_add_review(out, second), out)
  expect_length(sdm_add_review(out, sdm_review(sdm_reviewer(id = "https://example.org/reviewers/r-0042"), "2026-11-22"))$properties[["sdm:reviews"]], 3)
  # several at once, each added once
  both <- sdm_add_review(item, list(second, second, sdm_review("Josiah Carberry", "2026-11-23", rating = 5)))
  expect_length(both$properties[["sdm:reviews"]], 3)
})

test_that("sdm_add_review and sdm_add_area start the field on a document that has none, read from a file or built", {
  item <- sdm_read(sdm_example("item-nc-seasonal.json"))
  expect_null(item$properties[["sdm:reviews"]])
  out <- sdm_add_review(item, sdm_review("Josiah Carberry", "2026-11-20", rating = 2))
  expect_equal(out$properties[["sdm:reviews"]], list(list(reviewer = list(name = "Josiah Carberry"), date = "2026-11-20", rating = 2L)))
  expect_identical(out$stac_extensions, item$stac_extensions)
  expect_true(sdm_validate(out)$ok)
  # a review read back from json (a number, not an R integer) is recognised as the same review
  back <- jsonlite::fromJSON(sdm_to_json(out), simplifyVector = FALSE)
  expect_length(sdm_add_review(back, sdm_review("Josiah Carberry", "2026-11-20", rating = 2))$properties[["sdm:reviews"]], 1)
  area  <- sdm_area("mask", scheme = "eez", gazetteer = "https://example.org/places", ids = "eez:8456")
  out2  <- sdm_add_area(out, area)
  expect_equal(out2$properties[["sdm:areas"]], list(area))
  expect_identical(sdm_add_area(out2, area), out2)
  expect_length(sdm_add_area(out2, list(area, sdm_area("background", href = "https://example.org/bg.parquet")))$properties[["sdm:areas"]], 2)
  expect_true(sdm_validate(out2)$ok)
  expect_match(sdm_to_json(out2, pretty = FALSE), '"sdm:areas":[{"roles":["mask"],"scheme":"eez","gazetteer":"https://example.org/places","ids":["eez:8456"]}]', fixed = TRUE)
})

test_that("sdm_add_area and sdm_add_review check what they are given", {
  item <- fx_item()
  expect_error(sdm_add_area(item, list(title = "no roles")), "roles", class = "sdm_invalid")
  expect_error(sdm_add_area(item, "mask"), "one sdm_area\\(\\) object or a list of them")
  expect_error(sdm_add_review(item, list(reviewer = list(name = "Josiah Carberry"))), "date", class = "sdm_invalid")
  expect_error(sdm_add_review(item, list(reviewer = list(name = "reviewer@example.org"), date = "2026-11-20")), class = "sdm_contact_detail")
  expect_error(sdm_add_review(item, list(reviewer = list(name = "Josiah Carberry"), date = "2026-11-20", rating = 9)), "rating", class = "sdm_invalid")
  # nothing was added by a refused call
  expect_null(item$properties[["sdm:reviews"]])
})

test_that("sdm_add_area and sdm_add_review refuse a document the field cannot go in", {
  review <- sdm_review("Josiah Carberry", "2026-11-20")
  fx     <- sdm_conformance()
  old    <- sdm_read(fx$file[fx$path == "valid/item-v1.0.0.json"])
  # the fields came with 1.1.0, and the identifier is not changed for the caller
  expect_error(sdm_add_review(old, review), "sdm:reviews is not a field of version 1.0.0", class = "sdm_invalid")
  expect_error(sdm_add_area(old, sdm_area("mask")), "sdm:areas is not a field of version 1.0.0", class = "sdm_invalid")
  bare <- fx_item()
  bare$stac_extensions <- list()
  expect_error(sdm_add_review(bare, review), "does not name the SDM extension", class = "sdm_invalid")
  expect_error(sdm_add_review(sdm_catalog("c", "d"), review), "Item or Collection")
  expect_error(sdm_add_review("item.json", review), "Item or Collection")
  broken <- fx_item()
  broken$properties[["sdm:reviews"]] <- review
  expect_error(sdm_add_review(broken, review), "is not an array")
})

test_that("a Collection takes an area at its top level", {
  coll <- sdm_collection("example", "Example surfaces", props = fx_props())
  out  <- sdm_add_area(coll, sdm_area("mask", scheme = "eez", href = "https://example.org/eez.parquet"))
  expect_equal(out[["sdm:areas"]][[1]]$scheme, "eez")
  expect_null(out$properties)
  expect_true(sdm_validate(out)$ok)
})

test_that("a Collection spans its Items, links them and summarises their fields", {
  coll <- sdm_collection("example", "Example surfaces", list(item_a, item_b), title = "Example", keywords = "sdm")
  expect_equal(coll$type, "Collection")
  expect_equal(coll$extent$spatial$bbox[[1]], c(-71, 20, -50, 45))
  expect_equal(coll$extent$temporal$interval[[1]], list("2019-01-01T00:00:00Z", "2020-06-01T00:00:00Z"))
  links <- Filter(function(l) l$rel == "item", coll$links)
  expect_equal(vapply(links, `[[`, "", "href"), c("./items/example-gadus_morhua.json", "./items/example-other.json"))
  expect_equal(coll$summaries[["sdm:method"]], list("density_surface_model", "gam"))
  expect_equal(coll$summaries[["sdm:temporal_interval"]], list("seasonal", "static"))
  expect_equal(vapply(coll$summaries[["sdm:taxon"]], `[[`, "", "scientific_name"), c("Gadus morhua", "Stenella frontalis"))
  expect_match(sdm_to_json(coll, pretty = FALSE), '"keywords":["sdm"]', fixed = TRUE)
  expect_true(sdm_validate(coll)$ok)
})

test_that("a Collection takes a block of its own, and needs items or a block", {
  coll <- sdm_collection("example", "d", props = sdm_props("suitability", "env_envelope", "AquaMaps"))
  expect_equal(coll[["sdm:method"]], "env_envelope")
  expect_equal(coll$extent$spatial$bbox[[1]], c(-180, -90, 180, 90))
  expect_equal(coll$extent$temporal$interval[[1]], list(NULL, NULL))
  expect_match(sdm_to_json(coll, pretty = FALSE), '"interval":[[null,null]]', fixed = TRUE)
  expect_true(sdm_validate(coll)$ok)
  expect_error(sdm_collection("example", "d"), "no sdm: field")
})

test_that("merging an Item is idempotent and widens the extent and the summaries", {
  coll <- sdm_collection("example", "d", list(item_a))
  c1   <- sdm_collection_merge(coll, item_a)
  n    <- function(c) sum(vapply(c$links, function(l) l$rel == "item", logical(1)))
  expect_equal(n(c1), 1)
  expect_equal(c1, coll)
  c2 <- sdm_collection_merge(c1, item_b)
  expect_equal(n(c2), 2)
  expect_equal(c2$extent$spatial$bbox[[1]], c(-71, 20, -50, 45))
  expect_equal(c2$extent$temporal$interval[[1]][[2]], "2020-06-01T00:00:00Z")
  expect_equal(c2$summaries[["sdm:response_type"]], list("density", "probability"))
  expect_length(c2$summaries[["sdm:taxon"]], 2)
  expect_equal(sdm_collection_merge(c2, item_b), c2)
  # a collection read from disk merges the same way
  f <- tempfile(fileext = ".json")
  sdm_write(coll, f)
  c3 <- sdm_collection_merge(sdm_read(f), item_b)
  expect_equal(unlist(c3$extent$spatial$bbox[[1]]), c(-71, 20, -50, 45))
  expect_true(sdm_validate(c3)$ok)
})

test_that("a Catalog links its children", {
  cat <- sdm_catalog("node", "A node", children = list(sdm_collection("example", "d", list(item_a)), "other"))
  expect_equal(cat$type, "Catalog")
  expect_equal(vapply(cat$links, `[[`, "", "href"), c("./catalog.json", "./example/collection.json", "./other/collection.json"))
  expect_equal(sdm_validate(cat)$kind, "catalog")
})

# index ----
test_that("the item index has one row per Item and restores the Items exactly", {
  skip_if_not_installed("arrow")
  f   <- sdm_item_index(list(item_a, item_b), tempfile(fileext = ".parquet"))
  tbl <- arrow::read_parquet(f, as_data_frame = FALSE)
  expect_equal(tbl$num_rows, 2)
  df <- as.data.frame(tbl)
  expect_equal(df$id, c("example-gadus_morhua", "example-other"))
  expect_equal(df[["sdm:method"]], c("gam", "density_surface_model"))
  expect_equal(df[["sdm:taxon"]], c("Gadus morhua", "Stenella frontalis"))
  expect_s3_class(df$datetime, "POSIXct")
  expect_equal(format(df$datetime[2], "%Y-%m-%d", tz = "UTC"), "2020-06-01")
  expect_equal(df$bbox$xmin, c(-71, -60))
  expect_match(tbl$schema$GetFieldByName("stac_extensions")$type$ToString(), "^list<.*string>$")
  expect_equal(tbl$schema$GetFieldByName("geometry")$type$ToString(), "binary")
  geo <- jsonlite::fromJSON(tbl$metadata$geo)
  expect_equal(geo$primary_column, "geometry")
  expect_equal(geo$columns$geometry$bbox, c(-71, 20, -50, 45))
  back <- sdm_read_index(f)
  expect_equal(back, lapply(list(item_a, item_b), function(i) jsonlite::fromJSON(sdm_to_json(i), simplifyVector = FALSE)))
  expect_true(all(vapply(back, function(i) sdm_validate(i)$ok, logical(1))))
})

test_that("the geometry of the index is the WKB of the Item geometry", {
  skip_if_not_installed("sf")
  wkb <- stacsdm4r:::geometry_wkb(item_a$geometry)
  g   <- sf::st_as_sfc(structure(list(wkb), class = "WKB"), crs = 4326)
  expect_equal(as.numeric(sf::st_bbox(g)), c(-71, 40, -65, 45))
  expect_equal(as.character(sf::st_geometry_type(g)), "POLYGON")
  pt <- stacsdm4r:::geometry_wkb(list(type = "Point", coordinates = list(-70, 42)))
  expect_equal(sf::st_coordinates(sf::st_as_sfc(structure(list(pt), class = "WKB")))[1, ], c(X = -70, Y = 42))
  expect_null(stacsdm4r:::geometry_wkb(NULL))
})

# static catalog ----
test_that("a static catalog is laid out with relative links, copied assets and an item index", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  dir <- fx_dir()
  cat_dir <- fx_catalog(dir)
  expect_setequal(list.files(cat_dir, recursive = TRUE),
                  c("catalog.json", "example/collection.json", "example/items.parquet",
                    "example/items/example-gadus_morhua.json", "example/items/gadus_morhua.tif"))
  item <- sdm_read(file.path(cat_dir, "example/items/example-gadus_morhua.json"))
  expect_equal(item$assets$data$href, "./gadus_morhua.tif")
  expect_equal(item$collection, "example")
  rels <- vapply(item$links, `[[`, "", "rel")
  expect_equal(rels, c("root", "parent", "collection"))
  expect_equal(item$links[[1]]$href, "../../catalog.json")
  coll <- sdm_read(file.path(cat_dir, "example/collection.json"))
  expect_equal(coll$assets$items$roles, list("collection-mirror"))
  expect_equal(coll$assets$items$type, "application/vnd.apache.parquet")
  expect_equal(coll$assets$items$href, "./items.parquet")
  expect_equal(coll$assets$items[["file:checksum"]], sdm_checksum(file.path(cat_dir, "example/items.parquet")))
  root <- sdm_read(file.path(cat_dir, "catalog.json"))
  expect_equal(sum(vapply(root$links, function(l) l$rel == "child", logical(1))), 1)
  expect_equal(sdm_read_index(file.path(cat_dir, "example/items.parquet"))[[1]]$id, "example-gadus_morhua")
  expect_true(sdm_validate(cat_dir)$ok)
})

test_that("writing again adds an Item and keeps the catalog's single child link", {
  skip_if_not_installed("arrow")
  dir  <- fx_dir()
  coll <- sdm_collection("example", "d", list(item_a))
  sdm_write_catalog(dir, coll, list(item_a), catalog = sdm_catalog("node", "A node", title = "Node"))
  sdm_write_catalog(dir, sdm_read(file.path(dir, "example/collection.json")), list(item_b))
  root <- sdm_read(file.path(dir, "catalog.json"))
  expect_equal(root$id, "node")
  expect_equal(sum(vapply(root$links, function(l) l$rel == "child", logical(1))), 1)
  coll2 <- sdm_read(file.path(dir, "example/collection.json"))
  expect_equal(sum(vapply(coll2$links, function(l) l$rel == "item", logical(1))), 2)
  expect_length(sdm_read_index(file.path(dir, "example/items.parquet")), 2)
  # a remote href is left alone
  expect_equal(sdm_read(file.path(dir, "example/items/example-other.json"))$assets$data$href, "https://example.org/sdm/gadus_morhua.tif")
})
