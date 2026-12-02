rules <- function(v) v$advice$rule
asset <- function(...) sdm_asset("https://example.org/sdm/a.tif", ...)

# result ----
test_that("the result has ok, level, kind, schema, errors and advice", {
  v <- sdm_validate(fx_item())
  expect_s3_class(v, "sdm_validation")
  expect_true(v$ok)
  expect_equal(v$level, "valid")
  expect_equal(v$kind, "item")
  expect_equal(v$schema, "sdm-1.1.0")
  expect_named(v$errors, c("pointer", "message", "rule", "hint"))
  expect_named(v$advice, c("pointer", "message", "rule", "hint"))
  expect_equal(nrow(v$errors), 0)
  bad <- fx_item()
  bad$properties[["sdm:response_type"]] <- "abundance"
  bad$properties[["sdm:colour"]] <- "blue"
  v <- sdm_validate(bad)
  expect_false(v$ok)
  expect_equal(v$level, "invalid")
  expect_setequal(v$errors$pointer, c("/properties/sdm:response_type", "/properties/sdm:colour"))
  expect_setequal(v$errors$rule, c("schema:enum", "schema:additionalProperties"))
  shown <- paste(cli::cli_fmt(print(v)), collapse = " ")
  expect_match(shown, "2 errors", fixed = TRUE)
  expect_match(shown, "/properties/sdm:colour", fixed = TRUE)
  expect_equal(nrow(sdm_validate(fx_item(), advice = FALSE)$advice), 0)
})

test_that("input is a list, a JSON string, a path or a FeatureCollection; other input is refused", {
  item <- fx_item()
  f <- tempfile(fileext = ".json")
  sdm_write(item, f)
  expect_true(sdm_validate(f)$ok)
  expect_true(sdm_validate(sdm_to_json(item))$ok)
  bad <- item
  bad$properties[["sdm:method"]] <- NULL
  fc <- list(type = "FeatureCollection", features = list(item, bad))
  v  <- sdm_validate(fc)
  expect_equal(v$kind, "item_collection")
  expect_false(v$ok)
  expect_equal(v$errors$pointer, "/features/1/properties/sdm:method")
  expect_error(sdm_validate(42), "list, a JSON string, a path or a URL")
  expect_error(sdm_validate("[1, 2]"), "not a JSON object")
  expect_error(sdm_validate(file.path(tempdir(), "absent.json")), "not found")
})

test_that("the schema follows the identifier in stac_extensions, or the argument", {
  old <- fx_item(sdm_version = "1.0.0", props = sdm_props("suitability", "gam", "x", version = "1.0.0"))
  v   <- sdm_validate(old)
  expect_equal(v$schema, "sdm-1.0.0")
  expect_true("identifier-1.0.0" %in% rules(v))
  # a 1.1.0 response type is an error for a document that names 1.0.0, and passes under 1.1.0
  old$properties[["sdm:response_type"]] <- "richness"
  expect_equal(sdm_validate(old)$errors$pointer, "/properties/sdm:response_type")
  # judged by 1.1.0 the value is fine, and the identifier of 1.1.0 is what is missing
  expect_equal(sdm_validate(old, schema = "sdm-1.1.0")$errors$pointer, "/stac_extensions")
  old$stac_extensions <- list(sdm_extension())
  expect_true(sdm_validate(old)$ok)
  cat <- sdm_validate(sdm_catalog("node", "A node"))
  expect_true(cat$ok)
  expect_equal(rules(cat), "catalog-no-fields")
})

# advice: one fixture per rule ----
test_that("advice: evaluation metrics say their partition and include held-out data", {
  it <- function(...) fx_item(props = fx_props(evaluation = sdm_evaluation(...)))
  expect_true("metric-partition" %in% rules(sdm_validate(it(sdm_metric("auc", 0.9)))))
  train <- sdm_validate(it(sdm_metric("auc", 0.9, "train")))
  expect_true("metric-held-out" %in% rules(train))
  expect_false("metric-partition" %in% rules(train))
  expect_equal(train$advice$pointer[train$advice$rule == "metric-held-out"], "/properties/sdm:evaluation/metrics")
  ok <- rules(sdm_validate(it(sdm_metric("auc", 0.9, "train"), sdm_metric("auc", 0.8, "cv"))))
  expect_false(any(c("metric-partition", "metric-held-out") %in% ok))
})

test_that("advice: predictors point at assets that exist and have diagnostics", {
  bare <- sdm_validate(fx_item(props = fx_props(predictors = list(sdm_predictor("depth", asset = "bathymetry"), "sst"))))
  expect_true(all(c("predictor-asset", "diagnostic-response-curve", "diagnostic-variable-importance", "diagnostic-evaluation-curve") %in% rules(bare)))
  expect_match(bare$advice$message[bare$advice$rule == "diagnostic-response-curve"], "depth, sst")
  full <- fx_item(
    props  = fx_props(predictors = list(sdm_predictor("depth", importance = 0.6), sdm_predictor("sst", importance = 0.4))),
    assets = list(data = asset(), c1 = asset(roles = "diagnostic", diagnostic = "response_curve", predictor = "depth"),
                  c2 = asset(roles = "diagnostic", diagnostic = "response_curve", predictor = "sst"),
                  roc = asset(roles = "diagnostic", diagnostic = "roc")))
  expect_false(any(grepl("^diagnostic-|^predictor-", rules(sdm_validate(full)))))
  # a remote bundle cannot be opened, so it is taken to hold the diagnostics
  remote <- fx_item(props = fx_props(predictors = "depth"),
                    assets = list(data = asset(), diagnostics = sdm_asset("https://example.org/d.json", roles = "diagnostic", diagnostic = "bundle")))
  expect_false(any(grepl("^diagnostic-", rules(sdm_validate(remote)))))
})

test_that("advice: a local bundle is opened to see which predictors it covers", {
  dir <- fx_dir()
  b <- sdm_diagnostics(list(sdm_response_curve("depth", 1:2, c(0.1, 0.2))), path = file.path(dir, "diagnostics.json"))
  item <- sdm_add_diagnostic(fx_item(props = fx_props(predictors = c("depth", "sst"))), b, href = "./diagnostics.json")
  f <- file.path(dir, "item.json")
  sdm_write(item, f)
  v <- sdm_validate(f)
  expect_match(v$advice$message[v$advice$rule == "diagnostic-response-curve"], "predictor: sst$")
  expect_true(all(c("diagnostic-variable-importance", "diagnostic-evaluation-curve") %in% rules(v)))
})

test_that("advice: duplicate predictor names", {
  item <- fx_item()
  item$properties[["sdm:predictors"]] <- list("depth", list(name = "depth"))
  v <- sdm_validate(item)
  expect_true(v$ok)
  expect_true("predictor-unique" %in% rules(v))
})

test_that("advice: uncertainty assets name their statistic, their data asset and their level", {
  one <- fx_item(assets = list(data = asset(), se = asset(roles = "uncertainty")))
  expect_true("uncertainty-type" %in% rules(sdm_validate(one)))
  expect_false("uncertainty-of" %in% rules(sdm_validate(one)))
  two <- fx_item(assets = list(mean = asset(), median = asset(), se = asset(roles = "uncertainty", uncertainty_type = "se")))
  expect_true("uncertainty-of" %in% rules(sdm_validate(two)))
  wrong <- fx_item(assets = list(data = asset(), se = asset(roles = "uncertainty", uncertainty_type = "se", of = "mean")))
  expect_true("of-unknown" %in% rules(sdm_validate(wrong)))
  ci <- function(title) fx_item(assets = list(data = asset(), lo = asset(roles = "uncertainty", uncertainty_type = "ci_lower", of = "data", title = title)))
  expect_true("uncertainty-level" %in% rules(sdm_validate(ci("Lower bound"))))
  expect_false("uncertainty-level" %in% rules(sdm_validate(ci("Lower bound of the 95% interval"))))
  ok <- fx_item(assets = list(data = asset(), se = asset(roles = "uncertainty", uncertainty_type = "se", of = "data")))
  expect_false(any(grepl("^uncertainty|^of-", rules(sdm_validate(ok)))))
})

test_that("advice: diagnostic, predictor and report assets say what they are", {
  item <- fx_item(props = fx_props(predictors = "depth"), assets = list(
    data = asset(), fig = asset(roles = "diagnostic"), curve = asset(roles = "diagnostic", diagnostic = "response_curve"),
    env = asset(roles = "predictor"), other = asset(roles = "predictor", predictor = "salinity"), odmap = asset(roles = "report")))
  v <- sdm_validate(item)
  expect_true(all(c("diagnostic-kind", "response-curve-predictor", "predictor-asset-name", "predictor-unknown", "report-standard") %in% rules(v)))
  at <- function(rule) v$advice$pointer[v$advice$rule == rule]
  expect_equal(at("diagnostic-kind"), "/assets/fig")
  expect_equal(at("response-curve-predictor"), "/assets/curve")
  expect_equal(at("predictor-asset-name"), "/assets/env")
  expect_equal(at("predictor-unknown"), "/assets/other/sdm:predictor")
  expect_equal(at("report-standard"), "/assets/odmap")
  expect_false("report-missing" %in% rules(v))
})

test_that("advice: spatial keys and the deprecated sdm:h3_resolution", {
  key <- function(...) fx_item(assets = list(data = sdm_asset("https://example.org/cells.parquet", spatial_key = list(column = "id", ...))))
  expect_true("spatial-key-scheme" %in% rules(sdm_validate(key())))
  expect_true("spatial-key-resolution" %in% rules(sdm_validate(key(scheme = "h3"))))
  expect_true("spatial-key-href" %in% rules(sdm_validate(key(scheme = "places"))))
  expect_false(any(grepl("^spatial-key", rules(sdm_validate(key(scheme = "h3", resolution = 5L))))))
  old <- fx_item(assets = list(data = sdm_asset("https://example.org/cells.parquet", h3_resolution = 5L)))
  v   <- sdm_validate(old)
  expect_true(v$ok)
  expect_match(v$advice$hint[v$advice$rule == "h3-resolution-deprecated"], "resolution: 5")
  expect_true("h3-resolution-deprecated" %in% rules(sdm_validate(fx_item(props = fx_props(h3_resolution = 5L)))))
})

test_that("advice: taxa, reports, version and checksum", {
  v <- sdm_validate(fx_item(props = sdm_props("probability", "gam", "x")))
  expect_true(all(c("taxon-missing", "report-missing", "version-missing", "checksum-missing", "odmap-coverage") %in% rules(v)))
  rich <- fx_item(props = sdm_props("richness", "derived_merge", "x", taxa = c("A a", "B b"), aggregation = sdm_aggregation("sum", n_taxa = 3)))
  expect_true("taxa-count" %in% rules(sdm_validate(rich)))
  expect_false("taxon-missing" %in% rules(sdm_validate(rich)))
  done <- fx_item(version = "1", links = list(sdm_link("describedby", "https://example.org/rmms.json")),
                  assets = list(data = asset(`file:checksum` = paste0("1220", strrep("0", 64)))))
  expect_false(any(c("taxon-missing", "report-missing", "version-missing", "checksum-missing") %in% rules(sdm_validate(done))))
  # a collection is not asked for what belongs on items
  coll <- sdm_collection("example", "d", list(fx_item()))
  expect_false(any(c("report-missing", "version-missing", "taxon-missing", "odmap-coverage") %in% rules(sdm_validate(coll))))
})

test_that("advice: a bundle names its schema and the partition of its curves", {
  hand <- list(evaluation = list(roc = list(fpr = I(c(0, 1)), tpr = I(c(0, 1)))))
  v <- sdm_validate(hand, schema = "diagnostics-1.1.0")
  expect_true(v$ok)
  expect_setequal(rules(v), c("curve-partition", "bundle-schema"))
  ok <- sdm_diagnostics(evaluation = list(roc = sdm_roc(c(1, 0), c(0.9, 0.1), "test")))
  expect_equal(nrow(sdm_validate(unclass(ok))$advice), 0)
})

# conformant: local files ----
test_that("conformant: level valid does not look at assets; a document in memory cannot resolve relative hrefs", {
  item <- fx_item(assets = list(data = sdm_asset("./gadus.tif")))
  expect_true(sdm_validate(item)$ok)
  v <- sdm_validate(item, level = "conformant")
  expect_false(v$ok)
  expect_equal(v$level, "valid")
  expect_equal(v$errors$rule, "asset-unresolved")
  expect_equal(v$errors$pointer, "/assets/data/href")
})

test_that("conformant: a catalog of local files passes, and says range requests were not probed", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  v <- sdm_validate(cat_dir, level = "conformant", rashid = "never")
  expect_true(v$ok)
  expect_equal(v$level, "conformant")
  expect_equal(v$kind, "directory")
  expect_setequal(v$files, c("catalog.json", "example/collection.json", "example/items/example-gadus_morhua.json"))
  expect_true("http-not-probed" %in% rules(v))
  expect_named(v$advice, c("pointer", "message", "rule", "hint", "file"))
  expect_true(any(grepl("catalog directory: conformant", cli::cli_fmt(print(v)), fixed = TRUE)))
  # the same catalog at level valid reaches valid, not conformant
  expect_equal(sdm_validate(cat_dir)$level, "valid")
})

test_that("conformant: a missing file, a wrong size and a wrong checksum are errors with pointers", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  path <- file.path(cat_dir, "example/items/example-gadus_morhua.json")
  item <- sdm_read(path)
  bad  <- item
  bad$assets$data[["file:size"]]     <- item$assets$data[["file:size"]] + 1
  bad$assets$data[["file:checksum"]] <- paste0("1220", strrep("ab", 32))
  sdm_write(bad, path)
  v <- sdm_validate(path, level = "conformant")
  expect_equal(v$level, "valid")
  expect_setequal(v$errors$rule, c("file-size", "file-checksum"))
  expect_setequal(v$errors$pointer, c("/assets/data/file:size", "/assets/data/file:checksum"))
  # checksum = FALSE skips reading the bytes
  expect_equal(sdm_validate(path, level = "conformant", checksum = FALSE)$errors$rule, "file-size")
  # in a directory the finding names its file
  d <- sdm_validate(cat_dir, level = "conformant", rashid = "never")
  expect_equal(unique(d$errors$file), "example/items/example-gadus_morhua.json")
  expect_equal(d$level, "valid")
  sdm_write(item, path)
  unlink(file.path(cat_dir, "example/items/gadus_morhua.tif"))
  v <- sdm_validate(path, level = "conformant")
  expect_equal(v$errors$rule, "asset-missing")
  expect_equal(v$errors$pointer, "/assets/data/href")
})

test_that("conformant: a striped GeoTIFF declared cloud-optimized is refused", {
  skip_if_not_installed("terra")
  dir <- fx_dir()
  big <- terra::rast(nrows = 600, ncols = 800, xmin = -71, xmax = -65, ymin = 40, ymax = 45, crs = "EPSG:4326", vals = 1:480000)
  terra::writeRaster(big, file.path(dir, "striped.tif"), gdal = "TILED=NO")
  item <- fx_item(assets = list(data = sdm_asset("./striped.tif", type = "image/tiff; application=geotiff; profile=cloud-optimized")))
  f <- file.path(dir, "item.json")
  sdm_write(item, f)
  v <- sdm_validate(f, level = "conformant")
  expect_equal(v$errors$rule, "layout-cog")
  expect_equal(v$errors$pointer, "/assets/data")
  expect_match(v$errors$hint, "sdm_cog")
  writeLines("not a tiff", file.path(dir, "striped.tif"))
  expect_equal(sdm_validate(f, level = "conformant")$errors$rule, "layout-cog")
})

test_that("conformant: Parquet magic, footer, GeoParquet metadata and the key column", {
  skip_if_not_installed("arrow")
  dir  <- fx_dir()
  item <- function(href, ...) {
    f <- file.path(dir, "item.json")
    sdm_write(fx_item(assets = list(data = sdm_asset(href, type = "application/vnd.apache.parquet", ...))), f)
    f
  }
  writeLines("a,b\n1,2", file.path(dir, "text.parquet"))
  v <- sdm_validate(item("./text.parquet"), level = "conformant")
  expect_equal(v$errors$rule, "layout-parquet")
  expect_match(v$errors$message, "wrong magic bytes at the start")
  good <- sdm_keyed_table(data.frame(h3 = c("a", "b"), value = 1:2), "h3", "h3", 5, path = file.path(dir, "cells.parquet"))
  bytes <- readBin(good$path, "raw", file.size(good$path))
  writeBin(bytes[seq_len(length(bytes) - 6)], file.path(dir, "cut.parquet"))
  expect_match(sdm_validate(item("./cut.parquet"), level = "conformant")$errors$message, "no footer magic")
  expect_true(sdm_validate(item("./cells.parquet", spatial_key = good$spatial_key), level = "conformant")$ok)
  v <- sdm_validate(item("./cells.parquet", spatial_key = sdm_spatial_key("cell_id", "h3", 5)), level = "conformant")
  expect_match(v$errors$message, "names the column 'cell_id'")
  v <- sdm_validate(item("./cells.parquet", "table:primary_geometry" = "geometry"), level = "conformant")
  expect_match(v$errors$message, "no GeoParquet 'geo' metadata")
})

test_that("conformant: PMTiles magic and version", {
  dir <- fx_dir()
  f <- file.path(dir, "item.json")
  sdm_write(fx_item(assets = list(data = asset(), tiles = sdm_asset("./range.pmtiles", roles = "visual"))), f)
  writeBin(c(charToRaw("PMTiles"), as.raw(3), raw(120)), file.path(dir, "range.pmtiles"))
  withr::local_options(stacsdm4r.probe = FALSE)
  local_mocked_bindings(probe_range = function(url, ...) list(ok = TRUE, status = 206L, size = NA_real_, head = c(as.raw(c(0x49, 0x49, 0x2a, 0x00)), charToRaw("GDAL_STRUCTURAL_METADATA_SIZE=000140 bytes\nLAYOUT=IFDS_BEFORE_DATA\n"))))
  expect_true(sdm_validate(f, level = "conformant")$ok)
  writeBin(c(charToRaw("PMTiles"), as.raw(2), raw(120)), file.path(dir, "range.pmtiles"))
  expect_match(sdm_validate(f, level = "conformant")$errors$message, "PMTiles version 2")
  writeBin(charToRaw("something else"), file.path(dir, "range.pmtiles"))
  v <- sdm_validate(f, level = "conformant")
  expect_equal(v$errors$rule, "layout-pmtiles")
  expect_equal(v$errors$pointer, "/assets/tiles")
})

# conformant: remote files, with mocked range requests ----
range_of <- function(req) httr2::req_get_headers(req)$Range
cog_head <- c(as.raw(c(0x49, 0x49, 0x2a, 0x00)), raw(12), charToRaw("GDAL_STRUCTURAL_METADATA_SIZE=000140 bytes\nLAYOUT=IFDS_BEFORE_DATA\nBLOCK_ORDER=ROW_MAJOR\n"))
partial  <- function(body, total) httr2::response(206L, headers = list(`Content-Range` = sprintf("bytes 0-%d/%d", length(body) - 1, total)), body = body)

test_that("conformant: a server that answers 206 with a cloud-optimized header passes", {
  seen <- character()
  httr2::local_mocked_responses(function(req) {
    seen <<- c(seen, range_of(req) %||% "none")
    partial(cog_head, 5000)
  })
  v <- sdm_validate(fx_item(), level = "conformant")
  expect_true(v$ok)
  expect_equal(v$level, "conformant")
  expect_equal(seen, "bytes=0-1023")
  expect_false("http-not-probed" %in% rules(v))
})

test_that("conformant: a server that ignores Range, or has no such file, is an error", {
  httr2::local_mocked_responses(function(req) httr2::response(200L, body = cog_head))
  v <- sdm_validate(fx_item(), level = "conformant")
  expect_equal(v$level, "valid")
  expect_equal(v$errors$rule, "http-range")
  expect_equal(v$errors$pointer, "/assets/data/href")
  expect_match(v$errors$message, "ignored the Range header (HTTP 200 instead of 206)", fixed = TRUE)
  expect_match(v$errors$hint, "206 Partial Content")
  httr2::local_mocked_responses(function(req) httr2::response(404L))
  expect_match(sdm_validate(fx_item(), level = "conformant")$errors$message, "HTTP 404")
  httr2::local_mocked_responses(function(req) stop("could not resolve host"))
  expect_match(sdm_validate(fx_item(), level = "conformant")$errors$message, "not reachable")
})

test_that("conformant: remote bytes that are not a TIFF are an error; an unconfirmed layout is advice", {
  httr2::local_mocked_responses(function(req) partial(charToRaw("<html>not found</html>"), 22))
  v <- sdm_validate(fx_item(), level = "conformant")
  expect_equal(v$errors$rule, "layout-cog")
  expect_match(v$errors$message, "not a TIFF")
  # a tiff without gdal's layout marker: remote gdal is switched off in the tests, so it is advice
  httr2::local_mocked_responses(function(req) partial(c(as.raw(c(0x49, 0x49, 0x2a, 0x00)), raw(100)), 5000))
  v <- sdm_validate(fx_item(), level = "conformant")
  expect_true(v$ok)
  expect_true("layout-cog" %in% rules(v))
})

test_that("conformant: remote Parquet is checked by its first and last bytes", {
  item <- fx_item(assets = list(data = sdm_asset("https://example.org/sdm/cells.parquet", spatial_key = sdm_spatial_key("h3", "h3", 5))))
  footer <- function(len) c(as.raw(c(len, 0, 0, 0)), charToRaw("PAR1"))
  serve  <- function(tail) function(req) {
    if (identical(range_of(req), "bytes=-8")) return(if (is.null(tail)) httr2::response(200L) else httr2::response(206L, body = tail))
    partial(c(charToRaw("PAR1"), raw(100)), 4000)
  }
  httr2::local_mocked_responses(serve(footer(120)))
  expect_equal(sdm_validate(item, level = "conformant")$level, "conformant")
  httr2::local_mocked_responses(serve(c(raw(4), charToRaw("XXXX"))))
  expect_match(sdm_validate(item, level = "conformant")$errors$message, "no footer magic")
  httr2::local_mocked_responses(serve(NULL))
  expect_match(sdm_validate(item, level = "conformant")$errors$message, "suffix range request")
  httr2::local_mocked_responses(function(req) partial(charToRaw("not parquet at all"), 18))
  expect_match(sdm_validate(item, level = "conformant")$errors$message, "wrong magic bytes")
})

test_that("conformant: size and checksum of a remote file are verified, within max_bytes", {
  body <- cog_head
  f <- tempfile()
  writeBin(body, f)
  sum_ok <- sdm_checksum(f)
  serve <- function(req) if (is.null(range_of(req))) httr2::response(200L, body = body) else partial(body, length(body))
  item  <- function(size, sum) fx_item(assets = list(data = asset(`file:size` = size, `file:checksum` = sum)))
  httr2::local_mocked_responses(serve)
  expect_equal(sdm_validate(item(length(body), sum_ok), level = "conformant")$level, "conformant")
  v <- sdm_validate(item(length(body) + 5, paste0("1220", strrep("0", 64))), level = "conformant")
  expect_setequal(v$errors$rule, c("file-size", "file-checksum"))
  # too large to download: said, not failed
  v <- sdm_validate(item(length(body), paste0("1220", strrep("0", 64))), level = "conformant", max_bytes = 10)
  expect_true(v$ok)
  expect_true("checksum-not-verified" %in% rules(v))
  # checksum = FALSE never downloads
  n <- 0
  httr2::local_mocked_responses(function(req) {
    n <<- n + 1
    serve(req)
  })
  sdm_validate(item(length(body), sum_ok), level = "conformant", checksum = FALSE)
  expect_equal(n, 1)
})

test_that("conformant: base_url probes the address local files will be served from", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  seen <- character()
  httr2::local_mocked_responses(function(req) {
    seen <<- c(seen, req$url)
    partial(cog_head, 5000)
  })
  v <- sdm_validate(cat_dir, level = "conformant", base_url = "https://example.org/stac", rashid = "never")
  expect_equal(v$level, "conformant")
  expect_setequal(seen, c("https://example.org/stac/example/items/gadus_morhua.tif", "https://example.org/stac/example/items.parquet"))
  expect_false("http-not-probed" %in% rules(v))
  httr2::local_mocked_responses(function(req) httr2::response(200L))
  v <- sdm_validate(cat_dir, level = "conformant", base_url = "https://example.org/stac", rashid = "never")
  expect_equal(v$level, "valid")
  expect_true(all(v$errors$rule == "http-range"))
})

# rashid ----
test_that("rashid findings are mapped: rule id, pointer and hint kept, Portolan-only rules dropped", {
  report <- list(passed = FALSE, findings = list(
    list(rule_id = "PTL-FIL-001", severity = "error", message = "directory is missing required file AGENTS.md", path = "catalog.json"),
    list(rule_id = "PTL-TTL-001", severity = "error", message = "missing or empty 'title'", path = "catalog.json", json_pointer = "/title"),
    list(rule_id = "PTL-DAT-001", severity = "error", message = "asset 'data' checksum mismatch", path = "example/items/a.json",
         json_pointer = "/assets/data/file:checksum", fix_hint = "recompute the multihash", expected = "1220aa", actual = "1220bb"),
    list(rule_id = "PTL-DAT-010", severity = "error", message = "band(s) [1] lack the embedded valid-percent statistic", path = "example/items/a.json", json_pointer = "/assets/data"),
    list(rule_id = "PTL-LIV-003", severity = "warning", message = "no Access-Control-Allow-Origin", path = "example/items/a.json", json_pointer = "/assets/data/href"),
    list(rule_id = "PTL-STR-001", severity = "error", message = "'links' is a required property", path = "example/collection.json", json_pointer = "")))
  m <- stacsdm4r:::map_rashid(report)
  expect_named(m$errors, c("pointer", "message", "rule", "hint", "file"))
  expect_equal(m$errors$rule, c("PTL-DAT-001", "PTL-STR-001"))
  expect_equal(m$errors$pointer, c("/assets/data/file:checksum", ""))
  expect_equal(m$errors$hint, c("recompute the multihash", NA))
  expect_equal(m$errors$file, c("example/items/a.json", "example/collection.json"))
  expect_match(m$errors$message[1], "checksum mismatch (expected 1220aa; actual 1220bb)", fixed = TRUE)
  # findings of rashid that go beyond the level are advice
  expect_equal(m$advice$rule, c("PTL-DAT-010", "PTL-LIV-003"))
  expect_equal(nrow(stacsdm4r:::map_rashid(list(findings = list()))$errors), 0)
})

test_that("an unreadable rashid report is said, not failed", {
  fake <- file.path(fx_dir(), "rashid")
  writeLines(c("#!/bin/sh", "echo 'not json'"), fake)
  Sys.chmod(fake, "755")
  r <- stacsdm4r:::rashid_findings(tempdir(), exe = fake)
  expect_equal(nrow(r$errors), 0)
  expect_equal(r$advice$rule, "rashid-unreadable")
})

test_that("with rashid on the PATH a conformant catalog stays conformant, without Portolan's own rules", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  skip_if(!nzchar(Sys.which("rashid")), "rashid is not installed")
  cat_dir <- fx_catalog(fx_dir())
  v <- sdm_validate(cat_dir, level = "conformant")
  expect_equal(v$level, "conformant")
  from_rashid <- grepl("^PTL-", v$advice$rule)
  expect_true(all(grepl("^PTL-(STR|DAT|LIV)-", v$advice$rule[from_rashid])))
  # rashid sees a wrong checksum too, and its finding keeps its rule id
  path <- file.path(cat_dir, "example/items/example-gadus_morhua.json")
  item <- sdm_read(path)
  item$assets$data[["file:checksum"]] <- paste0("1220", strrep("ab", 32))
  sdm_write(item, path)
  v <- sdm_validate(cat_dir, level = "conformant")
  expect_equal(v$level, "valid")
  expect_true(all(c("file-checksum", "PTL-DAT-001") %in% v$errors$rule))
})
