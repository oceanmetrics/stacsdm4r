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
})

# the third verdict ----
test_that("a document that does not use the extension is not applicable: no verdict, no errors", {
  plain <- list(type = "Feature", stac_version = "1.1.0", id = "scene", geometry = NULL,
                properties = list(datetime = "2019-01-01T00:00:00Z", title = "Not an SDM surface"),
                links = list(), assets = list(data = list(href = "https://example.org/scene.tif", roles = "data")),
                stac_extensions = list("https://stac-extensions.github.io/projection/v2.0.0/schema.json"))
  v <- sdm_validate(plain)
  expect_identical(v$ok, NA)
  expect_false(v$applicable)
  expect_identical(v$level, "not_applicable")
  expect_true(is.na(v$schema))
  expect_equal(nrow(v$errors), 0)
  expect_equal(rules(v), "not-applicable")
  expect_equal(nrow(sdm_validate(plain, advice = FALSE)$advice), 0)
  # nothing is probed for such a document at the conformant level either
  expect_identical(sdm_validate(plain, level = "conformant")$level, "not_applicable")
  # a Collection without the extension (a version node of a catalog), and a Catalog
  node <- list(type = "Collection", stac_version = "1.0.0", id = "v7", description = "Version node", license = "CC-BY-4.0",
               extent = list(spatial = list(bbox = list(c(-180, -90, 180, 90))), temporal = list(interval = list(list(NULL, NULL)))),
               links = list())
  expect_false(sdm_validate(node)$applicable)
  cat <- sdm_validate(sdm_catalog("node", "A node"))
  expect_identical(cat$ok, NA)
  expect_false(cat$applicable)
  expect_equal(rules(cat), "catalog-no-fields")
  # every other result says it applies
  expect_true(sdm_validate(fx_item())$applicable)
  expect_match(paste(cli::cli_fmt(print(v)), collapse = " "), "not applicable")
})

test_that("an sdm: field anywhere without the identifier is still invalid at /stac_extensions", {
  plain <- list(type = "Feature", stac_version = "1.1.0", id = "scene", geometry = NULL,
                properties = list(datetime = "2019-01-01T00:00:00Z"), links = list(),
                assets = list(data = list(href = "https://example.org/scene.tif", roles = "data")))
  at <- list(
    properties = function(d) { d$properties[["sdm:method"]] <- "gam"; d },
    asset      = function(d) { d$assets$data[["sdm:uncertainty_type"]] <- "se"; d },
    nested     = function(d) { d$properties$custom <- list(inner = list(`sdm:taxon` = list(scientific_name = "Gadus morhua"))); d })
  for (where in names(at)) {
    v <- sdm_validate(at[[where]](plain))
    expect_true(v$applicable, info = where)
    expect_identical(v$ok, FALSE, info = where)
    expect_identical(v$errors$pointer, "/stac_extensions", info = where)
    expect_identical(v$errors$rule, "identifier", info = where)
  }
  # and so is an identifier of an unknown version on a document without fields
  plain$stac_extensions <- list("https://oceanmetrics.io/stac-sdm/v9.9.9/schema.json")
  expect_identical(sdm_validate(plain)$errors$pointer, "/stac_extensions")
  # an explicit schema judges any document
  plain$stac_extensions <- NULL
  v <- sdm_validate(plain, schema = "sdm-1.1.0")
  expect_true(v$applicable)
  expect_false(v$ok)
})

test_that("a directory that mixes SDM documents with others is judged by the SDM documents", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  sdm_write(list(type = "Collection", stac_version = "1.1.0", id = "other", description = "Not SDM", license = "CC0-1.0",
                 extent = list(spatial = list(bbox = list(c(-180, -90, 180, 90))), temporal = list(interval = list(list(NULL, NULL)))),
                 links = list()), file.path(cat_dir, "other", "collection.json"))
  v <- sdm_validate(cat_dir, level = "conformant", rashid = "never")
  expect_true(v$ok)
  expect_true(v$applicable)
  expect_equal(v$level, "conformant")
  expect_true("other/collection.json" %in% v$files)
  # nothing of the extension in it at all
  only <- fx_dir()
  sdm_write(sdm_catalog("node", "A node"), file.path(only, "catalog.json"))
  v <- sdm_validate(only)
  expect_identical(v$ok, NA)
  expect_false(v$applicable)
  expect_identical(v$level, "not_applicable")
})

# json text ----
test_that("a JSON string is validated as the text it is, not as R would write it again", {
  item <- fx_item(props = sdm_props("probability", "gam", "x", value_range = c(0, 1), predictors = "depth"))
  good <- sdm_to_json(item)
  expect_true(sdm_validate(good)$ok)
  expect_true(sdm_validate(jsonlite::toJSON(jsonlite::fromJSON(good, simplifyVector = FALSE), auto_unbox = TRUE))$ok)
  # an array the text has as a scalar: read into R and written again it would be an array
  bad <- sub('"sdm:predictors": \\[\\s*"depth"\\s*\\]', '"sdm:predictors": "depth"', good)
  expect_false(identical(bad, good))
  v <- sdm_validate(bad)
  expect_false(v$ok)
  expect_equal(v$errors$pointer, "/properties/sdm:predictors")
  # the same document as an r list is judged in the form sdm_to_json() writes: an array again
  expect_true(sdm_validate(jsonlite::fromJSON(bad, simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE))$ok)
  # the same text from a file gives the same verdict
  f <- file.path(fx_dir(), "bad.json")
  writeLines(bad, f)
  expect_equal(sdm_validate(f)$errors$pointer, "/properties/sdm:predictors")
})

test_that("regression: a long JSON string is never tried as a path", {
  item <- fx_item(description = strrep("A long description of the surface. ", 400))
  json <- sdm_to_json(item)
  expect_gt(nchar(json), 10000)
  expect_no_warning(v <- sdm_validate(json))
  expect_true(v$ok)
  expect_no_warning(sdm_validate(paste0("\n  ", json)))
  expect_no_warning(sdm_read(json))
  expect_true(stacsdm4r:::is_json_text(" {\"a\": 1}"))
  expect_true(stacsdm4r:::is_json_text(jsonlite::toJSON(list(a = 1))))
  expect_false(stacsdm4r:::is_json_text("catalog/collection.json"))
  expect_false(stacsdm4r:::is_json_text("https://example.org/item.json"))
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
  ok <- fx_item(assets = list(data = asset(), se = asset(roles = "uncertainty", uncertainty_type = "se", of = "data")))
  expect_false(any(grepl("^uncertainty|^of-", rules(sdm_validate(ok)))))
})

test_that("advice: an interval bound or a quantile states its level in sdm:uncertainty_level", {
  unc <- function(type, ...) fx_item(assets = list(data = asset(), u = asset(roles = "uncertainty", uncertainty_type = type, of = "data", ...)))
  for (type in c("ci_lower", "ci_upper", "quantile")) {
    v <- sdm_validate(unc(type, title = "Bound of the 95% interval"))
    expect_true(v$ok)
    expect_true("uncertainty-level" %in% rules(v), info = type)
    expect_equal(v$advice$pointer[v$advice$rule == "uncertainty-level"], "/assets/u")
    expect_false("uncertainty-level" %in% rules(sdm_validate(unc(type, uncertainty_level = 0.95))), info = type)
  }
  expect_match(sdm_validate(unc("quantile"))$advice$hint[1], "probability of the quantile", fixed = TRUE)
  # the level does not apply to the other types: advice, not an error
  for (type in c("se", "sd", "cv", "range")) {
    v <- sdm_validate(unc(type, uncertainty_level = 0.95))
    expect_true(v$ok, info = type)
    expect_true("uncertainty-level-not-applicable" %in% rules(v), info = type)
    expect_equal(v$advice$pointer[v$advice$rule == "uncertainty-level-not-applicable"], "/assets/u/sdm:uncertainty_level")
    expect_false(any(grepl("^uncertainty-level", rules(sdm_validate(unc(type))))), info = type)
  }
  # nor to an asset that names no type
  bare <- fx_item(assets = list(data = asset(uncertainty_level = 0.9)))
  expect_true(sdm_validate(bare)$ok)
  expect_true("uncertainty-level-not-applicable" %in% rules(sdm_validate(bare)))
})

test_that("advice: a table asset names the column that holds its value", {
  tab <- function(...) sdm_asset("https://example.org/sdm/cells.parquet", spatial_key = sdm_spatial_key("h3", "h3", 5), ...)
  cols <- list(list(name = "h3", type = "string"), list(name = "density", type = "double"))
  v <- sdm_validate(fx_item(assets = list(data = tab(`table:columns` = cols))))
  expect_true(v$ok)
  expect_true("value-column" %in% rules(v))
  expect_equal(v$advice$pointer[v$advice$rule == "value-column"], "/assets/data")
  expect_match(v$advice$hint[v$advice$rule == "value-column"], "one of h3, density", fixed = TRUE)
  expect_false(any(grepl("^value-column", rules(sdm_validate(fx_item(assets = list(data = tab(`table:columns` = cols, value_column = "density"))))))))
  # the name should be one of table:columns
  v <- sdm_validate(fx_item(assets = list(data = tab(`table:columns` = cols, value_column = "dens"))))
  expect_true(v$ok)
  expect_equal(v$advice$pointer[v$advice$rule == "value-column-unknown"], "/assets/data/sdm:value_column")
  # an uncertainty column of the same file is asked for too; a geoparquet without a spatial key as well
  pq <- sdm_asset("https://example.org/sdm/range.parquet", roles = "uncertainty", uncertainty_type = "se", of = "data")
  expect_equal(sum(rules(sdm_validate(fx_item(assets = list(data = tab(), se = pq)))) == "value-column"), 2)
  # not a raster, not a table with another role, and not a 1.0.0 document
  expect_false("value-column" %in% rules(sdm_validate(fx_item())))
  meta <- sdm_asset("https://example.org/sdm/taxa.parquet", roles = "taxa")
  expect_false("value-column" %in% rules(sdm_validate(fx_item(assets = list(data = asset(), taxa = meta)))))
  old <- fx_item(sdm_version = "1.0.0", props = sdm_props("suitability", "gam", "x", version = "1.0.0"),
                 assets = list(data = sdm_asset("https://example.org/sdm/range.parquet", version = "1.0.0")))
  expect_false("value-column" %in% rules(sdm_validate(old)))
  # the examples of the specification that use tables raise neither piece of advice
  for (ex in c("item-h3-zonal.json", "item-range-polygons.json")) {
    expect_false(any(grepl("^value-column|^uncertainty-level", rules(sdm_validate(sdm_example(ex))))), info = ex)
  }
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

test_that("advice: an area gives a geometry a client can fetch", {
  it <- function(...) fx_item(props = fx_props(areas = list(...)), assets = list(
    data = asset(), range = sdm_asset("https://example.org/sdm/range.parquet", roles = "area")))
  # nothing to fetch: no gazetteer with ids, no asset, no href
  v <- sdm_validate(it(sdm_area("mask", title = "Shelf", scheme = "buffer", description = "Within 50 km of a record.")))
  expect_true(v$ok)
  expect_equal(v$advice$pointer[v$advice$rule == "area-geometry"], "/properties/sdm:areas/0")
  expect_match(v$advice$message[v$advice$rule == "area-geometry"], "area 'Shelf' gives no geometry a client can fetch", fixed = TRUE)
  expect_match(v$advice$hint[v$advice$rule == "area-geometry"], "gazetteer with ids (preferred), or asset", fixed = TRUE)
  # half of the pair is not a geometry: ids without their gazetteer, a gazetteer without ids
  expect_true("area-geometry" %in% rules(sdm_validate(it(sdm_area("mask", ids = c(3, 11))))))
  expect_true("area-geometry" %in% rules(sdm_validate(it(sdm_area("mask", gazetteer = "https://example.org/places")))))
  # each of the three ways is enough
  for (a in list(sdm_area("mask", gazetteer = "https://example.org/places", ids = "fao:21"),
                 sdm_area("mask", asset = "range"),
                 sdm_area("background", href = "https://example.org/sdm/background.parquet"))) {
    expect_false("area-geometry" %in% rules(sdm_validate(it(a))))
  }
  # one piece of advice per area that lacks it, at its own pointer
  two <- sdm_validate(it(sdm_area("mask", asset = "range"), sdm_area("background"), sdm_area("mask", scheme = "eez")))
  expect_equal(two$advice$pointer[two$advice$rule == "area-geometry"], c("/properties/sdm:areas/1", "/properties/sdm:areas/2"))
  expect_match(two$advice$message[two$advice$rule == "area-geometry"][1], "area 'background'", fixed = TRUE)
  # an Item without areas is not asked for any
  expect_false(any(grepl("^area-", rules(sdm_validate(fx_item())))))
})

test_that("advice: an area names an asset the document has", {
  it <- function(key) fx_item(props = fx_props(areas = sdm_area("mask", scheme = "iucn_range", asset = key)), assets = list(
    data = asset(), range = sdm_asset("https://example.org/sdm/range.parquet", roles = "area")))
  v <- sdm_validate(it("ranges"))
  expect_true(v$ok)
  expect_equal(v$advice$pointer[v$advice$rule == "area-asset"], "/properties/sdm:areas/0/asset")
  expect_match(v$advice$message[v$advice$rule == "area-asset"], "area 'iucn_range' names the asset 'ranges', which this document does not have", fixed = TRUE)
  expect_false("area-geometry" %in% rules(v))
  expect_false("area-asset" %in% rules(sdm_validate(it("range"))))
  # in a Collection the key can be one of item_assets, an asset every Item has
  coll <- sdm_collection("example", "Example surfaces", props = fx_props(areas = sdm_area("mask", asset = "range")),
                         item_assets = list(range = list(type = "application/vnd.apache.parquet", roles = list("area"))))
  expect_false("area-asset" %in% rules(sdm_validate(coll)))
  coll$item_assets <- NULL
  w <- sdm_validate(coll)
  expect_equal(w$advice$pointer[w$advice$rule == "area-asset"], "/sdm:areas/0/asset")
})

test_that("a contact detail in a review is invalid, and the error says so in words", {
  item <- fx_item()
  item$properties[["sdm:reviews"]] <- list(list(reviewer = list(name = "reviewer@example.org"), date = "2026-11-20"))
  v <- sdm_validate(item)
  expect_false(v$ok)
  expect_equal(v$errors$pointer, "/properties/sdm:reviews/0/reviewer/name")
  expect_match(v$errors$message, "holds an @: a review is public and holds no contact detail", fixed = TRUE)
  expect_match(v$errors$message, "ORCID iD, OceanExpert profile", fixed = TRUE)
  item$properties[["sdm:reviews"]][[1]]$reviewer <- list(name = "Josiah Carberry", affiliation = "info@example.org")
  expect_equal(sdm_validate(item)$errors$pointer, "/properties/sdm:reviews/0/reviewer/affiliation")
  item$properties[["sdm:reviews"]][[1]]$reviewer <- list(id = "mailto:reviewer@example.org")
  w <- sdm_validate(item)
  expect_equal(w$errors$pointer, "/properties/sdm:reviews/0/reviewer/id")
  expect_match(w$errors$message, "must be an http(s) URL without an @", fixed = TRUE)
  expect_equal(w$errors$rule, "schema:pattern")
  item$properties[["sdm:reviews"]][[1]]$reviewer <- list(id = "https://orcid.org/0000-0002-1825-0097")
  expect_true(sdm_validate(item)$ok)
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

# a stand-in for the rashid executable: answers --version, and otherwise prints `stdout` and
# exits with `status`
fake_rashid <- function(version = "0.5.1", stdout = "not json", status = 0, env = parent.frame()) {
  dir  <- fx_dir(env)
  exe  <- file.path(dir, "rashid")
  body <- file.path(dir, "stdout.txt")
  writeLines(stdout, body)
  writeLines(c("#!/bin/sh",
               sprintf('if [ "$1" = "--version" ]; then echo "rashid, version %s"; exit 0; fi', version),
               sprintf('echo "$@" > "%s"', file.path(dir, "args.txt")),
               sprintf('cat "%s"', body),
               sprintf("exit %d", status)), exe)
  Sys.chmod(exe, "755")
  exe
}

# a report in the shape rashid 0.5.1 writes (report_version 1.0.0)
rashid_report <- function(findings) {
  list(report_version = "1.0.0", validator = list(name = "rashid", version = "0.5.1"),
       passed = !any(vapply(findings, function(f) f$severity == "error", logical(1))), findings = findings)
}

test_that("rashid findings are mapped: rule id, pointer and hint kept, its own severity decides", {
  report <- rashid_report(list(
    list(rule_id = "PTL-FIL-001", severity = "error", message = "directory is missing required file AGENTS.md", path = "catalog.json",
         object_id = NULL, json_pointer = NULL, fix_hint = NULL, expected = NULL, actual = NULL),
    list(rule_id = "PTL-TTL-001", severity = "error", message = "missing or empty 'title'", path = "catalog.json", json_pointer = "/title"),
    list(rule_id = "PTL-CNF-004", severity = "warning", message = "no portolan identifier", path = "catalog.json"),
    list(rule_id = "PTL-DAT-001", severity = "error", message = "asset 'data' checksum mismatch", path = "example/items/a.json",
         json_pointer = "/assets/data/file:checksum", fix_hint = "recompute the multihash", expected = "1220aa", actual = "1220bb"),
    list(rule_id = "PTL-DAT-010", severity = "error", message = "band(s) [1] lack the embedded valid-percent statistic", path = "example/items/a.json", json_pointer = "/assets/data"),
    list(rule_id = "PTL-DAT-020", severity = "warning", message = "3 of 3 table:columns entries carry no description", path = "example/items/b.json", json_pointer = "/assets/data"),
    list(rule_id = "PTL-LIV-003", severity = "error", message = "no Access-Control-Allow-Origin", path = "example/items/a.json", json_pointer = "/assets/data/href"),
    list(rule_id = "PTL-LIV-007", severity = "warning", message = "the root self link names another base", path = "catalog.json", json_pointer = "/links/0/href"),
    list(rule_id = "PTL-EXT-001", severity = "error", message = "'proj:shape' is too short", path = "example/items/a.json", json_pointer = "/properties/proj:shape",
         expected = list(minItems = 2), actual = list(1)),
    list(rule_id = "PTL-EXT-002", severity = "info", message = "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json is not pinned by the Portolan extension registry; 2 object(s) declaring it were not validated against it", path = "."),
    list(rule_id = "PTL-GEN-001", severity = "error", message = "not JSON", path = "example/broken.json"),
    list(rule_id = "PTL-ZAR-001", severity = "warning", message = "the store could not be read", path = "example/items/c.json", json_pointer = "/assets/zarr"),
    list(rule_id = "PTL-STR-001", severity = "error", message = "'links' is a required property", path = "example/collection.json", json_pointer = "")))
  m <- stacsdm4r:::map_rashid(report)
  expect_named(m$errors, c("pointer", "message", "rule", "hint", "file"))
  expect_named(m$advice, c("pointer", "message", "rule", "hint", "file"))
  # every finding rashid calls an error is one, in each kept family: no hand-picked list
  expect_equal(m$errors$rule, c("PTL-DAT-001", "PTL-DAT-010", "PTL-LIV-003", "PTL-EXT-001", "PTL-GEN-001", "PTL-STR-001"))
  expect_equal(m$errors$pointer, c("/assets/data/file:checksum", "/assets/data", "/assets/data/href", "/properties/proj:shape", "", ""))
  expect_equal(m$errors$hint, c("recompute the multihash", NA, NA, NA, NA, NA))
  expect_equal(m$errors$file[c(1, 6)], c("example/items/a.json", "example/collection.json"))
  expect_match(m$errors$message[1], "checksum mismatch (expected 1220aa; actual 1220bb)", fixed = TRUE)
  expect_match(m$errors$message[4], 'expected {"minItems":2}; actual [1]', fixed = TRUE)
  # warnings and infos are advice
  expect_equal(m$advice$rule, c("PTL-DAT-020", "PTL-LIV-007", "PTL-EXT-002", "PTL-ZAR-001"))
  # the catalog-wide finding has no file, and the sdm extension is said to be checked here
  expect_equal(m$advice$file[3], "")
  expect_match(m$advice$hint[3], "checks the SDM extension against its bundled schema", fixed = TRUE)
  # portolan's metadata pass is left out whatever its severity
  expect_false(any(grepl("PTL-(FIL|TTL|CNF)-", c(m$errors$rule, m$advice$rule))))
  expect_equal(nrow(stacsdm4r:::map_rashid(rashid_report(list()))$errors), 0)
  expect_equal(nrow(stacsdm4r:::map_rashid(rashid_report(list()))$advice), 0)
})

test_that("rashid's metadata families are recognised as Portolan's own", {
  own <- c("PTL-FIL-001", "PTL-CNF-001", "PTL-TTL-001", "PTL-COL-002", "PTL-PRV-001", "PTL-VIZ-001", "PTL-AST-010",
           "PTL-LNK-001", "PTL-LIC-001", "PTL-MIR-001", "PTL-BBX-001", "PTL-SCH-001", NA)
  expect_true(all(vapply(own, stacsdm4r:::rashid_portolan_only, logical(1))))
  kept <- c("PTL-GEN-000", "PTL-STR-001", "PTL-EXT-001", "PTL-DAT-009", "PTL-ZAR-004", "PTL-LIV-006")
  expect_false(any(vapply(kept, stacsdm4r:::rashid_portolan_only, logical(1))))
})

test_that("the report of a rashid run is read whether it passed (exit 0) or found errors (exit 1)", {
  skip_on_os("windows")
  report <- rashid_report(list(list(rule_id = "PTL-DAT-002", severity = "error", message = "size differs", path = "example/items/a.json",
                                    json_pointer = "/assets/data/file:size", expected = 10, actual = 12)))
  json <- as.character(jsonlite::toJSON(report, auto_unbox = TRUE, null = "null"))
  exe  <- fake_rashid(stdout = json, status = 1)
  r    <- stacsdm4r:::rashid_findings(tempdir(), exe = exe)
  expect_equal(r$errors$rule, "PTL-DAT-002")
  expect_match(r$errors$message, "(expected 10; actual 12)", fixed = TRUE)
  # the passes asked for: every finding, no profile schema, no live probing without a base url
  args <- readLines(file.path(dirname(exe), "args.txt"))
  expect_match(args, "^check --json --all --no-schema --no-live ")
  r <- stacsdm4r:::rashid_findings(tempdir(), live_base_url = "https://example.org/stac", exe = exe)
  args <- readLines(file.path(dirname(exe), "args.txt"))
  expect_match(args, "^check --json --all --no-schema --live --live-base-url https://example.org/stac ")
  ok <- fake_rashid(stdout = as.character(jsonlite::toJSON(rashid_report(list()), auto_unbox = TRUE)), status = 0)
  r  <- stacsdm4r:::rashid_findings(tempdir(), exe = ok)
  expect_equal(nrow(r$errors) + nrow(r$advice), 0)
})

test_that("an unreadable rashid report is said, not failed", {
  skip_on_os("windows")
  r <- stacsdm4r:::rashid_findings(tempdir(), exe = fake_rashid(stdout = "not json"))
  expect_equal(nrow(r$errors), 0)
  expect_equal(r$advice$rule, "rashid-unreadable")
  # exit status 2 is a failed command (a usage error), whatever it printed
  r <- stacsdm4r:::rashid_findings(tempdir(), exe = fake_rashid(stdout = '{"findings": []}', status = 2))
  expect_equal(r$advice$rule, "rashid-unreadable")
  expect_match(r$advice$message, "exit status 2", fixed = TRUE)
  # a report of another major version is not guessed at
  r <- stacsdm4r:::rashid_findings(tempdir(), exe = fake_rashid(stdout = '{"report_version": "2.0.0", "findings": []}'))
  expect_equal(r$advice$rule, "rashid-unreadable")
  expect_match(r$advice$message, "report version 2.0.0", fixed = TRUE)
})

test_that("a rashid older than the supported version is named and not used", {
  skip_on_os("windows")
  expect_identical(stacsdm4r:::RASHID_MIN_VERSION, "0.5.1")
  old <- fake_rashid(version = "0.1.8", stdout = '{"report_version": "1.0.0", "findings": [{"rule_id": "PTL-DAT-001", "severity": "error", "message": "x", "path": "a.json"}]}', status = 1)
  expect_equal(as.character(stacsdm4r:::rashid_version(old)), "0.1.8")
  expect_warning(r <- stacsdm4r:::rashid_findings(tempdir(), exe = old), "rashid 0.1.8 is on the PATH", class = "sdm_rashid_version")
  expect_equal(nrow(r$errors), 0)
  expect_equal(r$advice$rule, "rashid-version")
  expect_match(r$advice$message, "rashid 0.1.8 was not used: version 0.5.1 or later is needed", fixed = TRUE)
  # nothing was run beyond --version
  expect_false(file.exists(file.path(dirname(old), "args.txt")))
  # the supported version and later ones are used
  for (v in c("0.5.1", "0.6.0", "1.0.0")) {
    expect_no_warning(r <- stacsdm4r:::rashid_findings(tempdir(), exe = fake_rashid(version = v, stdout = '{"report_version": "1.0.0", "findings": []}')))
    expect_equal(nrow(r$advice), 0)
  }
  # an executable that gives no version is treated as too old
  none <- file.path(fx_dir(), "rashid")
  writeLines(c("#!/bin/sh", "exit 0"), none)
  Sys.chmod(none, "755")
  expect_true(is.na(stacsdm4r:::rashid_version(none)))
  expect_warning(r <- stacsdm4r:::rashid_findings(tempdir(), exe = none), class = "sdm_rashid_version")
  expect_equal(r$advice$rule, "rashid-version")
})

# the real validator, when it is installed in a supported version
skip_if_no_rashid <- function() {
  exe <- Sys.which("rashid")
  skip_if(!nzchar(exe), "rashid is not installed")
  ver <- stacsdm4r:::rashid_version(exe)
  skip_if(is.na(ver) || ver < stacsdm4r:::RASHID_MIN_VERSION, "rashid is older than the supported version")
}

test_that("with rashid on the PATH a catalog the package wrote is conformant, without Portolan's own rules", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  skip_if_not_installed("sf")
  skip_if_no_rashid()
  cat_dir <- fx_catalog(fx_dir())
  v <- sdm_validate(cat_dir, level = "conformant")
  expect_equal(nrow(v$errors), 0, info = paste(v$errors$rule, v$errors$message, collapse = "; "))
  expect_equal(v$level, "conformant")
  from_rashid <- grepl("^PTL-", v$advice$rule)
  expect_true(any(from_rashid))
  expect_true(all(grepl("^PTL-(GEN|STR|EXT|DAT|ZAR|LIV)-", v$advice$rule[from_rashid])))
  # rashid sees a wrong checksum too, and its finding keeps its rule id and pointer
  path <- file.path(cat_dir, "example/items/example-gadus_morhua.json")
  item <- sdm_read(path)
  item$assets$data[["file:checksum"]] <- paste0("1220", strrep("ab", 32))
  sdm_write(item, path)
  v <- sdm_validate(cat_dir, level = "conformant")
  expect_equal(v$level, "valid")
  expect_true(all(c("file-checksum", "PTL-DAT-001") %in% v$errors$rule))
  expect_match(v$errors$file[v$errors$rule == "PTL-DAT-001"], "example-gadus_morhua.json", fixed = TRUE)
})

test_that("rashid's own severity decides: a COG without embedded band statistics is an error of rashid, not of the package", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  skip_if_no_rashid()
  # as sdm_cog() writes it without sf: minimum and maximum only
  local_mocked_bindings(has_pkg = function(pkg) !identical(pkg, "sf"))
  cat_dir <- fx_catalog(fx_dir())
  own <- sdm_validate(cat_dir, level = "conformant", rashid = "never")
  expect_equal(own$level, "conformant")
  v <- sdm_validate(cat_dir, level = "conformant")
  expect_equal(v$level, "valid")
  expect_true(all(grepl("^PTL-DAT-", v$errors$rule)))
  expect_true("PTL-DAT-010" %in% v$errors$rule)
})
