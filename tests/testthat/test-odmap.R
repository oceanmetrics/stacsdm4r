# a protocol in the layout the ODMAP application exports, built from the crosswalk's own elements
fx_odmap <- function(ids, values = "an answer", path = tempfile(fileext = ".csv")) {
  cw <- sdm_odmap_crosswalk()
  d  <- cw[match(ids, cw$element_id), c("section", "subsection", "element")]
  d$Value <- values
  utils::write.csv(d, path, row.names = FALSE, na = "")
  path
}

test_that("the crosswalk is the specification's: 84 elements, each with a match", {
  cw <- sdm_odmap_crosswalk()
  expect_equal(nrow(cw), 84)
  expect_named(cw, c("section", "subsection", "element", "element_id", "optional", "match", "sdm", "stac", "rmms", "note"))
  expect_type(cw$optional, "logical")
  expect_equal(as.vector(table(cw$match)[c("direct", "partial", "none")]), c(27, 36, 21))
  expect_false(anyDuplicated(cw$element_id) > 0)
  expect_setequal(unique(cw$section), c("Overview", "Data", "Model", "Assessment", "Prediction"))
})

test_that("a protocol is read and matched to the crosswalk; empty cells are NA", {
  f <- fx_odmap(c("o_authorship_1", "o_objective_1", "d_bio_1"), c("An example", "Prediction and mapping", ""))
  d <- sdm_odmap_read(f)
  expect_named(d, c("section", "subsection", "element", "element_id", "value"))
  expect_equal(d$element_id, c("o_authorship_1", "o_objective_1", "d_bio_1"))
  expect_equal(d$value, c("An example", "Prediction and mapping", NA))
})

test_that("an unknown row warns; a file that is not a protocol is refused", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(section = "Overview", subsection = "Authorship", element = c("Study title", "Shoe size"), Value = c("x", "y")), f, row.names = FALSE)
  expect_warning(d <- sdm_odmap_read(f), "1 row")
  expect_equal(d$element_id, c("o_authorship_1", NA))
  utils::write.csv(data.frame(a = 1, b = 2), f, row.names = FALSE)
  expect_error(sdm_odmap_read(f), "not an ODMAP protocol")
  expect_error(sdm_odmap_read(file.path(tempdir(), "absent.csv")))
})

test_that("check: filled, missing, optional and not applicable", {
  # o_authorship_1 filled, d_bio_1 mandatory and empty, p_output_2 optional and empty; the rest
  # is absent from the export, so it does not apply to the objective
  f   <- fx_odmap(c("o_authorship_1", "o_objective_1", "d_bio_1", "p_output_2"), c("An example", "Prediction and mapping", "", ""))
  chk <- sdm_odmap_check(f)
  expect_s3_class(chk, "sdm_odmap_check")
  expect_equal(nrow(chk), 84)
  expect_equal(attr(chk, "objective"), "prediction")
  st <- stats::setNames(chk$status, chk$element_id)
  expect_equal(st[["o_authorship_1"]], "filled")
  expect_equal(st[["o_objective_1"]], "filled")
  expect_equal(st[["d_bio_1"]], "missing")
  expect_equal(st[["p_output_2"]], "optional")
  expect_equal(st[["m_settings_1"]], "not_applicable")
  expect_equal(as.vector(table(chk$status)[c("filled", "missing", "optional", "not_applicable")]), c(2, 1, 1, 80))
  shown <- paste(cli::cli_fmt(print(chk)), collapse = " ")
  expect_match(shown, "2 filled, 1 missing, 1 optional and empty, 80 not applicable", fixed = TRUE)
  expect_match(shown, "Taxon names", fixed = TRUE)
})

test_that("check: the Prediction section does not apply to inference", {
  ids <- c("o_objective_1", "p_output_1", "p_uncertainty_4")
  f   <- fx_odmap(ids, c("Inference and explanation", "", ""))
  st  <- function(chk) stats::setNames(chk$status, chk$element_id)[ids]
  expect_equal(unname(st(sdm_odmap_check(f))), c("filled", "not_applicable", "not_applicable"))
  expect_equal(unname(st(sdm_odmap_check(f, objective = "projection"))), c("filled", "missing", "missing"))
  expect_equal(attr(sdm_odmap_check(f, "Projection and transfer"), "objective"), "projection")
  expect_error(sdm_odmap_check(f, objective = "decoration"), "Unknown ODMAP objective")
})

test_that("check: without an objective every element of the crosswalk is asked for", {
  f   <- fx_odmap("o_authorship_1", "An example")
  chk <- sdm_odmap_check(f)
  expect_true(is.na(attr(chk, "objective")))
  cw  <- sdm_odmap_crosswalk()
  expect_equal(sum(chk$status == "filled"), 1)
  expect_equal(sum(chk$status == "missing"), sum(!cw$optional) - 1)
  expect_equal(sum(chk$status == "optional"), sum(cw$optional))
  expect_equal(sum(chk$status == "not_applicable"), 0)
})

test_that("draft: fields of an Item land in the elements the crosswalk maps them to", {
  item <- fx_item(
    title = "Cod, 2019", description = "An example model.",
    props = sdm_props("probability", "gam", "Example Marine Institute", "annual", taxon = sdm_taxon("Gadus morhua", "Atlantic cod"),
                      method_detail = "binomial gam", value_unit = "unitless",
                      predictors = list(sdm_predictor("depth", temporal = "static"), "sst"),
                      evaluation = sdm_evaluation(sdm_metric("auc", 0.93, "train"), sdm_metric("auc", 0.88, "cv"), sdm_metric("tss", 0.6, "test", threshold = 0.35),
                                                  notes = "plausible")),
    assets = list(data = sdm_asset("https://example.org/sdm/p.tif"),
                  observations = sdm_asset("https://example.org/sdm/obs.parquet", roles = "observations"),
                  curve = sdm_asset("https://example.org/sdm/curve.png", roles = "diagnostic", diagnostic = "response_curve", predictor = "depth")),
    links = list(sdm_link("cite-as", "https://example.org/doi/10.0000/example")))
  d <- sdm_odmap_draft(item)
  expect_equal(nrow(d), 84)
  v <- stats::setNames(d$value, d$element_id)
  expect_equal(v[["o_authorship_1"]], "Cod, 2019")
  expect_equal(v[["o_authorship_4"]], "https://example.org/doi/10.0000/example")
  expect_equal(v[["o_objective_2"]], "probability")
  expect_equal(v[["o_taxon_1"]], "Gadus morhua (Atlantic cod)")
  expect_equal(v[["o_algorithms_1"]], "gam")
  expect_equal(v[["d_bio_1"]], "Gadus morhua")
  expect_equal(v[["d_pred_1"]], "depth, sst")
  expect_equal(v[["d_pred_7"]], "static")
  expect_equal(v[["d_bio_4"]], "https://example.org/sdm/obs.parquet")
  expect_equal(v[["a_perform_1"]], "auc=0.93 (train)")
  expect_equal(v[["a_perform_2"]], "auc=0.88 (cv)")
  expect_equal(v[["a_perform_3"]], "tss=0.6 (test)")
  expect_equal(v[["m_threshold_1"]], "0.35")
  expect_match(v[["a_plausibility_1"]], "sdm:diagnostic response_curve: https://example.org/sdm/curve.png (depth)", fixed = TRUE)
  expect_equal(v[["a_plausibility_2"]], "plausible")
  expect_equal(v[["p_output_1"]], "unitless")
  expect_match(v[["o_location_1"]], "bbox: -71, 40, -65, 45")
  # what the extension does not carry stays empty
  cw <- sdm_odmap_crosswalk()
  empty <- cw$element_id[!nzchar(cw$sdm) & !nzchar(cw$stac)]
  expect_true(all(is.na(v[empty])))
})

test_that("draft: taxa and aggregation of a richness surface; a Catalog is refused", {
  item <- fx_item(props = sdm_props("richness", "derived_merge", "x", taxa = c("A a", "B b"), aggregation = sdm_aggregation("sum", level = "group")))
  v <- stats::setNames(sdm_odmap_draft(item)$value, sdm_odmap_crosswalk()$element_id)
  expect_equal(v[["d_bio_1"]], "A a, B b")
  expect_equal(v[["d_bio_3"]], "sdm:taxa: A a, B b; sdm:aggregation.level: group")
  expect_error(sdm_odmap_draft(sdm_catalog("c", "d")), "Item or Collection")
})

test_that("draft: the CSV it writes is read back as a protocol with the same answers", {
  f <- tempfile(fileext = ".csv")
  d <- sdm_odmap_draft(sdm_example("item-gam-diagnostics.json"), path = f)
  expect_equal(names(utils::read.csv(f, check.names = FALSE)), c("section", "subsection", "element", "Value"))
  back <- sdm_odmap_read(f)
  expect_equal(back$element_id, d$element_id)
  expect_equal(back$value, d$value)
  chk <- sdm_odmap_check(back, objective = "prediction")
  expect_equal(sum(chk$status == "filled"), sum(!is.na(d$value)))
})

test_that("coverage counts the directly mapped mandatory elements a document fills", {
  full <- jsonlite::fromJSON(sdm_example("item-gam-diagnostics.json"), simplifyVector = FALSE)
  cov  <- stacsdm4r:::odmap_coverage(full)
  cw   <- sdm_odmap_crosswalk()
  expect_equal(cov$n, sum(cw$match == "direct" & !cw$optional & cw$subsection != "Transfer data"))
  bare <- jsonlite::fromJSON(sdm_to_json(fx_item()), simplifyVector = FALSE)
  expect_gt(length(stacsdm4r:::odmap_coverage(bare)$missing), length(cov$missing))
  expect_true("Authorship: Study title" %in% stacsdm4r:::odmap_coverage(bare)$missing)
})
