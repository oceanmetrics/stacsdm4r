# the vendored copy of the specification must be the one in the sibling checkout
test_that("the bundled specification matches the stac-sdm checkout next to the package", {
  spec <- Sys.getenv("STACSDM_SPEC_DIR", unset = "")
  if (!nzchar(spec)) spec <- file.path(testthat::test_path(), "..", "..", "..", "stac-sdm")
  skip_if(!file.exists(file.path(spec, "json-schema", "schema.json")), "no stac-sdm checkout next to the package")
  ours  <- system.file("extdata", "spec", package = "stacsdm4r")
  files <- setdiff(list.files(ours, recursive = TRUE), "SOURCE.json")
  expect_gt(length(files), 60)
  for (f in files) {
    theirs <- file.path(spec, f)
    expect_true(file.exists(theirs), info = paste("gone from the specification:", f))
    if (file.exists(theirs)) {
      expect_equal(unname(tools::md5sum(file.path(ours, f))), unname(tools::md5sum(theirs)),
                   info = paste(f, "differs: run data-raw/sync_spec.R"))
    }
  }
  # nothing in the specification's fixtures and examples that the package does not carry
  for (d in c("conformance", "examples")) {
    theirs <- list.files(file.path(spec, d), if (d == "examples") "\\.json$", recursive = TRUE)
    expect_setequal(list.files(file.path(ours, d), recursive = TRUE), theirs)
  }
})

test_that("the bundled copy records where it came from, and holds every schema of the manifest", {
  src <- jsonlite::fromJSON(system.file("extdata", "spec", "SOURCE.json", package = "stacsdm4r"))
  expect_match(src$commit, "^[0-9a-f]{40}$")
  expect_false(src$dirty)
  expect_equal(src$files, length(setdiff(list.files(system.file("extdata", "spec", package = "stacsdm4r"), recursive = TRUE), "SOURCE.json")))
  schemas <- stacsdm4r:::spec_manifest()$schemas
  expect_setequal(names(schemas), c("sdm-1.1.0", "sdm-1.0.0", "diagnostics-1.1.0"))
  for (s in schemas) expect_true(file.exists(stacsdm4r:::spec_path(s$path)))
  expect_equal(stacsdm4r:::sdm_versions(), c("1.1.0", "1.0.0"))
})
