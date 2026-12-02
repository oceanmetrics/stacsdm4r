# the conformance fixtures of the specification: every implementation gives the same verdicts

fx <- sdm_conformance()

test_that("the bundled manifest lists the fixtures on disk, and nothing else", {
  dir     <- dirname(dirname(fx$file[1]))
  on_disk <- sort(unlist(lapply(c("valid", "invalid"), function(d) file.path(d, list.files(file.path(dir, d), "\\.json$")))))
  expect_setequal(fx$path, on_disk)
  expect_false(anyDuplicated(fx$path) > 0)
  expect_true(all(file.exists(fx$file)))
  expect_equal(dirname(fx$path), ifelse(fx$valid, "valid", "invalid"))
  expect_gte(nrow(fx), 62)
})

# one fixture is about a schema other than the one its own identifier selects: an Item that
# names the 1.0.0 identifier, judged by the 1.1.0 schema (which rejects it at /stac_extensions).
# chosen by its identifier it is a valid 1.0.0 Item.
cross <- "invalid/item-missing-identifier.json"

test_that("the schema is chosen from the document as the manifest says", {
  for (i in which(fx$path != cross)) {
    res <- sdm_validate(fx$file[i], advice = FALSE)
    expect_identical(res$schema, fx$schema[i], info = fx$path[i])
  }
  res <- sdm_validate(fx$file[fx$path == cross], advice = FALSE)
  expect_identical(fx$schema[fx$path == cross], "sdm-1.1.0")
  expect_identical(res$schema, "sdm-1.0.0")
  expect_true(res$ok)
})

test_that("every fixture gets the verdict of the manifest, and invalid ones fail at error_pointer", {
  for (i in seq_len(nrow(fx))) {
    res <- sdm_validate(fx$file[i], schema = fx$schema[i])
    expect_identical(res$ok, fx$valid[i], info = paste(fx$path[i], paste(res$errors$pointer, res$errors$message, collapse = "; ")))
    if (!fx$valid[i]) {
      expect_true(fx$error_pointer[i] %in% res$errors$pointer,
                  info = sprintf("%s: no error at '%s'; errors at %s", fx$path[i], fx$error_pointer[i],
                                 paste(unique(res$errors$pointer), collapse = ", ")))
      expect_identical(res$level, "invalid", info = fx$path[i])
    } else {
      expect_identical(res$level, "valid", info = fx$path[i])
      expect_equal(nrow(res$errors), 0, info = fx$path[i])
    }
  }
})

test_that("verdicts are the same for a document read into R and written back", {
  # the round trip through lists must not change a verdict (arrays stay arrays, null stays null)
  for (i in seq_len(nrow(fx))) {
    doc <- sdm_read(fx$file[i])
    res <- sdm_validate(doc, schema = fx$schema[i], advice = FALSE)
    expect_identical(res$ok, fx$valid[i], info = fx$path[i])
    if (!fx$valid[i]) expect_true(fx$error_pointer[i] %in% res$errors$pointer, info = fx$path[i])
  }
})

test_that("schema_valid separates the schema verdict from the reader checks", {
  special <- fx[!is.na(fx$schema_valid), ]
  expect_gte(nrow(special), 1)
  for (i in seq_len(nrow(special))) {
    doc    <- sdm_read(special$file[i])
    schema <- stacsdm4r:::schema_errors(sdm_to_json(doc, pretty = FALSE), special$schema[i], doc)
    expect_identical(nrow(schema) == 0, special$schema_valid[i], info = special$path[i])
    expect_identical(sdm_validate(special$file[i])$errors$rule[1], "reader:equal-length")
  }
})

test_that("the examples of the specification are valid, and the reduced errors stay readable", {
  for (name in sdm_example()) {
    res <- sdm_validate(sdm_example(name))
    expect_true(res$ok, info = paste(name, paste(res$errors$pointer, res$errors$message, collapse = "; ")))
  }
  # one broken rule gives one error, not the noise of the branches that do not apply
  one <- sdm_validate(fx$file[fx$path == "invalid/item-unknown-sdm-field.json"])
  expect_equal(nrow(one$errors), 1)
  expect_match(one$errors$message, "namespace is closed")
  coll <- sdm_validate(fx$file[fx$path == "invalid/collection-missing-method.json"])
  expect_equal(coll$errors$pointer, "/sdm:method")
  both <- sdm_validate(fx$file[fx$path == "invalid/item-taxon-and-taxa.json"])
  expect_equal(both$errors$pointer, "/properties/sdm:taxa")
  expect_match(both$errors$message, "mutually exclusive")
})

test_that("a 1.0.0 document may name either address of the 1.0.0 schema", {
  doc   <- sdm_read(fx$file[fx$path == "valid/item-v1.0.0.json"])
  alias <- "https://oceanmetrics.io/stac-sdm/v1.0.0/schema.json"
  expect_identical(unlist(doc$stac_extensions), sdm_extension("1.0.0"))
  doc$stac_extensions <- list(alias)
  res <- sdm_validate(doc)
  expect_true(res$ok)
  expect_identical(res$schema, "sdm-1.0.0")
  # still the 1.0.0 rules: a 1.1.0 response type is rejected under either address
  doc$properties[["sdm:response_type"]] <- "richness"
  bad <- sdm_validate(doc)
  expect_false(bad$ok)
  expect_identical(bad$errors$pointer, "/properties/sdm:response_type")
  # the alias does not satisfy the 1.1.0 schema
  expect_false(sdm_validate(doc, schema = "sdm-1.1.0")$ok)
  # an unknown address of the extension selects the current schema, which reports it
  doc$stac_extensions <- list("https://example.org/stac-sdm/v9.9.9/schema.json")
  unknown <- sdm_validate(doc)
  expect_identical(unknown$schema, "sdm-1.1.0")
  expect_true("/stac_extensions" %in% unknown$errors$pointer)
})
