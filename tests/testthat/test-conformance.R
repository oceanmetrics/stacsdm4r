# the conformance fixtures of the specification: every implementation gives the same verdicts

fx <- sdm_conformance()

test_that("the bundled manifest lists the fixtures on disk, and nothing else", {
  dir     <- dirname(dirname(fx$file[1]))
  on_disk <- sort(unlist(lapply(c("valid", "invalid"), function(d) file.path(d, list.files(file.path(dir, d), "\\.json$")))))
  expect_setequal(fx$path, on_disk)
  expect_false(anyDuplicated(fx$path) > 0)
  expect_true(all(file.exists(fx$file)))
  expect_equal(dirname(fx$path), ifelse(fx$valid, "valid", "invalid"))
  expect_gte(nrow(fx), 86)
})

test_that("the fixtures of sdm:areas and sdm:reviews are among them: 2 valid, 14 invalid", {
  mine <- fx[grepl("^(valid|invalid)/item-(areas|reviews)", fx$path), ]
  expect_equal(sum(mine$valid), 2)
  expect_equal(sum(!mine$valid), 14)
  expect_true(all(mine$schema == "sdm-1.1.0"))
  expect_true(all(startsWith(mine$error_pointer[!mine$valid], "/properties/sdm:")))
})

# the fixtures of the extension schemas (Items and Collections) are validated the way a user
# validates them: the schema is chosen from stac_extensions. diagnostics bundles are recognised
# by not being STAC documents.
test_that("the schema is chosen from the document as the manifest says", {
  for (i in seq_len(nrow(fx))) {
    res <- sdm_validate(fx$file[i], advice = FALSE)
    if (is.na(res$schema)) {
      # no released identifier: no schema is applied at all
      expect_identical(res$errors$rule, "identifier", info = fx$path[i])
    } else {
      expect_identical(res$schema, fx$schema[i], info = fx$path[i])
    }
  }
})

test_that("every fixture gets the verdict of the manifest, and invalid ones fail at error_pointer", {
  for (i in seq_len(nrow(fx))) {
    res <- sdm_validate(fx$file[i])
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

test_that("the schema the manifest names gives the same verdicts when it is passed explicitly", {
  for (i in seq_len(nrow(fx))) {
    res <- sdm_validate(fx$file[i], schema = fx$schema[i], advice = FALSE)
    expect_identical(res$ok, fx$valid[i], info = fx$path[i])
    if (!fx$valid[i]) expect_true(fx$error_pointer[i] %in% res$errors$pointer, info = fx$path[i])
  }
})

test_that("verdicts are the same for a document read into R and written back", {
  # the round trip through lists must not change a verdict (arrays stay arrays, null stays null)
  for (i in seq_len(nrow(fx))) {
    doc <- sdm_read(fx$file[i])
    res <- sdm_validate(doc, advice = FALSE)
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

# regression: the identifier rule of conformance/README.md (specification commit 1eebdba) ----
test_that("an unknown stac-sdm identifier is invalid at /stac_extensions, with no fallback to another version", {
  f   <- fx$file[fx$path == "invalid/item-missing-identifier.json"]
  doc <- sdm_read(f)
  expect_identical(unlist(doc$stac_extensions), "https://oceanmetrics.io/stac-sdm/v9.9.9/schema.json")
  res <- sdm_validate(f)
  expect_false(res$ok)
  expect_identical(res$level, "invalid")
  expect_true(is.na(res$schema))
  # one error, and it is about the identifier: nothing was judged by a schema the document did not name
  expect_identical(res$errors$pointer, "/stac_extensions")
  expect_identical(res$errors$rule, "identifier")
  expect_match(res$errors$message, "v9.9.9/schema.json' is not the identifier of a released version", fixed = TRUE)
  expect_match(res$errors$message, sdm_extension("1.1.0"), fixed = TRUE)
  expect_match(res$errors$message, sdm_extension("1.0.0"), fixed = TRUE)
  # the fixture is otherwise a sound 1.1.0 Item: with a released identifier it is valid
  doc$stac_extensions <- list(sdm_extension("1.1.0"))
  expect_true(sdm_validate(doc)$ok)
  # the same holds for content that only 1.0.0 would reject: an unknown identifier never selects 1.1.0
  rich <- sdm_read(fx$file[fx$path == "valid/item-v1.0.0.json"])
  rich$properties[["sdm:response_type"]] <- "richness"
  rich$stac_extensions <- list("https://oceanmetrics.io/stac-sdm/v9.9.9/schema.json")
  expect_identical(sdm_validate(rich)$errors$pointer, "/stac_extensions")
})

test_that("sdm: fields without any stac-sdm identifier are invalid at /stac_extensions", {
  doc <- sdm_read(fx$file[fx$path == "valid/item-v1.0.0.json"])
  for (ext in list(list(), list("https://stac-extensions.github.io/projection/v2.0.0/schema.json"), NULL)) {
    doc$stac_extensions <- ext
    res <- sdm_validate(doc)
    expect_false(res$ok)
    expect_true(is.na(res$schema))
    expect_identical(res$errors$pointer, "/stac_extensions")
    expect_identical(res$errors$rule, "identifier")
    expect_match(res$errors$message, "names no identifier of the SDM extension; known identifiers:", fixed = TRUE)
  }
  coll <- sdm_read(fx$file[fx$path == "valid/collection-v1.0.0.json"])
  coll$stac_extensions <- list()
  expect_identical(sdm_validate(coll)$errors$pointer, "/stac_extensions")
})

test_that("the download location of the 1.0.0 schema is not an identifier", {
  doc      <- sdm_read(fx$file[fx$path == "valid/item-v1.0.0.json"])
  download <- "https://oceanmetrics.io/stac-sdm/v1.0.0/schema.json"
  expect_identical(unlist(doc$stac_extensions), sdm_extension("1.0.0"))
  expect_true(sdm_validate(doc)$ok)
  doc$stac_extensions <- list(download)
  res <- sdm_validate(doc)
  expect_false(res$ok)
  expect_identical(res$errors$pointer, "/stac_extensions")
  expect_identical(res$errors$rule, "identifier")
  expect_match(res$errors$hint, "download location of the 1.0.0 schema, not its identifier", fixed = TRUE)
  expect_match(res$errors$hint, sdm_extension("1.0.0"), fixed = TRUE)
  # judged by the 1.0.0 schema explicitly, its own stac_extensions rule says the same
  expect_identical(sdm_validate(doc, schema = "sdm-1.0.0")$errors$pointer, "/stac_extensions")
  # next to the real identifier it is one more entry of the list, and harmless
  doc$stac_extensions <- list(download, sdm_extension("1.0.0"))
  both <- sdm_validate(doc)
  expect_true(both$ok)
  expect_identical(both$schema, "sdm-1.0.0")
})
