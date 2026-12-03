# utils ----
test_that("slug is lowercase, safe and idempotent", {
  expect_equal(sdm_slug("Gadus morhua"), "gadus_morhua")
  expect_equal(sdm_slug(" AMNH / NYC "), "amnh_nyc")
  expect_equal(sdm_slug(sdm_slug("A b")), sdm_slug("A b"))
  expect_equal(sdm_slug("fc.LQ_rm.1"), "fc.lq_rm.1")
  # a slug starts and ends with a letter or digit and has no -- and no ..
  expect_equal(sdm_slug(c("_Gadus morhua_", "..hidden", "--a--b--", ".a..b.", "-x-", "a - b")), c("gadus_morhua", "hidden", "a-b", "a.b", "x", "a_-_b"))
  expect_equal(sdm_slug(sdm_slug("--a--b--")), "a-b")
  expect_equal(sdm_slug("___"), "")
})

test_that("item id is deterministic and sensitive to its parts", {
  a <- sdm_item_id("example", "Gadus morhua", "maxnet", "fc.LQ_rm.1")
  expect_identical(a, sdm_item_id("example", "Gadus_morhua", "maxnet", "fc.LQ_rm.1"))
  expect_equal(a, "example-gadus_morhua-maxnet-fc.lq_rm.1")
  expect_false(identical(a, sdm_item_id("example", "Gadus morhua", "maxnet", "fc.L_rm.1")))
  expect_equal(sdm_item_id("x", NULL, "", "y"), "x-y")
  expect_error(sdm_item_id(""), "non-empty")
})

test_that("identifiers and vocabularies come from the bundled schemas", {
  expect_equal(sdm_extension(), "https://oceanmetrics.io/stac-sdm/v1.1.0/schema.json")
  expect_equal(sdm_extension("1.0.0"), "https://marinesensitivity.github.io/stac-sdm/v1.0.0/schema.json")
  expect_error(sdm_extension("9.9.9"), "Unknown version")
  expect_true(all(c("richness", "uncertainty") %in% sdm_vocab("response_type")))
  expect_false("richness" %in% sdm_vocab("response_type", version = "1.0.0"))
  expect_equal(sdm_vocab("temporal_interval"), c("static", "annual", "seasonal", "monthly"))
  expect_equal(sdm_vocab("temporal_interval", "1.0.0"), c("static", "monthly", "seasonal"), ignore_attr = TRUE)
  expect_equal(sdm_vocab("season"), c("winter", "spring", "summer", "fall"))
  expect_equal(sdm_vocab("uncertainty_type"), c("se", "sd", "cv", "ci_lower", "ci_upper", "quantile", "range"))
  expect_equal(sdm_vocab("predictor_temporal"), c("static", "climatology", "dynamic"))
  expect_length(sdm_vocab("redlist_code"), 9)
  expect_named(sdm_vocab(), c("response_type", "temporal_interval", "season", "uncertainty_type", "redlist_code", "predictor_temporal"))
  expect_error(sdm_vocab("colour"), "Unknown vocabulary")
})

test_that("media type and checksum follow the file extension and the bytes", {
  expect_equal(sdm_media_type("a/b/surface.TIF"), "image/tiff; application=geotiff; profile=cloud-optimized")
  expect_equal(sdm_media_type("https://example.org/cells.parquet?v=1"), "application/vnd.apache.parquet")
  expect_equal(sdm_media_type("range.pmtiles"), "application/vnd.pmtiles")
  expect_null(sdm_media_type("file.unknown"))
  f <- tempfile()
  writeBin(charToRaw("abc"), f)
  # sha-256 of "abc", as a multihash
  expect_equal(sdm_checksum(f), "1220ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
})

# sdm_props ----
test_that("the four required fields make a valid block, in the order given", {
  p <- sdm_props("suitability", "env_envelope", "AquaMaps")
  expect_equal(p, list(`sdm:response_type` = "suitability", `sdm:method` = "env_envelope",
                       `sdm:source_authority` = "AquaMaps", `sdm:temporal_interval` = "static"))
  expect_error(sdm_props("suitability", "env_envelope"), "source_authority")
})

test_that("closed enums, ranges and non-empty strings are enforced by the schema", {
  expect_error(sdm_props("abundance", "gam", "x"), "response_type: must be one of")
  expect_error(sdm_props("density", "gam", "x", "weekly"), "temporal_interval: must be one of")
  expect_error(sdm_props("density", "", "x"), "sdm:method")
  expect_error(sdm_props("density", "gam", "x", month = 13), "sdm:month")
  expect_error(sdm_props("density", "gam", "x", season = "autumn"), "sdm:season")
  expect_error(sdm_props("density", "gam", "x", value_range = c(0, 1, 2)), "sdm:value_range")
  expect_error(sdm_props("density", "gam", "x", env_datetime = "2019"), "two entries")
  expect_equal(sdm_props("density", "gam", "x", "monthly", month = 2)[["sdm:month"]], 2L)
})

test_that("the sdm: namespace is closed and other namespaces pass through", {
  expect_error(sdm_props("density", "gam", "x", review_status = "draft"), "namespace is closed")
  p <- sdm_props("density", "gam", "x", "myapp:review_status" = "draft", h3_resolution = 5L)
  expect_equal(p[["myapp:review_status"]], "draft")
  expect_equal(p[["sdm:h3_resolution"]], 5L)
  expect_error(sdm_props("density", "gam", "x", "sdm:method" = "glm"), "given twice")
  expect_error(sdm_props("density", "gam", "x", "draft"), "must be named|one of")
})

test_that("taxon and taxa are mutually exclusive; strings become Taxon Objects", {
  p <- sdm_props("probability", "gam", "x", taxon = "Gadus morhua")
  expect_equal(p[["sdm:taxon"]], list(scientific_name = "Gadus morhua"))
  r <- sdm_props("richness", "derived_merge", "x", taxa = c("A a", "B b"), aggregation = sdm_aggregation("sum", n_taxa = 2))
  expect_equal(vapply(r[["sdm:taxa"]], `[[`, "", "scientific_name"), c("A a", "B b"))
  expect_error(sdm_props("richness", "derived_merge", "x", taxon = "A a", taxa = "B b"), "mutually exclusive")
  expect_error(sdm_props("richness", "derived_merge", "x", taxa = character()), "sdm:taxa")
})

test_that("predictors are names or Predictor Objects with unique names", {
  p <- sdm_props("probability", "gam", "x", predictors = c("depth", "sst"))
  expect_equal(p[["sdm:predictors"]], list("depth", "sst"))
  q <- sdm_props("probability", "gam", "x", predictors = list(sdm_predictor("depth", unit = "m"), "sst"))
  expect_equal(q[["sdm:predictors"]][[1]], list(name = "depth", unit = "m"))
  expect_error(sdm_props("probability", "gam", "x", predictors = list(sdm_predictor("depth"), "depth")), "unique")
})

test_that("env_datetime takes years, dates and an open end", {
  p <- sdm_props("probability", "gam", "x", env_datetime = c(2000, 2019))
  # a character vector of length two, which serialises as a json array
  expect_identical(p[["sdm:env_datetime"]], I(c("2000-01-01T00:00:00Z", "2019-12-31T23:59:59Z")))
  open_end <- sdm_props("probability", "gam", "x", env_datetime = list(as.Date("2000-03-01"), NA))
  expect_identical(open_end[["sdm:env_datetime"]], I(c("2000-03-01T00:00:00Z", NA)))
  expect_match(sdm_to_json(open_end, pretty = FALSE), '"sdm:env_datetime":["2000-03-01T00:00:00Z",null]', fixed = TRUE)
  # jsonlite alone writes the same array
  expect_match(as.character(jsonlite::toJSON(open_end, auto_unbox = TRUE, na = "null")),
               '"sdm:env_datetime":["2000-03-01T00:00:00Z",null]', fixed = TRUE)
  both_open <- sdm_props("probability", "gam", "x", env_datetime = c(NA, NA))
  expect_match(sdm_to_json(both_open, pretty = FALSE), '"sdm:env_datetime":[null,null]', fixed = TRUE)
  # a year of fewer than four digits is padded; a date-time passes through
  early <- sdm_props("probability", "gam", "x", env_datetime = list(950, "1850-06-30T12:00:00+02:00"))
  expect_identical(unclass(early[["sdm:env_datetime"]]), c("0950-01-01T00:00:00Z", "1850-06-30T12:00:00+02:00"))
  expect_identical(unclass(sdm_props("probability", "gam", "x", env_datetime = c("1", "2019-06-30"))[["sdm:env_datetime"]]),
                   c("0001-01-01T00:00:00Z", "2019-06-30T23:59:59Z"))
  expect_true(sdm_validate(fx_item(props = open_end))$ok)
})

test_that("version 1.0.0 rejects what 1.1.0 added", {
  expect_silent(sdm_props("suitability", "gam", "x", predictors = "depth", version = "1.0.0"))
  expect_error(sdm_props("richness", "gam", "x", version = "1.0.0"), "response_type")
  expect_error(sdm_props("suitability", "gam", "x", "annual", version = "1.0.0"), "temporal_interval")
  expect_error(sdm_props("suitability", "gam", "x", predictors = list(sdm_predictor("depth")), version = "1.0.0"), "predictors")
  expect_error(sdm_props("suitability", "gam", "x", evaluation = sdm_evaluation(notes = "n"), version = "1.0.0"), "sdm:evaluation")
})

# objects ----
test_that("Taxon Object: required name, closed keys, integer authorities, red list enum", {
  t <- sdm_taxon("Gadus morhua", "Atlantic cod", c(worms = 126436, gbif = 2218468), "fish", "VU")
  expect_identical(t$authorities$worms, 126436L)
  expect_match(sdm_to_json(t, pretty = FALSE), '"worms":126436', fixed = TRUE)
  expect_equal(sdm_taxon("A a", authorities = list(gbif = "2218468"))$authorities$gbif, "2218468")
  expect_error(sdm_taxon("A a", redlist_code = "XX"), "redlist_code")
  expect_error(sdm_taxon("A a", authorities = c(ncbi = 1)), "ncbi")
  expect_error(sdm_taxon("A a", authorities = c(1, 2)), "named")
  expect_error(sdm_taxon(), "scientific_name")
})

test_that("Predictor Object: temporal enum, depth as number or level, importance with a value", {
  p <- sdm_predictor("sal", unit = "psu", temporal = "climatology", depth = 50, importance = 0.22, importance_metric = "permutation")
  expect_equal(p$importance, list(value = 0.22, metric = "permutation"))
  expect_equal(sdm_predictor("t", depth = "bottom")$depth, "bottom")
  expect_error(sdm_predictor("t", temporal = "monthly"), "temporal")
  expect_error(sdm_predictor("t", importance = list(metric = "gain")), "value")
  expect_error(sdm_predictor(""), "name")
})

test_that("Evaluation Object: metrics need a name and a value; an empty one is refused", {
  e <- sdm_evaluation(sdm_metric("auc", 0.93, "train"), sdm_metric("tss", 0.61, "cv", threshold = 0.35), notes = "blocked folds")
  expect_length(e$metrics, 2)
  expect_equal(e$metrics[[2]], list(name = "tss", value = 0.61, partition = "cv", threshold = 0.35))
  df <- data.frame(name = c("auc", "rmse"), value = c(0.9, 1.2), partition = c("test", NA))
  expect_equal(sdm_evaluation(metrics = df)$metrics, list(list(name = "auc", value = 0.9, partition = "test"), list(name = "rmse", value = 1.2)))
  expect_equal(sdm_evaluation(notes = "expert judgement only"), list(notes = "expert judgement only"))
  expect_error(sdm_evaluation(), "sdm:evaluation")
  expect_error(sdm_metric("auc", "high"), "value")
  expect_error(sdm_evaluation(metrics = data.frame(metric = "auc")), "name and value")
})

test_that("Aggregation and Spatial Key Objects check their one required key and their integers", {
  a <- sdm_aggregation("sum", of = "probability", level = "group", group = "shark", n_taxa = 12)
  expect_identical(a$n_taxa, 12L)
  expect_error(sdm_aggregation("sum", n_taxa = 0), "n_taxa")
  expect_error(sdm_aggregation("sum", n_taxa = 2.5), "n_taxa")
  expect_error(sdm_aggregation(""), "method")
  k <- sdm_spatial_key("h3", "h3", resolution = 5)
  expect_equal(k, list(column = "h3", scheme = "h3", resolution = 5L))
  expect_error(sdm_spatial_key("h3", "h3", resolution = -1), "resolution")
  expect_error(sdm_spatial_key(""), "column")
})

# areas ----
fx_orcid <- "https://orcid.org/0000-0002-1825-0097"

# the message of an error on one line, whatever the width it was wrapped to
msg_of <- function(expr) gsub("\\s+", " ", cli::ansi_strip(conditionMessage(tryCatch(expr, error = identity))))

test_that("Area Object: roles are required and stay an array; the other keys are optional", {
  a <- sdm_area("mask")
  expect_equal(a, list(roles = list("mask")))
  expect_equal(sdm_to_json(a, pretty = FALSE), '{"roles":["mask"]}')
  full <- sdm_area(c("background", "mask"), "Marine realms with a record", "Realms that hold a record.",
                   "marine_realms", "https://example.org/places", c("marine_realms:3", "marine_realms:11"),
                   href = "https://example.org/places/marine_realms.parquet", citation = "Example et al. (2020).")
  expect_named(full, c("roles", "title", "description", "scheme", "gazetteer", "ids", "href", "citation"))
  expect_equal(full$roles, list("background", "mask"))
  expect_equal(sdm_area("mask", scheme = "iucn_range", asset = "range")$asset, "range")
  expect_error(sdm_area(), "roles")
  expect_error(sdm_area(character()), "at least one role")
  expect_error(sdm_area(""), "at least one role")
  expect_error(sdm_area(NA_character_), "at least one role")
  expect_error(sdm_area(1), "at least one role")
  # the schema checks the rest
  expect_error(sdm_area("mask", title = ""), "title", class = "sdm_invalid")
  expect_error(sdm_area("mask", gazetteer = 3), "gazetteer", class = "sdm_invalid")
})

test_that("Area Object: ids are strings or whole numbers, each kept as what it is, and stay an array", {
  expect_identical(sdm_area("mask", ids = c("fao:21", "fao:27"))$ids, list("fao:21", "fao:27"))
  expect_identical(sdm_area("mask", ids = c(a = 3, b = 11))$ids, list(3L, 11L))
  mixed <- sdm_area("mask", gazetteer = "https://example.org/places", ids = list("marine_realms:3", 11))
  expect_identical(mixed$ids, list("marine_realms:3", 11L))
  expect_match(sdm_to_json(mixed, pretty = FALSE), '"ids":["marine_realms:3",11]', fixed = TRUE)
  expect_match(sdm_to_json(sdm_area("mask", ids = 3), pretty = FALSE), '"ids":[3]', fixed = TRUE)
  expect_match(sdm_to_json(sdm_area("mask", ids = "fao:21"), pretty = FALSE), '"ids":["fao:21"]', fixed = TRUE)
  # jsonlite alone writes the same arrays, as the object holds lists
  expect_equal(as.character(jsonlite::toJSON(sdm_area("mask", ids = 3), auto_unbox = TRUE)), '{"roles":["mask"],"ids":[3]}')
  # an identifier too large for an R integer is still written as a whole number
  expect_match(sdm_to_json(sdm_area("mask", ids = 1e10), pretty = FALSE), '"ids":[10000000000]', fixed = TRUE)
  expect_error(sdm_area("mask", ids = 1.5), "strings or whole numbers")
  expect_error(sdm_area("mask", ids = TRUE), "strings or whole numbers")
  expect_error(sdm_area("mask", ids = c("a", NA)), "strings or whole numbers")
  expect_error(sdm_area("mask", ids = character()), "strings or whole numbers")
  expect_error(sdm_area("mask", ids = list(c("a", "b"))), "strings or whole numbers")
})

# reviews ----
test_that("Reviewer Object: name, id, affiliation, at least one of them", {
  r <- sdm_reviewer("Josiah Carberry", fx_orcid, "Example Marine Institute")
  expect_equal(r, list(name = "Josiah Carberry", id = fx_orcid, affiliation = "Example Marine Institute"))
  expect_equal(sdm_reviewer(id = "https://example.org/reviewers/r-0042"), list(id = "https://example.org/reviewers/r-0042"))
  expect_equal(sdm_reviewer(affiliation = "Example Marine Institute"), list(affiliation = "Example Marine Institute"))
  expect_error(sdm_reviewer(), "at least one of `name`, `id` and `affiliation`")
  expect_error(sdm_reviewer(name = ""), "one non-empty string")
  expect_error(sdm_reviewer(name = c("A", "B")), "one non-empty string")
})

test_that("Reviewer Object: an @ in any field is refused, and the error says what to use instead", {
  mail <- "reviewer@example.org"
  for (args in list(list(name = mail), list(name = "Josiah Carberry", affiliation = paste("Example Marine Institute,", mail)),
                    list(id = mail), list(id = paste0("mailto:", mail)), list(id = paste0("https://reviewer@example.org/me")))) {
    e <- tryCatch(do.call(sdm_reviewer, args), error = identity)
    expect_true(inherits(e, "sdm_contact_detail") && inherits(e, "sdm_invalid"))
    msg <- msg_of(stop(e))
    expect_match(msg, "holds an `@`", fixed = TRUE)
    expect_match(msg, "an ORCID iD (<https://orcid.org/0000-0002-1825-0097>), an OceanExpert profile URL", fixed = TRUE)
    expect_match(msg, "keep email addresses and other contact details out of the record", fixed = TRUE)
    # the contact detail itself is not repeated in the message
    expect_false(grepl(mail, msg, fixed = TRUE))
    expect_true(e$field %in% c("name", "id", "affiliation"))
  }
  expect_equal(tryCatch(sdm_reviewer("Josiah Carberry", fx_orcid, "info@example.org"), error = function(e) e$field), "affiliation")
})

test_that("Reviewer Object: id is an http(s) URL; a bare ORCID iD is told how to be one", {
  expect_equal(sdm_reviewer(id = "http://example.org/reviewers/7")$id, "http://example.org/reviewers/7")
  for (id in c("r-0042", "orcid.org/0000-0002-1825-0097", "ftp://example.org/r", "https://example.org/a b", "https://")) {
    expect_error(sdm_reviewer(id = id), "must be an `http(s)` URL", fixed = TRUE, class = "sdm_contact_detail")
  }
  msg <- msg_of(sdm_reviewer(id = "0000-0002-1825-0097"))
  expect_match(msg, "Write the ORCID iD as a URL: https://orcid.org/0000-0002-1825-0097", fixed = TRUE)
  expect_match(msg, "OceanExpert profile URL", fixed = TRUE)
})

test_that("Review Object: reviewer and date are required; the reviewer stays an object", {
  r <- sdm_review(sdm_reviewer("Josiah Carberry", fx_orcid), date = "2026-11-20", rating = 4,
                  comment = "Core range is right.", version = 7)
  expect_named(r, c("reviewer", "date", "rating", "comment", "version"))
  expect_identical(r$rating, 4L)
  expect_identical(r$version, "7")
  expect_equal(sdm_to_json(r, pretty = FALSE),
               paste0('{"reviewer":{"name":"Josiah Carberry","id":"', fx_orcid, '"},"date":"2026-11-20","rating":4,',
                      '"comment":"Core range is right.","version":"7"}'))
  # a reviewer with one field is still an object
  expect_match(sdm_to_json(sdm_review("Josiah Carberry", "2026-11-20"), pretty = FALSE), '"reviewer":{"name":"Josiah Carberry"}', fixed = TRUE)
  # one string is the id when it is a URL, the name otherwise
  expect_equal(sdm_review(fx_orcid, "2026-11-20")$reviewer, list(id = fx_orcid))
  expect_equal(sdm_review("Josiah Carberry", "2026-11-20")$reviewer, list(name = "Josiah Carberry"))
  # a review that only says the surface was looked at
  expect_named(sdm_review(sdm_reviewer(id = "https://example.org/reviewers/r-0042"), "2026-11-21"), c("reviewer", "date"))
  expect_error(sdm_review(), "`reviewer` is needed")
  expect_error(sdm_review(list()), "at least one of")
  expect_error(sdm_review(c("A", "B")), "one string")
  expect_error(sdm_review("reviewer@example.org"), class = "sdm_contact_detail")
  expect_error(sdm_review(list(name = "Josiah Carberry", phone = "555 0100")), "phone is not a field of a reviewer", class = "sdm_contact_detail")
  expect_error(sdm_review("Josiah Carberry", comment = 3), "comment", class = "sdm_invalid")
})

test_that("Review Object: date is a Date, a POSIXct or text, written as YYYY-MM-DD; default today", {
  day <- function(x) sdm_review("Josiah Carberry", date = x)$date
  expect_identical(day(as.Date("2026-11-20")), "2026-11-20")
  expect_identical(day("2026-11-20"), "2026-11-20")
  expect_identical(day(" 2026-11-20 "), "2026-11-20")
  # a date-time gives its day: of a POSIXct in its own time zone, of text as it is written
  expect_identical(day(as.POSIXct("2026-11-20 23:30:00", tz = "America/Los_Angeles")), "2026-11-20")
  expect_identical(day(as.POSIXct("2026-11-20 00:30:00", tz = "UTC")), "2026-11-20")
  expect_identical(day(as.POSIXlt("2026-11-20 12:00:00", tz = "UTC")), "2026-11-20")
  expect_identical(day("2026-11-21T09:30:00Z"), "2026-11-21")
  expect_identical(sdm_review("Josiah Carberry")$date, format(Sys.Date(), "%Y-%m-%d"))
  for (bad in list("20 Nov 2026", "2026-11", "20261120", 20261120, NA, as.Date(NA), c("2026-11-20", "2026-11-21"), NULL)) {
    expect_error(sdm_review("Josiah Carberry", date = bad), "`date` must be one day")
  }
  expect_error(day("2026-02-30"), "not a day of the calendar")
  expect_error(day("2026-13-01"), "not a day of the calendar")
})

test_that("Review Object: rating is a whole number from 1 to 5", {
  for (k in 1:5) expect_identical(sdm_review("Josiah Carberry", "2026-11-20", rating = k)$rating, k)
  expect_identical(sdm_review("Josiah Carberry", "2026-11-20", rating = 3.0)$rating, 3L)
  for (bad in list(0, 6, 4.5, -1, "4", NA, c(3, 4), TRUE)) {
    expect_error(sdm_review("Josiah Carberry", "2026-11-20", rating = bad), "`rating` must be a whole number from 1 to 5")
  }
})

# areas and reviews in the block ----
test_that("sdm_props takes one area or review, or a list of them, and writes arrays either way", {
  area   <- sdm_area("mask", scheme = "fao_areas", gazetteer = "https://example.org/places", ids = "fao:21")
  review <- sdm_review(sdm_reviewer("Josiah Carberry", fx_orcid), "2026-11-20", rating = 4)
  one    <- sdm_props("probability", "gam", "x", areas = area, reviews = review)
  expect_equal(one[["sdm:areas"]], list(area))
  expect_equal(one[["sdm:reviews"]], list(review))
  j <- sdm_to_json(one, pretty = FALSE)
  expect_match(j, '"sdm:areas":[{"roles":["mask"],"scheme":"fao_areas","gazetteer":"https://example.org/places","ids":["fao:21"]}]', fixed = TRUE)
  expect_match(j, paste0('"sdm:reviews":[{"reviewer":{"name":"Josiah Carberry","id":"', fx_orcid, '"},"date":"2026-11-20","rating":4}]'), fixed = TRUE)
  # jsonlite alone writes the same arrays
  expect_match(as.character(jsonlite::toJSON(one, auto_unbox = TRUE)), '"sdm:areas":[{"roles":["mask"]', fixed = TRUE)
  two <- sdm_props("probability", "gam", "x", areas = list(bg = sdm_area("background", asset = "realms"), area),
                   reviews = list(review, sdm_review("https://example.org/reviewers/r-0042", "2026-11-21")))
  expect_length(two[["sdm:areas"]], 2)
  expect_null(names(two[["sdm:areas"]]))
  expect_length(two[["sdm:reviews"]], 2)
  # the fields sit where the specification lists them: after the evaluation, before the query
  full <- sdm_props("probability", "gam", "x", evaluation = sdm_evaluation(notes = "n"), sql_template = "select 1", areas = area, reviews = review)
  expect_equal(tail(names(full), 4), c("sdm:evaluation", "sdm:areas", "sdm:reviews", "sdm:sql_template"))
  expect_true(sdm_validate(fx_item(props = two, assets = list(
    data = sdm_asset("https://example.org/sdm/p.tif"), realms = sdm_asset("https://example.org/sdm/realms.parquet", roles = "area"))))$ok)
})

test_that("sdm_props checks areas and reviews built by hand: the schema, and the contact rule in words", {
  expect_error(sdm_props("probability", "gam", "x", areas = list(title = "no roles")), "roles", class = "sdm_invalid")
  expect_error(sdm_props("probability", "gam", "x", areas = list(roles = "mask", geometry = list(type = "Point"))), "geometry", class = "sdm_invalid")
  expect_error(sdm_props("probability", "gam", "x", areas = "mask"), "one sdm_area\\(\\) object or a list of them")
  expect_error(sdm_props("probability", "gam", "x", reviews = "fine"), "one sdm_review\\(\\) object or a list of them")
  expect_error(sdm_props("probability", "gam", "x", reviews = list(reviewer = list(name = "Josiah Carberry"))), "date", class = "sdm_invalid")
  expect_error(sdm_props("probability", "gam", "x", reviews = list(reviewer = list(name = "Josiah Carberry"), date = "2026-11-20", rating = 4.5)),
               "rating", class = "sdm_invalid")
  by_hand <- list(reviewer = list(name = "reviewer@example.org"), date = "2026-11-20")
  expect_error(sdm_props("probability", "gam", "x", reviews = by_hand), class = "sdm_contact_detail")
  # check = FALSE skips the schema, never the contact rule
  expect_error(sdm_props("probability", "gam", "x", reviews = by_hand, check = FALSE), class = "sdm_contact_detail")
  expect_silent(sdm_props("probability", "gam", "x", areas = list(title = "no roles"), check = FALSE))
  # a date-time written by hand is valid, as the specification allows it
  expect_silent(sdm_props("probability", "gam", "x", reviews = list(reviewer = list(id = fx_orcid), date = "2026-11-21T09:30:00Z")))
})

test_that("areas and reviews came with 1.1.0: a 1.0.0 block refuses them", {
  expect_error(sdm_props("suitability", "gam", "x", areas = sdm_area("mask"), version = "1.0.0"), "sdm:areas")
  expect_error(sdm_props("suitability", "gam", "x", reviews = sdm_review("Josiah Carberry", "2026-11-20"), version = "1.0.0"), "sdm:reviews")
})

# regression: a paleo period has no representation in the specification ----
test_that("env_datetime refuses a year before 0001 or after 9999 instead of writing it", {
  paleo <- list(c(-21000, -21000), c(-21000, 1950), c(0, 100), c(1950, 12000), c("-21000", "1950"),
                c("-021000-01-01T00:00:00Z", "1950"), c("+12000-01-01", NA), c("0000", "1950"), c("21000", NA))
  for (ed in paleo) {
    cond <- tryCatch(sdm_props("suitability", "maxent", "x", env_datetime = ed), error = function(e) e)
    expect_s3_class(cond, "sdm_no_representation")
    expect_s3_class(cond, "sdm_invalid")
    expect_match(conditionMessage(cond), "the specification has no representation for a year before 0001 or after 9999", fixed = TRUE)
    expect_match(conditionMessage(cond), "Leave `env_datetime` unset", fixed = TRUE)
  }
  expect_equal(tryCatch(sdm_props("suitability", "maxent", "x", env_datetime = c(-21000, 1950)), error = function(e) e)$value, "-21000")
  # it is refused without the schema check too: nothing unreadable is ever returned
  expect_error(sdm_props("suitability", "maxent", "x", env_datetime = c(-21000, -21000), check = FALSE), class = "sdm_no_representation")
  # a Date before year 1
  old <- structure(-800000, class = "Date")
  expect_error(sdm_props("suitability", "maxent", "x", env_datetime = list(old, NA)), class = "sdm_no_representation")
  # text that is no date-time at all is refused as such
  expect_error(sdm_props("suitability", "maxent", "x", env_datetime = c("21 ka BP", "present")), "is not an RFC 3339 date-time")
  expect_error(sdm_props("suitability", "maxent", "x", env_datetime = c(2019.5, 2020)), "is not a year")
})

test_that("an rmm with paleo years is refused with the way out, and env_datetime = NULL leaves the field unset", {
  rmm <- list(authorship = list(names = "Example Marine Institute"),
              data = list(occurrence = list(taxon = "Gadus morhua"), environment = list(yearMin = -21000, yearMax = -21000)),
              model = list(algorithms = "maxnet"))
  cond <- tryCatch(sdm_from_rmm(rmm), error = function(e) e)
  expect_s3_class(cond, "sdm_no_representation")
  expect_match(conditionMessage(cond), "-21000", fixed = TRUE)
  expect_match(conditionMessage(cond), "pass `env_datetime = NULL`", fixed = TRUE)
  p <- sdm_from_rmm(rmm, env_datetime = NULL)
  expect_false("sdm:env_datetime" %in% names(p))
  expect_equal(p[["sdm:method"]], "maxent")
})

# check = FALSE and version ----
test_that("check = FALSE returns the block as built, without the schema check", {
  expect_error(sdm_props("abundance", "gam", "x"), class = "sdm_invalid")
  p <- sdm_props("abundance", "gam", "x", value_range = c(0, 1, 2), check = FALSE)
  expect_equal(p[["sdm:response_type"]], "abundance")
  expect_equal(unclass(p[["sdm:value_range"]]), c(0, 1, 2))
  # the document is then judged as a whole
  expect_false(sdm_validate(utils::modifyList(fx_item(), list(properties = p)))$ok)
  expect_error(sdm_props("density", "gam", "x", check = NA), "is.na")
  expect_equal(sdm_taxon("Gadus morhua", redlist_code = "ZZ", check = FALSE)$redlist_code, "ZZ")
})

test_that("version = '1.0.0' gives the checks of 1.0.0 on the block and the Taxon Object", {
  # richness and the Predictor Object came with 1.1.0
  expect_equal(sdm_props("richness", "derived_merge", "x")[["sdm:response_type"]], "richness")
  expect_error(sdm_props("richness", "derived_merge", "x", version = "1.0.0"), "response_type: must be one of", class = "sdm_invalid")
  expect_error(sdm_props("density", "gam", "x", predictors = list(sdm_predictor("depth")), version = "1.0.0"), class = "sdm_invalid")
  expect_equal(sdm_props("density", "gam", "x", predictors = "depth", version = "1.0.0")[["sdm:predictors"]], list("depth"))
  expect_equal(sdm_taxon("Gadus morhua", version = "1.0.0")$scientific_name, "Gadus morhua")
  expect_error(sdm_props("density", "gam", "x", version = "2.0.0"), "released version of the SDM extension: 1.1.0 or 1.0.0")
  expect_error(sdm_taxon("Gadus morhua", version = "0.9"), "released version")
})

# rmms ----
rmm_fx <- list(
  authorship = list(names = "Example Marine Institute"),
  data = list(
    occurrence  = list(taxon = "Bassaricyon_alleni", sources = "gbif", presenceSampleSize = 42),
    environment = list(variableNames = c("bio1", "bio12"), yearMin = 1970, yearMax = 2000)),
  model = list(algorithms = "maxnet", algorithm = list(maxent = list(clamping = TRUE, featureSet = "LQ")),
               partition = list(partitionRule = "block")),
  prediction = list(continuous = list(units = "cloglog", minVal = 0, maxVal = 1), binary = list(thresholdRule = "none")),
  assessment = list(trainingDataStats = list(AUC = 0.91, notes = "x"), testingDataStats = list(AUC = 0.84, TSS = NA),
                    evaluationDataStats = list(AUC = 0.8)))

test_that("an rmms list maps to the sdm: block", {
  p <- sdm_from_rmm(rmm_fx)
  expect_equal(p[["sdm:response_type"]], "suitability")
  expect_equal(p[["sdm:method"]], "maxent")
  expect_equal(p[["sdm:source_authority"]], "Example Marine Institute")
  expect_equal(p[["sdm:taxon"]]$scientific_name, "Bassaricyon alleni")
  expect_equal(unlist(p[["sdm:predictors"]]), c("bio1", "bio12"))
  expect_identical(unclass(p[["sdm:env_datetime"]]), c("1970-01-01T00:00:00Z", "2000-12-31T23:59:59Z"))
  expect_equal(p[["sdm:value_unit"]], "cloglog")
  expect_equal(unclass(p[["sdm:value_range"]]), c(0, 1))
  expect_match(p[["sdm:method_detail"]], "algorithm maxnet; clamping TRUE, featureSet LQ; partition block")
  m <- p[["sdm:evaluation"]]$metrics
  expect_equal(vapply(m, `[[`, "", "partition"), c("train", "validation", "test"))
  expect_equal(vapply(m, `[[`, 0, "value"), c(0.91, 0.84, 0.8))
  expect_true(sdm_validate(fx_item(props = p))$ok)
})

# regression: sdm:value_range is the nominal domain, not the extrema an rmm records ----
test_that("value_range comes from the scale the prediction block names, never from minVal and maxVal", {
  rmm <- function(prediction) list(authorship = list(names = "x"), data = list(occurrence = list(taxon = "Gadus morhua")),
                                   model = list(algorithms = "maxnet"), prediction = prediction)
  # extrema recorded at the occurrence points, as some tools do: not a domain
  at_occs <- sdm_from_rmm(rmm(list(continuous = list(minVal = 0.31, maxVal = 0.87))))
  expect_false("sdm:value_range" %in% names(at_occs))
  # the scale is named in units, or in the notes
  expect_equal(unclass(sdm_from_rmm(rmm(list(continuous = list(units = "cloglog", minVal = 0.31, maxVal = 0.87))))[["sdm:value_range"]]), c(0, 1))
  expect_equal(unclass(sdm_from_rmm(rmm(list(notes = "logistic", continuous = list(minVal = 0.2, maxVal = 0.6))))[["sdm:value_range"]]), c(0, 1))
  expect_equal(unclass(sdm_from_rmm(rmm(list(continuous = list(units = "Probability of presence"))))[["sdm:value_range"]]), c(0, 1))
  # an unbounded scale, or none: unset
  expect_false("sdm:value_range" %in% names(sdm_from_rmm(rmm(list(notes = "raw", continuous = list(minVal = 0, maxVal = 0.004))))))
  expect_false("sdm:value_range" %in% names(sdm_from_rmm(rmm(list(continuous = list(units = "relative occurrence rate"))))))
  expect_false("sdm:value_range" %in% names(sdm_from_rmm(rmm(NULL))))
  # a note that only mentions a scale does not set it
  expect_false("sdm:value_range" %in% names(sdm_from_rmm(rmm(list(notes = "not a probability; see the logistic variant")))))
  # a thresholded prediction is 0 or 1; an argument takes precedence
  expect_equal(unclass(sdm_from_rmm(rmm(list(binary = list(thresholdRule = "p10"))))[["sdm:value_range"]]), c(0, 1))
  expect_equal(unclass(sdm_from_rmm(rmm(list(notes = "raw")), value_range = c(0, 100))[["sdm:value_range"]]), c(0, 100))
})

test_that("a thresholded rmm is a range; arguments override; a missing authority is asked for", {
  thr <- rmm_fx
  thr$prediction$binary <- list(thresholdRule = "p10", thresholdSet = 0.31)
  p <- sdm_from_rmm(thr)
  expect_equal(p[["sdm:response_type"]], "range")
  expect_match(p[["sdm:method_detail"]], "threshold p10 0.31")
  expect_equal(unclass(p[["sdm:value_range"]]), c(0, 1))
  q <- sdm_from_rmm(rmm_fx, source_authority = "Someone else", temporal_interval = "annual", method = "maxent_tuned")
  expect_equal(q[["sdm:source_authority"]], "Someone else")
  expect_equal(q[["sdm:temporal_interval"]], "annual")
  expect_equal(q[["sdm:method"]], "maxent_tuned")
  bare <- list(model = list(algorithms = "BIOCLIM"))
  expect_error(sdm_from_rmm(bare), "source_authority")
  expect_equal(sdm_from_rmm(bare, "x")[["sdm:method"]], "env_envelope")
  two <- rmm_fx
  two$data$occurrence$taxon <- c("A a", "B b")
  expect_length(sdm_from_rmm(two)[["sdm:taxa"]], 2)
})

test_that("a rangeModelMetadata template maps without error", {
  skip_if_not_installed("rangeModelMetadata")
  rmm <- rangeModelMetadata::rmmTemplate(family = "base")
  rmm$data$occurrence$taxon <- "Gadus morhua"
  rmm$model$algorithms <- "maxnet"
  p <- sdm_from_rmm(rmm, source_authority = "Example Marine Institute")
  expect_equal(p[["sdm:taxon"]]$scientific_name, "Gadus morhua")
  expect_equal(p[["sdm:method"]], "maxent")
})
