# checks shared by the constructors ----

# a released version of the extension, as the constructors take it
check_version <- function(version) {
  if (!is_string(version) || !version %in% sdm_versions()) {
    stop("`version` must be a released version of the SDM extension: ", paste(sdm_versions(), collapse = " or "), call. = FALSE)
  }
  version
}

# validate a set of sdm fields against the bundled schema by placing them where the schema
# looks: item properties (the four required fields are then enforced) or an asset (any single
# field is allowed). stops with every problem found.
check_fields <- function(fields, where = c("asset", "properties"), version = "1.1.0", what = "sdm fields") {
  where <- match.arg(where)
  key   <- paste0("sdm-", version)
  doc   <- list(
    type            = "Feature",
    stac_extensions = list(sdm_extension(version)),
    properties      = stats::setNames(list(), character()),
    assets          = stats::setNames(list(), character()))
  if (where == "properties") {
    doc$properties <- fields
    prefix         <- "/properties"
  } else {
    # the four required fields go in the properties so that only the asset is under test
    doc$properties <- list(`sdm:response_type` = "occurrence", `sdm:method` = "x",
                           `sdm:source_authority` = "x", `sdm:temporal_interval` = "static")
    doc$assets     <- list(x = fields)
    prefix         <- "/assets/x"
  }
  errors <- schema_errors(sdm_to_json(doc, pretty = FALSE), key, doc)
  if (nrow(errors)) {
    at <- substring(errors$pointer, nchar(prefix) + 2)
    cli::cli_abort(c(
      "Invalid {what} (SDM extension {version}):",
      stats::setNames(paste0(ifelse(nzchar(at), paste0(at, ": "), ""), errors$message), rep("x", nrow(errors)))),
      class = "sdm_invalid", call = NULL)
  }
  invisible(fields)
}

# names without a namespace get the sdm: prefix; namespaced names pass through
sdm_names <- function(x) {
  n <- names(x)
  if (length(x) && (is.null(n) || any(!nzchar(n)))) stop("every extra field must be named.", call. = FALSE)
  names(x) <- ifelse(grepl(":", n, fixed = TRUE), n, paste0("sdm:", n))
  x
}

# a date-time as rfc 3339 text; NA and NULL become json null
as_datetime <- function(x, end = FALSE) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) return(NULL)
  if (inherits(x, "POSIXt")) return(format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  if (inherits(x, "Date")) return(paste0(format(x, "%Y-%m-%d"), if (end) "T23:59:59Z" else "T00:00:00Z"))
  x <- as.character(x)
  if (grepl("^[0-9]{4}$", x)) return(paste0(x, if (end) "-12-31T23:59:59Z" else "-01-01T00:00:00Z"))
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) return(paste0(x, if (end) "T23:59:59Z" else "T00:00:00Z"))
  x
}

# one end of sdm:env_datetime as rfc 3339 text; NA_character_ for an open end. the field holds
# rfc 3339 date-times, whose years run from 0001 to 9999: a year outside of that (a paleo or
# deep-time period, such as -21000 for the last glacial maximum) has no representation in the
# specification, and is refused instead of being written as text no reader can parse.
RFC3339 <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}[Tt][0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]+)?([Zz]|[+-][0-9]{2}:[0-9]{2})$"
as_env_datetime <- function(x, end = FALSE) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) return(NA_character_)
  stopifnot("each end of `env_datetime` is one value" = length(x) == 1)
  if (inherits(x, c("Date", "POSIXt"))) {
    year <- as.POSIXlt(x, tz = "UTC")$year + 1900
    if (year < 1 || year > 9999) stop_no_datetime(format(x))
  } else if (is.numeric(x)) {
    if (x != round(x)) stop("`env_datetime` ", x, " is not a year: give a whole year, a date or an RFC 3339 date-time.", call. = FALSE)
    if (x < 1 || x > 9999) stop_no_datetime(format(x, scientific = FALSE))
    x <- sprintf("%04d", as.integer(x))
  } else {
    x <- trimws(as.character(x))
    # a signed year, a year of five digits or more, or the year 0000
    if (grepl("^[+-][0-9]", x) || grepl("^[0-9]{5,}(-|$)", x) || grepl("^0+(-|$)", x)) stop_no_datetime(x)
    if (grepl("^[0-9]{1,4}$", x)) x <- sprintf("%04d", as.integer(x))
  }
  out <- as_datetime(x, end = end)
  if (!grepl(RFC3339, out)) {
    stop("`env_datetime` '", out, "' is not an RFC 3339 date-time: give a year, a date (YYYY-MM-DD), ",
         "a date-time such as 2019-01-01T00:00:00Z, or NA for an open end.", call. = FALSE)
  }
  out
}

stop_no_datetime <- function(value, hint = NULL) {
  cli::cli_abort(c(
    "{.arg env_datetime} {.val {value}}: the specification has no representation for a year before 0001 or after 9999.",
    "i" = "{.field sdm:env_datetime} holds RFC 3339 date-times, which cannot express a paleo or deep-time period.",
    "i" = "Leave {.arg env_datetime} unset and name the period in {.arg method_detail} and in the ODMAP or RMMS record.",
    hint),
    class = c("sdm_no_representation", "sdm_invalid"), value = value, call = NULL)
}

# constructors ----

#' Build the `sdm:` block of an Item or a Collection
#'
#' Assembles the fields of the SDM extension from plain arguments and checks them against the
#' bundled JSON Schema, so that a wrong value fails here and not at publication.
#'
#' @param response_type what the per-cell value represents; see `sdm_vocab("response_type")`
#' @param method modeling approach (open vocabulary), e.g. `"gam"`, `"maxent"`, `"env_envelope"`,
#'   `"expert_range_polygon"`, `"density_surface_model"`, `"derived_merge"`
#' @param source_authority originating authority or provider (open vocabulary)
#' @param temporal_interval length of the period one surface represents; see
#'   `sdm_vocab("temporal_interval")`
#' @param value_unit unit of the value, e.g. `"unitless"`, `"percent"`, `"animals_km2"`, `"species"`
#' @param value_range nominal `c(min, max)` domain of the value
#' @param method_detail free text on algorithm settings or the merge rule
#' @param derived_from identifiers of the contributing datasets of a derived product
#' @param predictors character vector of predictor names, or a list of [sdm_predictor()] objects
#'   (and names)
#' @param env_datetime `c(start, end)` vintage of the environmental layers: RFC 3339 strings,
#'   `Date`s, `POSIXct`s or years (0001 to 9999); `NA` for an open end. A year outside of that
#'   range (a paleo period such as `-21000`) is refused with an error of class
#'   `sdm_no_representation`: the specification has no representation for it. The field is
#'   returned as a character vector of length two (`NA` for an open end) wrapped in `I()`, which
#'   both [sdm_to_json()] and `jsonlite::toJSON()` write as a JSON array (`NA` as `null`).
#' @param climatological `TRUE` when the interval is a representative recurring period
#' @param month month `1`-`12` of the interval
#' @param season one of `sdm_vocab("season")`
#' @param taxon the predicted taxon: a scientific name or a [sdm_taxon()] object
#' @param taxa the taxa behind a multi-taxon surface: a character vector of scientific names or
#'   a list of [sdm_taxon()] objects; not together with `taxon`
#' @param aggregation a [sdm_aggregation()] object
#' @param evaluation a [sdm_evaluation()] object
#' @param sql_template parameterized query that retrieves the surface from a backing store
#' @param areas the areas that limited the model (`sdm:areas`): one [sdm_area()] object or a
#'   list of them. Since 1.1.0.
#' @param reviews expert reviews of the surface (`sdm:reviews`): one [sdm_review()] object or a
#'   list of them. Since 1.1.0.
#' @param ... further fields: a name without a namespace gets the `sdm:` prefix and is checked
#'   (the `sdm:` namespace is closed); a namespaced name such as `"myapp:review_status"` passes
#'   through
#' @param version version of the extension to check against: `"1.1.0"` (default) or `"1.0.0"`.
#'   Pass the same one as `sdm_version` to [sdm_item()] and [sdm_collection()].
#' @param check whether to check the block against the JSON Schema of `version` (default
#'   `TRUE`). With `FALSE` the block is returned as built, for a caller that validates the whole
#'   document later with [sdm_validate()]; an `env_datetime` that cannot be written and a
#'   reviewer with a contact detail are refused either way.
#' @return a named list of `sdm:` fields, ready for [sdm_item()] or [sdm_collection()]
#' @examples
#' sdm_props("probability", "gam", "Example Marine Institute", "annual",
#'   value_range  = c(0, 1),
#'   taxon        = sdm_taxon("Gadus morhua", "Atlantic cod", authorities = c(worms = 126436)),
#'   predictors   = list(sdm_predictor("depth", unit = "m", temporal = "static"), "salinity"),
#'   env_datetime = c(2019, 2019),
#'   evaluation   = sdm_evaluation(sdm_metric("auc", 0.88, "cv")),
#'   areas        = sdm_area("mask", scheme = "fao_areas",
#'     gazetteer = "https://example.org/places", ids = c("fao:21", "fao:27")),
#'   reviews      = sdm_review(
#'     sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097"),
#'     date = "2026-11-20", rating = 4))
#' @export
#' @concept describe
sdm_props <- function(response_type, method, source_authority, temporal_interval = "static",
                      value_unit = NULL, value_range = NULL, method_detail = NULL,
                      derived_from = NULL, predictors = NULL, env_datetime = NULL,
                      climatological = NULL, month = NULL, season = NULL, taxon = NULL,
                      taxa = NULL, aggregation = NULL, evaluation = NULL, sql_template = NULL,
                      areas = NULL, reviews = NULL, ..., version = "1.1.0", check = TRUE) {
  version <- check_version(version)
  stopifnot(is.logical(check), length(check) == 1, !is.na(check))
  if (is.character(taxon)) taxon <- sdm_taxon(taxon, version = version, check = check)
  if (is.character(taxa)) taxa <- lapply(taxa, sdm_taxon, version = version, check = check)
  if (is.character(predictors)) predictors <- as.list(predictors)
  if (!is.null(env_datetime)) {
    stopifnot("`env_datetime` must have two entries: start and end" = length(env_datetime) == 2)
    env_datetime <- I(c(as_env_datetime(env_datetime[[1]]), as_env_datetime(env_datetime[[2]], end = TRUE)))
  }
  if (!is.null(month) && is.numeric(month) && all(month == round(month))) month <- as.integer(month)
  areas   <- as_objects(areas, "roles", "areas", "sdm_area()")
  reviews <- as_objects(reviews, "reviewer", "reviews", "sdm_review()")
  # the contact rule is said in words before the schema says it as a pattern
  for (r in reviews) if (is.list(r) && !is.null(r$reviewer)) check_reviewer(r$reviewer)
  props <- compact(list(
    `sdm:response_type`     = response_type,
    `sdm:value_unit`        = value_unit,
    `sdm:value_range`       = if (!is.null(value_range)) I(as.numeric(value_range)),
    `sdm:method`            = method,
    `sdm:method_detail`     = method_detail,
    `sdm:source_authority`  = source_authority,
    `sdm:derived_from`      = if (!is.null(derived_from)) as.list(as.character(derived_from)),
    `sdm:predictors`        = predictors,
    `sdm:temporal_interval` = temporal_interval,
    `sdm:climatological`    = climatological,
    `sdm:month`             = month,
    `sdm:season`            = season,
    `sdm:taxon`             = taxon,
    `sdm:taxa`              = taxa,
    `sdm:aggregation`       = aggregation,
    `sdm:evaluation`        = evaluation,
    `sdm:areas`             = areas,
    `sdm:reviews`           = reviews,
    `sdm:sql_template`      = sql_template))
  # a null inside env_datetime is an open end, so it is added after the nulls are dropped
  if (!is.null(env_datetime)) props[["sdm:env_datetime"]] <- env_datetime
  props <- c(props, sdm_names(list(...)))
  if (anyDuplicated(names(props))) {
    stop("field given twice: ", paste(unique(names(props)[duplicated(names(props))]), collapse = ", "), call. = FALSE)
  }
  if (!check) return(props)
  check_fields(props, "properties", version, "sdm: block")
  names_of <- vapply(props[["sdm:predictors"]] %||% list(), function(p) if (is.list(p)) p$name else p, character(1))
  if (anyDuplicated(names_of)) {
    stop("predictor names must be unique: ", paste(unique(names_of[duplicated(names_of)]), collapse = ", "), call. = FALSE)
  }
  props
}

#' Taxon Object
#'
#' @param scientific_name accepted scientific name
#' @param common_name common name
#' @param authorities identifiers keyed by authority (`worms`, `gbif`, `itis`, `iucn`, `botw`), as
#'   a named vector or list
#' @param group coarse group, e.g. `"fish"`, `"bird"`, `"mammal"`, `"reptile"`, `"invertebrate"`
#' @param redlist_code IUCN Red List code; see `sdm_vocab("redlist_code")`
#' @param version version of the extension to check against: `"1.1.0"` (default) or `"1.0.0"`
#' @param check whether to check the object against the JSON Schema of `version`
#' @return a named list
#' @examples
#' sdm_taxon("Gadus morhua", "Atlantic cod", c(worms = 126436, gbif = 2218468), "fish", "VU")
#' @export
#' @concept describe
sdm_taxon <- function(scientific_name, common_name = NULL, authorities = NULL, group = NULL,
                      redlist_code = NULL, version = "1.1.0", check = TRUE) {
  version <- check_version(version)
  if (!is.null(authorities)) {
    stopifnot("`authorities` must be named by authority" = !is.null(names(authorities)))
    authorities <- lapply(as.list(authorities), function(v) {
      if (is.numeric(v) && v == round(v)) as.integer(v) else v
    })
  }
  taxon <- compact(list(
    scientific_name = scientific_name,
    common_name     = common_name,
    group           = group,
    authorities     = authorities,
    redlist_code    = redlist_code))
  if (check) check_fields(list(`sdm:taxon` = taxon), version = version, what = "Taxon Object")
  taxon
}

#' Predictor Object
#'
#' One environmental predictor of the model and where its surface can be read.
#'
#' @param name short name, unique within `sdm:predictors`
#' @param title human-readable name
#' @param description free-text detail, such as source and processing
#' @param unit unit of the predictor values
#' @param temporal how the predictor relates to time; see `sdm_vocab("predictor_temporal")`
#' @param depth depth in metres below the surface, or a named level such as `"surface"`, `"bottom"`
#' @param importance overall importance in the model: a number, or `list(value =, metric =)`
#' @param importance_metric what `importance` measures (open vocabulary), e.g. `"permutation"`,
#'   `"contribution"`, `"deviance_explained"`, `"gain"`, `"shap"`
#' @param asset key of an asset in the same Item or Collection that holds the predictor surface
#' @param href link to an external STAC Item or Collection, or a file, that holds the surface
#' @param variable variable name when the source is a data cube
#' @return a named list
#' @examples
#' sdm_predictor("bottom_temperature", unit = "degC", temporal = "dynamic", depth = "bottom",
#'   importance = 0.37, importance_metric = "permutation")
#' @export
#' @concept describe
sdm_predictor <- function(name, title = NULL, description = NULL, unit = NULL, temporal = NULL,
                          depth = NULL, importance = NULL, importance_metric = NULL,
                          asset = NULL, href = NULL, variable = NULL) {
  if (!is.null(importance) && !is.list(importance)) {
    importance <- compact(list(value = importance, metric = importance_metric))
  }
  predictor <- compact(list(
    name        = name,
    title       = title,
    description = description,
    unit        = unit,
    temporal    = temporal,
    depth       = depth,
    importance  = importance,
    asset       = asset,
    href        = href,
    variable    = variable))
  check_fields(list(`sdm:predictors` = list(predictor)), what = "Predictor Object")
  predictor
}

#' Metric Object
#'
#' One named evaluation metric, for [sdm_evaluation()] and for the diagnostics bundle.
#'
#' @param name metric name (open vocabulary, lower case recommended): `"auc"`, `"tss"`, `"boyce"`,
#'   `"kappa"`, `"sensitivity"`, `"specificity"`, `"rmse"`, `"deviance_explained"`
#' @param value its value
#' @param partition data the metric was computed on (open vocabulary): `"train"`, `"validation"`,
#'   `"test"`, `"cv"`
#' @param threshold threshold on the predicted value used for a threshold-dependent metric
#' @return a named list
#' @examples
#' sdm_metric("tss", 0.61, partition = "cv", threshold = 0.35)
#' @export
#' @concept describe
sdm_metric <- function(name, value, partition = NULL, threshold = NULL) {
  metric <- compact(list(name = name, value = value, partition = partition, threshold = threshold))
  check_fields(list(`sdm:evaluation` = list(metrics = list(metric))), what = "Metric Object")
  metric
}

#' Evaluation Object
#'
#' A summary of model evaluation for catalog search and a headline in a viewer. Curves do not go
#' here: put them in a diagnostics bundle with [sdm_diagnostics()].
#'
#' @param ... [sdm_metric()] objects
#' @param metrics the metrics another way: a list of [sdm_metric()] objects, or a data frame with
#'   the columns `name`, `value` and optionally `partition`, `threshold`
#' @param notes free text on the evaluation and its known limits. A dated judgement of an expert,
#'   with a rating, goes in `sdm:reviews`: see [sdm_review()].
#' @return a named list
#' @examples
#' sdm_evaluation(
#'   sdm_metric("auc", 0.93, "train"),
#'   sdm_metric("auc", 0.88, "cv"),
#'   notes = "Cross-validation folds are 50 km spatial blocks.")
#' @export
#' @concept describe
sdm_evaluation <- function(..., metrics = NULL, notes = NULL) {
  metrics <- c(list(...), as_metrics(metrics))
  evaluation <- compact(list(metrics = if (length(metrics)) unname(metrics), notes = notes))
  check_fields(list(`sdm:evaluation` = evaluation), what = "Evaluation Object")
  evaluation
}

# metrics from a data frame or a list of metric objects
as_metrics <- function(metrics) {
  if (is.null(metrics)) return(list())
  if (is.data.frame(metrics)) {
    stopifnot("`metrics` needs the columns name and value" = all(c("name", "value") %in% names(metrics)))
    return(lapply(seq_len(nrow(metrics)), function(i) {
      opt <- function(col) if (col %in% names(metrics) && !is.na(metrics[[col]][i])) metrics[[col]][i]
      compact(list(name = as.character(metrics$name[i]), value = metrics$value[i],
                   partition = if (!is.null(opt("partition"))) as.character(opt("partition")),
                   threshold = opt("threshold")))
    }))
  }
  stopifnot("`metrics` must be a list of sdm_metric() objects or a data frame" = is.list(metrics))
  metrics
}

#' Aggregation Object
#'
#' How a multi-taxon value, such as species richness, was formed from per-taxon surfaces.
#'
#' @param method how the per-taxon surfaces were combined (open vocabulary): `"sum"`, `"mean"`,
#'   `"max"`, `"min"`, `"weighted_sum"`, `"weighted_mean"`
#' @param of the per-taxon quantity that was combined, preferably a response type
#' @param level taxonomic or thematic level that defines the set (open vocabulary): `"all"`,
#'   `"group"`, a rank such as `"family"`, or `"redlist"`
#' @param group name of the set at that level, e.g. `"shark"`, `"Cetacea"`, `"VU"`
#' @param n_taxa number of taxa combined
#' @return a named list
#' @examples
#' sdm_aggregation("sum", of = "probability", level = "group", group = "shark", n_taxa = 12)
#' @export
#' @concept describe
sdm_aggregation <- function(method = "sum", of = NULL, level = NULL, group = NULL, n_taxa = NULL) {
  if (is.numeric(n_taxa) && n_taxa == round(n_taxa)) n_taxa <- as.integer(n_taxa)
  aggregation <- compact(list(method = method, of = of, level = level, group = group, n_taxa = n_taxa))
  check_fields(list(`sdm:aggregation` = aggregation), what = "Aggregation Object")
  aggregation
}

#' Spatial Key Object
#'
#' Names the identifier column of a table that has no geometry column, because the geometry of
#' each cell or place is known elsewhere. [sdm_keyed_table()] builds it while writing the table.
#'
#' @param column name of the identifier column
#' @param scheme identifier scheme (open vocabulary): `"h3"` and `"s2"` (give `resolution`),
#'   `"places"` and `"grid"` (give `href`)
#' @param resolution for a discrete global grid: the resolution of the identifiers
#' @param href where the geometries live, when they cannot be computed from the identifier
#' @return a named list
#' @examples
#' sdm_spatial_key("h3", "h3", resolution = 5)
#' sdm_spatial_key("place_id", "places", href = "https://example.org/places/sanctuaries.parquet")
#' @export
#' @concept describe
sdm_spatial_key <- function(column, scheme = NULL, resolution = NULL, href = NULL) {
  if (is.numeric(resolution) && resolution == round(resolution)) resolution <- as.integer(resolution)
  key <- compact(list(column = column, scheme = scheme, resolution = resolution, href = href))
  check_fields(list(`sdm:spatial_key` = key), what = "Spatial Key Object")
  key
}

# areas and reviews ----

# one object or a list of them, as the unnamed list a json array is written from. `key` is the
# required key of the object, which tells one object from a named list of objects.
as_objects <- function(x, key, arg, maker) {
  if (is.null(x)) return(NULL)
  if (!is.list(x) || is.data.frame(x)) {
    stop("`", arg, "` must be one ", maker, " object or a list of them.", call. = FALSE)
  }
  one <- !is.null(names(x)) && (key %in% names(x) || !all(vapply(x, is.list, logical(1))))
  if (one) list(x) else unname(x)
}

# identifiers of areas in a gazetteer: strings and whole numbers, each kept as what it is
as_area_ids <- function(ids) {
  if (is.null(ids)) return(NULL)
  if (is.factor(ids)) ids <- as.character(ids)
  bad <- "`ids` must be strings or whole numbers: the identifiers of the areas in the gazetteer."
  if (!length(ids) || !(is.atomic(ids) || is.list(ids))) stop(bad, call. = FALSE)
  lapply(unname(as.list(ids)), function(v) {
    if (length(v) != 1 || is.na(v)) stop(bad, call. = FALSE)
    if (is.character(v)) return(v)
    if (is.numeric(v) && v == round(v)) return(if (abs(v) <= .Machine$integer.max) as.integer(v) else v)
    stop(bad, call. = FALSE)
  })
}

#' Area Object
#'
#' One area that limited the model, for `sdm:areas`: where background or pseudo-absence points
#' were drawn (role `background`), or where the predicted surface is kept (role `mask`). With
#' it a reader does not take "no value here" for "not suitable here".
#'
#' Give the geometry in a form a client can fetch: `gazetteer` with `ids` when the areas are
#' entries of a gazetteer (preferred: the same identifiers then mean the same polygons in every
#' catalog), otherwise `asset` (the key of an asset with role `area`) or `href`.
#' [sdm_validate()] advises when an area has none of them.
#'
#' @param roles what the area was used for (open vocabulary), one or more of `"background"`
#'   (background or pseudo-absence points were drawn inside it) and `"mask"` (the predicted
#'   surface is kept only inside it)
#' @param title name of the area or of the set of areas
#' @param description how the area was chosen or made, e.g. the regions that hold at least one
#'   record, or a buffer distance
#' @param scheme the set of areas it comes from (open vocabulary): `"marine_realms"`,
#'   `"fao_areas"`, `"iucn_range"`, `"worms_distribution"`, `"eez"`, `"lme"`, `"meow"`, and for
#'   areas computed from the records `"buffer"`, `"convex_hull"`
#' @param gazetteer URL of the gazetteer in which `ids` resolve to geometries
#' @param ids identifiers of the areas within the gazetteer: a character vector, whole numbers
#'   (written as integers), or a list that mixes the two
#' @param asset key of an asset in the same Item or Collection, with role `"area"`, that holds
#'   the geometry
#' @param href URL of the geometry, or of the dataset it was taken from
#' @param citation reference for the set of areas, with its DOI where there is one
#' @return a named list; `roles` and `ids` are lists, so that they are written as JSON arrays
#'   whatever their length
#' @examples
#' sdm_area(c("background", "mask"), title = "Marine realms that hold at least one record",
#'   scheme = "marine_realms", gazetteer = "https://example.org/places",
#'   ids = c("marine_realms:3", "marine_realms:11"))
#' sdm_area("mask", scheme = "iucn_range", asset = "range")
#' @seealso [sdm_add_area()] to add one to an Item that exists
#' @export
#' @concept describe
sdm_area <- function(roles, title = NULL, description = NULL, scheme = NULL, gazetteer = NULL,
                     ids = NULL, asset = NULL, href = NULL, citation = NULL) {
  if (missing(roles) || !is.character(roles) || !length(roles) || anyNA(roles) || any(!nzchar(roles))) {
    stop("`roles` must name at least one role of the area, e.g. \"background\" or \"mask\".", call. = FALSE)
  }
  area <- compact(list(
    roles       = as.list(unname(roles)),
    title       = title,
    description = description,
    scheme      = scheme,
    gazetteer   = gazetteer,
    ids         = as_area_ids(ids),
    asset       = asset,
    href        = href,
    citation    = citation))
  check_fields(list(`sdm:areas` = list(area)), what = "Area Object")
  area
}

# a review is public: who reviewed is said by a name, an identifier and an organisation, never
# by a way to reach them
REVIEWER_KEYS <- c("name", "id", "affiliation")

# `problem` is cli text that ends the sentence "Reviewer <key> ..."; `hint` is plain text
stop_contact <- function(key, problem, hint = NULL) {
  cli::cli_abort(c(
    paste("Reviewer {.field {key}}", problem),
    "i" = "A STAC document is public: keep email addresses and other contact details out of the record.",
    "i" = "Name the reviewer by {.field id}: an ORCID iD ({.url https://orcid.org/0000-0002-1825-0097}), an OceanExpert profile URL, or a URL the publisher issues.",
    if (!is.null(hint)) c("i" = "{hint}")),
    class = c("sdm_contact_detail", "sdm_invalid"), field = key, call = NULL)
}

# the rules of a Reviewer Object, said in words; the values are not repeated in the message
check_reviewer <- function(reviewer) {
  if (!is.list(reviewer) || is.null(names(reviewer)) || !length(reviewer)) {
    stop("a reviewer needs at least one of `name`, `id` and `affiliation`: see sdm_reviewer().", call. = FALSE)
  }
  extra <- setdiff(names(reviewer), REVIEWER_KEYS)
  if (length(extra)) {
    stop_contact(extra[1], "is not a field of a reviewer: it holds {.field name}, {.field id} and {.field affiliation} only.")
  }
  for (k in names(reviewer)) {
    v <- reviewer[[k]]
    if (!is_string(v)) stop("reviewer `", k, "` must be one non-empty string.", call. = FALSE)
    if (grepl("@", v, fixed = TRUE)) {
      stop_contact(k, "holds an {.code @}, as an email address does: the schema rejects it.")
    }
  }
  id <- reviewer$id
  if (!is.null(id) && !grepl("^https?://[^[:space:]]+$", id)) {
    stop_contact("id", "must be an {.code http(s)} URL.",
      if (grepl("^[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9Xx]$", id)) paste0("Write the ORCID iD as a URL: https://orcid.org/", id))
  }
  invisible(reviewer)
}

#' Reviewer Object
#'
#' Who reviewed a surface, for [sdm_review()]. A STAC document is public, so a reviewer is named
#' by a persistent identifier and never by a contact detail: an `@` in any of the three fields
#' is refused (as the schema refuses it), and `id` must be an `http(s)` URL. The publisher keeps
#' the contact details it collected with the review outside the catalog; a reviewer who wants to
#' be found publishes their own contact on their ORCID or OceanExpert profile. A reviewer who
#' does not want to be named is recorded by a publisher-issued `id` alone.
#'
#' @param name name as the reviewer wants it shown
#' @param id persistent identifier of the reviewer as an `http(s)` URL: an ORCID iD
#'   (`"https://orcid.org/0000-0002-1825-0097"`), an OceanExpert profile URL, or a URL the
#'   publisher issues
#' @param affiliation organisation of the reviewer
#' @return a named list with at least one of `name`, `id`, `affiliation`
#' @examples
#' sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097",
#'   "Example Marine Institute")
#' sdm_reviewer(id = "https://example.org/reviewers/r-0042")
#' @export
#' @concept describe
sdm_reviewer <- function(name = NULL, id = NULL, affiliation = NULL) {
  reviewer <- compact(list(name = name, id = id, affiliation = affiliation))
  check_reviewer(reviewer)
  reviewer
}

# the day of a review as YYYY-MM-DD
as_review_date <- function(date) {
  bad <- "`date` must be one day: a Date, a POSIXct, or text that starts with YYYY-MM-DD."
  if (length(date) != 1 || is.na(date)) stop(bad, call. = FALSE)
  if (inherits(date, c("Date", "POSIXt"))) return(format(date, "%Y-%m-%d"))
  if (!is.character(date)) stop(bad, call. = FALSE)
  date <- trimws(date)
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}([Tt ].*)?$", date)) stop(bad, call. = FALSE)
  day <- substr(date, 1, 10)
  if (is.na(as.Date(day, format = "%Y-%m-%d"))) stop("`date` '", day, "' is not a day of the calendar.", call. = FALSE)
  day
}

#' Review Object
#'
#' One expert review of a surface, for `sdm:reviews`: a judgement by someone who knows the taxon
#' or the region on whether the map is believable, next to the statistics of
#' [sdm_evaluation()]. A review with neither `rating` nor `comment` only states that the surface
#' was looked at.
#'
#' A review does not carry over to a new run of the model: give `version`, the `version` of the
#' Item that was reviewed.
#'
#' @param reviewer who reviewed: a [sdm_reviewer()] object, or one string, taken as the `id`
#'   when it is an `http(s)` URL and as the `name` otherwise. No contact details: see
#'   [sdm_reviewer()].
#' @param date day of the review: a `Date`, a `POSIXct` (its day in its own time zone) or text
#'   that starts with `YYYY-MM-DD`; default today. It is written as `YYYY-MM-DD`.
#' @param rating stars, a whole number from `1` (the surface does not match what the reviewer
#'   knows of the distribution) to `5` (it matches it)
#' @param comment what the reviewer found: where the surface is right, where it is wrong
#' @param version the `version` of the Item that was reviewed (version extension)
#' @return a named list
#' @examples
#' sdm_review(
#'   sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097"),
#'   date = "2026-11-20", rating = 4, version = "7",
#'   comment = "Core range is right. Suitability at the southern edge is not supported by records.")
#' @seealso [sdm_add_review()] to add one to an Item that exists
#' @export
#' @concept describe
sdm_review <- function(reviewer, date = Sys.Date(), rating = NULL, comment = NULL, version = NULL) {
  if (missing(reviewer)) stop("`reviewer` is needed: who reviewed, see sdm_reviewer().", call. = FALSE)
  if (is.character(reviewer)) {
    stopifnot("`reviewer` as text is one string: a name, or an id URL" = length(reviewer) == 1)
    reviewer <- if (is_url(reviewer)) list(id = reviewer) else list(name = reviewer)
  }
  check_reviewer(reviewer)
  if (!is.null(rating)) {
    if (!is.numeric(rating) || length(rating) != 1 || is.na(rating) || rating != round(rating) || rating < 1 || rating > 5) {
      stop("`rating` must be a whole number from 1 to 5.", call. = FALSE)
    }
    rating <- as.integer(rating)
  }
  review <- compact(list(
    reviewer = unclass(reviewer)[intersect(REVIEWER_KEYS, names(reviewer))],
    date     = as_review_date(date),
    rating   = rating,
    comment  = comment,
    version  = if (!is.null(version)) as.character(version)))
  check_fields(list(`sdm:reviews` = list(review)), what = "Review Object")
  review
}

# from model metadata ----

# exact (non-partial) nested access into a list: rmm_get(rmm, "model", "algorithms")
rmm_get <- function(rmm, ...) {
  x <- rmm
  for (k in c(...)) {
    if (!is.list(x) || is.null(names(x))) return(NULL)
    x <- x[[k, exact = TRUE]]
    if (is.null(x)) return(NULL)
  }
  if (length(x) == 0 || all(is.na(unlist(x)))) return(NULL)
  x
}

# algorithm names of rmms and common packages -> open-vocabulary sdm:method
method_from_algorithm <- function(alg) {
  a <- tolower(as.character(alg))
  if (length(a) != 1) return("ensemble")
  switch(a,
    maxnet       = ,
    maxent       = ,
    maxent.jar   = "maxent",
    bioclim      = ,
    envelope     = "env_envelope",
    gam          = "gam",
    sdm_slug(a))
}

# scales of a continuous prediction whose domain is 0 to 1 by definition, as an rmm names them
RMM_UNIT_SCALES <- c("cloglog", "logistic", "probability", "probability of presence", "probability of occurrence")

#' The `sdm:` block from a Range Model Metadata Standards (RMMS) object
#'
#' Maps a `rangeModelMetadata` list (Merow et al. 2019) to the fields of the extension. The
#' package `rangeModelMetadata` is not needed: any list with the same nesting works. The full
#' record still belongs in the catalog as an asset with role `report` and
#' `sdm:report_standard: "rmms"`.
#'
#' Mapping: `data$occurrence$taxon` to `sdm:taxon` (or `sdm:taxa`),
#' `data$environment$variableNames` to `sdm:predictors`, `data$environment$yearMin`/`yearMax` to
#' `sdm:env_datetime`, `model$algorithms` to `sdm:method`, algorithm settings, partition and
#' threshold rules to `sdm:method_detail`, `prediction$continuous$units` to `sdm:value_unit`, and
#' the numeric statistics of
#' `assessment$trainingDataStats`, `testingDataStats` and `evaluationDataStats` to
#' `sdm:evaluation` metrics with the partitions `train`, `validation` and `test`.
#'
#' `sdm:value_range` is the nominal domain of the value, and is set only where the prediction
#' block names it: `c(0, 1)` for a thresholded prediction and for a scale that is bounded by
#' definition (`prediction$continuous$units`, or `prediction$notes`, naming `cloglog`,
#' `logistic` or a probability). `prediction$continuous$minVal` and `maxVal` are not used: they
#' are extrema that were observed (some tools record there the values at the occurrence points
#' only), not the domain; the observed extrema of a raster go in `raster:bands` statistics,
#' which [sdm_item_from_raster()] fills. Give `value_range` as an argument for another scale.
#'
#' A `yearMin` or `yearMax` before 0001 or after 9999 (a paleo layer) cannot be written as
#' `sdm:env_datetime` and is refused; pass `env_datetime = NULL` to leave the field unset.
#'
#' @param rmm a `rangeModelMetadata` object, or a list of the same shape
#' @param source_authority originating authority; default the RMMS `authorship$names`
#' @param response_type default `"range"` when a threshold rule is recorded, else `"suitability"`
#' @param temporal_interval see [sdm_props()]
#' @param ... further arguments of [sdm_props()], which take precedence over the mapping
#' @return a named list of `sdm:` fields, as [sdm_props()] returns
#' @examples
#' rmm <- list(
#'   authorship = list(names = "Example Marine Institute"),
#'   data = list(
#'     occurrence  = list(taxon = "Gadus morhua"),
#'     environment = list(variableNames = c("depth", "sst"), yearMin = 2000, yearMax = 2019)),
#'   model = list(algorithms = "maxnet", partition = list(partitionRule = "block")),
#'   prediction = list(continuous = list(units = "cloglog", minVal = 0, maxVal = 1)),
#'   assessment = list(trainingDataStats = list(AUC = 0.91), testingDataStats = list(AUC = 0.84)))
#' str(sdm_from_rmm(rmm))
#' @export
#' @concept describe
sdm_from_rmm <- function(rmm, source_authority = NULL, response_type = NULL,
                         temporal_interval = "static", ...) {
  stopifnot("`rmm` must be a list (a rangeModelMetadata object)" = is.list(rmm))
  given <- list(...)
  alg       <- rmm_get(rmm, "model", "algorithms") %||% "unknown"
  threshold <- rmm_get(rmm, "prediction", "binary", "thresholdRule")
  has_thr   <- !is.null(threshold) && !identical(tolower(as.character(threshold)), "none")
  authority <- source_authority %||% rmm_get(rmm, "authorship", "names")
  if (is.null(authority)) {
    stop("`source_authority` is not in the rmm (authorship$names): give it as an argument.", call. = FALSE)
  }

  taxon_names <- gsub("_", " ", as.character(unlist(rmm_get(rmm, "data", "occurrence", "taxon"))))
  settings    <- rmm_get(rmm, "model", "algorithm")
  setting_txt <- if (is.list(settings)) {
    flat <- unlist(settings)
    flat <- flat[!is.na(flat)]
    if (length(flat)) paste(sprintf("%s %s", sub("^.*\\.", "", names(flat)), flat), collapse = ", ")
  }
  detail <- paste(c(
    if (!identical(method_from_algorithm(alg), sdm_slug(alg)[1])) paste("algorithm", paste(alg, collapse = "+")),
    setting_txt,
    if (!is.null(rmm_get(rmm, "model", "partition", "partitionRule"))) paste("partition", rmm_get(rmm, "model", "partition", "partitionRule")),
    if (!is.null(rmm_get(rmm, "model", "selectionRules"))) paste("selection", paste(rmm_get(rmm, "model", "selectionRules"), collapse = ", ")),
    if (has_thr) paste(c("threshold", threshold, rmm_get(rmm, "prediction", "binary", "thresholdSet")), collapse = " ")),
    collapse = "; ")

  year_min <- rmm_get(rmm, "data", "environment", "yearMin")
  year_max <- rmm_get(rmm, "data", "environment", "yearMax")
  if (!"env_datetime" %in% names(given)) {
    for (y in c(year_min, year_max)) {
      if (is.numeric(y) && !is.na(y) && (y < 1 || y > 9999)) {
        stop_no_datetime(format(y, scientific = FALSE), c(
          "i" = "The year is {.code data$environment$yearMin} or {.code yearMax} of the rmm: pass {.code env_datetime = NULL} to leave the field unset."))
      }
    }
  }
  # the nominal domain, where the prediction block names a scale that is bounded by definition
  scale   <- tolower(trimws(as.character(c(unlist(rmm_get(rmm, "prediction", "continuous", "units")),
                                           unlist(rmm_get(rmm, "prediction", "notes"))))))
  bounded <- any(scale %in% RMM_UNIT_SCALES)

  stats_of <- function(slot, partition) {
    s <- rmm_get(rmm, "assessment", slot)
    if (!is.list(s)) return(list())
    s <- s[vapply(s, function(v) is.numeric(v) && length(v) == 1 && !is.na(v), logical(1))]
    lapply(names(s), function(n) sdm_metric(tolower(n), s[[n]], partition))
  }
  metrics <- c(stats_of("trainingDataStats", "train"), stats_of("testingDataStats", "validation"),
               stats_of("evaluationDataStats", "test"))
  notes   <- rmm_get(rmm, "assessment", "notes")

  mapped <- compact(list(
    response_type     = response_type %||% (if (has_thr) "range" else "suitability"),
    method            = method_from_algorithm(alg),
    source_authority  = paste(unlist(authority), collapse = "; "),
    temporal_interval = temporal_interval,
    value_unit        = if (has_thr) "unitless" else rmm_get(rmm, "prediction", "continuous", "units"),
    value_range       = if (has_thr || bounded) c(0, 1),
    method_detail     = if (nzchar(detail)) detail,
    predictors        = if (!is.null(rmm_get(rmm, "data", "environment", "variableNames"))) as.character(unlist(rmm_get(rmm, "data", "environment", "variableNames"))),
    env_datetime      = if (!is.null(year_min) || !is.null(year_max)) list(year_min %||% NA, year_max %||% NA),
    taxon             = if (length(taxon_names) == 1) taxon_names,
    taxa              = if (length(taxon_names) > 1) taxon_names,
    evaluation        = if (length(metrics) || !is.null(notes)) sdm_evaluation(metrics = metrics, notes = if (!is.null(notes)) paste(unlist(notes), collapse = " "))))
  mapped[names(given)] <- given
  do.call(sdm_props, mapped)
}
