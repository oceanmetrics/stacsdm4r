# checks shared by the constructors ----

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
#'   `Date`s, `POSIXct`s or years; `NA` for an open end
#' @param climatological `TRUE` when the interval is a representative recurring period
#' @param month month `1`-`12` of the interval
#' @param season one of `sdm_vocab("season")`
#' @param taxon the predicted taxon: a scientific name or a [sdm_taxon()] object
#' @param taxa the taxa behind a multi-taxon surface: a character vector of scientific names or
#'   a list of [sdm_taxon()] objects; not together with `taxon`
#' @param aggregation a [sdm_aggregation()] object
#' @param evaluation a [sdm_evaluation()] object
#' @param sql_template parameterized query that retrieves the surface from a backing store
#' @param ... further fields: a name without a namespace gets the `sdm:` prefix and is checked
#'   (the `sdm:` namespace is closed); a namespaced name such as `"myapp:review_status"` passes
#'   through
#' @param version version of the extension to check against: `"1.1.0"` or `"1.0.0"`
#' @return a named list of `sdm:` fields, ready for [sdm_item()] or [sdm_collection()]
#' @examples
#' sdm_props("probability", "gam", "Example Marine Institute", "annual",
#'   value_range  = c(0, 1),
#'   taxon        = sdm_taxon("Gadus morhua", "Atlantic cod", authorities = c(worms = 126436)),
#'   predictors   = list(sdm_predictor("depth", unit = "m", temporal = "static"), "salinity"),
#'   env_datetime = c(2019, 2019),
#'   evaluation   = sdm_evaluation(sdm_metric("auc", 0.88, "cv")))
#' @export
#' @concept describe
sdm_props <- function(response_type, method, source_authority, temporal_interval = "static",
                      value_unit = NULL, value_range = NULL, method_detail = NULL,
                      derived_from = NULL, predictors = NULL, env_datetime = NULL,
                      climatological = NULL, month = NULL, season = NULL, taxon = NULL,
                      taxa = NULL, aggregation = NULL, evaluation = NULL, sql_template = NULL,
                      ..., version = "1.1.0") {
  if (is.character(taxon)) taxon <- sdm_taxon(taxon)
  if (is.character(taxa)) taxa <- lapply(taxa, sdm_taxon)
  if (is.character(predictors)) predictors <- as.list(predictors)
  if (!is.null(env_datetime)) {
    stopifnot("`env_datetime` must have two entries: start and end" = length(env_datetime) == 2)
    env_datetime <- list(as_datetime(env_datetime[[1]]), as_datetime(env_datetime[[2]], end = TRUE))
  }
  if (!is.null(month) && is.numeric(month) && all(month == round(month))) month <- as.integer(month)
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
    `sdm:sql_template`      = sql_template))
  # a null inside env_datetime is an open end, so it is added after the nulls are dropped
  if (!is.null(env_datetime)) props[["sdm:env_datetime"]] <- env_datetime
  props <- c(props, sdm_names(list(...)))
  if (anyDuplicated(names(props))) {
    stop("field given twice: ", paste(unique(names(props)[duplicated(names(props))]), collapse = ", "), call. = FALSE)
  }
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
#' @return a named list
#' @examples
#' sdm_taxon("Gadus morhua", "Atlantic cod", c(worms = 126436, gbif = 2218468), "fish", "VU")
#' @export
#' @concept describe
sdm_taxon <- function(scientific_name, common_name = NULL, authorities = NULL, group = NULL,
                      redlist_code = NULL) {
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
  check_fields(list(`sdm:taxon` = taxon), what = "Taxon Object")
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
#' @param notes free text on the evaluation, including expert judgement and known limits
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
#' threshold rules to `sdm:method_detail`, `prediction$continuous$units`, `minVal`, `maxVal` to
#' `sdm:value_unit` and `sdm:value_range`, and the numeric statistics of
#' `assessment$trainingDataStats`, `testingDataStats` and `evaluationDataStats` to
#' `sdm:evaluation` metrics with the partitions `train`, `validation` and `test`.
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
  lo <- rmm_get(rmm, "prediction", "continuous", "minVal")
  hi <- rmm_get(rmm, "prediction", "continuous", "maxVal")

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
    value_range       = if (has_thr) c(0, 1) else if (is.numeric(lo) && is.numeric(hi)) c(lo, hi),
    method_detail     = if (nzchar(detail)) detail,
    predictors        = if (!is.null(rmm_get(rmm, "data", "environment", "variableNames"))) as.character(unlist(rmm_get(rmm, "data", "environment", "variableNames"))),
    env_datetime      = if (!is.null(year_min) || !is.null(year_max)) list(year_min %||% NA, year_max %||% NA),
    taxon             = if (length(taxon_names) == 1) taxon_names,
    taxa              = if (length(taxon_names) > 1) taxon_names,
    evaluation        = if (length(metrics) || !is.null(notes)) sdm_evaluation(metrics = metrics, notes = if (!is.null(notes)) paste(unlist(notes), collapse = " "))))
  mapped[names(given)] <- given
  do.call(sdm_props, mapped)
}
