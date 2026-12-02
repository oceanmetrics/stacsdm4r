# bundle ----

# identifier of the diagnostics bundle schema
diagnostics_schema_id <- function() spec_manifest()$schemas[["diagnostics-1.1.0"]]$id

# a numeric vector as a json array, NA as null
num_array <- function(x) if (is.null(x)) NULL else I(as.numeric(x))

#' One response curve of a diagnostics bundle
#'
#' @param predictor name of the predictor, as in `sdm:predictors`
#' @param x predictor values: numbers, or category labels for a categorical predictor
#' @param y response at each `x`
#' @param type one of `"marginal"` (other predictors held at a reference value), `"partial"`
#'   (partial dependence), `"ale"` (accumulated local effects), `"smooth"` (a fitted additive term)
#' @param unit unit of `x`
#' @param lower,upper bounds of an interval around `y`
#' @param density share of the training records at each `x`, for a rug
#' @return a named list
#' @examples
#' sdm_response_curve("depth", x = c(0, 100, 200), y = c(0.1, 0.6, 0.3), type = "marginal", unit = "m")
#' @export
#' @concept diagnostics
sdm_response_curve <- function(predictor, x, y, type = NULL, unit = NULL, lower = NULL,
                               upper = NULL, density = NULL) {
  stopifnot(is_string(predictor), length(x) >= 1)
  n <- length(x)
  for (arg in c("y", "lower", "upper", "density")) {
    v <- get(arg)
    if (!is.null(v) && length(v) != n) {
      stop(sprintf("`%s` has length %d and `x` has length %d: the arrays of one curve have equal length.", arg, length(v), n), call. = FALSE)
    }
  }
  if (is.factor(x)) x <- as.character(x)
  compact(list(
    predictor = predictor,
    unit      = unit,
    type      = type,
    x         = I(x),
    y         = num_array(y),
    lower     = num_array(lower),
    upper     = num_array(upper),
    density   = num_array(density)))
}

# response curves from a list of curve objects, a named list of data frames, or one long data
# frame with the columns predictor, x, y (and optionally lower, upper, density, type, unit)
as_curves <- function(curves) {
  if (is.null(curves)) return(NULL)
  one <- function(d, predictor) {
    opt <- function(col) if (col %in% names(d)) d[[col]]
    sdm_response_curve(predictor, d$x, d$y, type = if (!is.null(opt("type"))) as.character(opt("type"))[1],
                       unit = if (!is.null(opt("unit"))) as.character(opt("unit"))[1],
                       lower = opt("lower"), upper = opt("upper"), density = opt("density"))
  }
  if (is.data.frame(curves)) {
    stopifnot("a data frame of response curves needs the columns predictor, x, y" = all(c("predictor", "x", "y") %in% names(curves)))
    preds <- unique(as.character(curves$predictor))
    return(lapply(preds, function(p) one(curves[as.character(curves$predictor) == p, , drop = FALSE], p)))
  }
  stopifnot("`response_curves` must be a list or a data frame" = is.list(curves))
  if (!is.null(names(curves)) && all(vapply(curves, is.data.frame, logical(1)))) {
    return(lapply(names(curves), function(p) one(curves[[p]], p)))
  }
  unname(curves)
}

# variable importance from a list of objects, a data frame (predictor, value, sd, metric) or a
# named numeric vector
as_importance <- function(importance, metric = NULL) {
  if (is.null(importance)) return(NULL)
  if (is.numeric(importance) && !is.null(names(importance))) {
    importance <- data.frame(predictor = names(importance), value = unname(importance), stringsAsFactors = FALSE)
  }
  if (is.data.frame(importance)) {
    stopifnot("a data frame of variable importance needs the columns predictor, value" = all(c("predictor", "value") %in% names(importance)))
    return(lapply(seq_len(nrow(importance)), function(i) {
      opt <- function(col) if (col %in% names(importance) && !is.na(importance[[col]][i])) importance[[col]][i]
      compact(list(predictor = as.character(importance$predictor[i]), value = importance$value[i], sd = opt("sd"),
                   metric = if (!is.null(opt("metric"))) as.character(opt("metric")) else metric))
    }))
  }
  stopifnot("`variable_importance` must be a list, a data frame or a named numeric vector" = is.list(importance))
  unname(importance)
}

# the arrays of the evaluation curves as json arrays
as_bundle_evaluation <- function(evaluation) {
  if (is.null(evaluation)) return(NULL)
  stopifnot("`evaluation` must be a list" = is.list(evaluation))
  if (!is.null(evaluation$metrics)) evaluation$metrics <- as_metrics(evaluation$metrics)
  for (k in intersect(c("roc", "precision_recall", "calibration"), names(evaluation))) {
    for (a in intersect(PAIRED_ARRAYS[[k]], names(evaluation[[k]]))) {
      if (!is.list(evaluation[[k]][[a]])) evaluation[[k]][[a]] <- num_array(evaluation[[k]][[a]])
    }
  }
  evaluation
}

#' Build, validate and write a diagnostics bundle
#'
#' A diagnostics bundle is one JSON file with the numbers behind the diagnostic figures of a
#' model, so a viewer can draw them in its own style: response curves, variable importance and
#' evaluation curves. The bundle is validated against the bundled schema and the reader checks
#' (the arrays of one curve have equal length) before it is written.
#'
#' @param response_curves a list of [sdm_response_curve()] objects, a named list of data frames
#'   (one per predictor, with `x`, `y` and optionally `lower`, `upper`, `density`, `type`, `unit`),
#'   or one data frame with a `predictor` column
#' @param variable_importance a named numeric vector, a data frame with `predictor`, `value` and
#'   optionally `sd`, `metric`, or a list of such objects
#' @param evaluation list with any of `metrics` (as in [sdm_evaluation()]), `roc` (from
#'   [sdm_roc()]), `precision_recall`, `calibration`
#' @param path JSON file to write; `NULL` (default) only builds and validates
#' @param title,description human-readable text
#' @param ... further top-level keys: a producer can add diagnostics of its own
#' @return the bundle as a nested list of class `sdm_diagnostics`; when written, its path is in
#'   the attribute `path`
#' @examples
#' bundle <- sdm_diagnostics(
#'   response_curves     = list(sdm_response_curve("depth", c(0, 100, 200), c(0.1, 0.6, 0.3))),
#'   variable_importance = c(depth = 0.41, salinity = 0.22),
#'   evaluation          = list(metrics = list(sdm_metric("auc", 0.88, "cv"))))
#' names(bundle)
#' @export
#' @concept diagnostics
sdm_diagnostics <- function(response_curves = NULL, variable_importance = NULL, evaluation = NULL,
                            path = NULL, title = NULL, description = NULL, ...) {
  bundle <- compact(c(
    list(`$schema`             = diagnostics_schema_id(),
         title               = title,
         description         = description,
         response_curves     = as_curves(response_curves),
         variable_importance = as_importance(variable_importance),
         evaluation          = as_bundle_evaluation(evaluation)),
    list(...)))
  v <- sdm_validate(bundle, schema = "diagnostics-1.1.0", advice = FALSE)
  if (!v$ok) {
    cli::cli_abort(c(
      "The diagnostics bundle is not valid:",
      stats::setNames(paste0(v$errors$pointer, ": ", v$errors$message), rep("x", nrow(v$errors)))),
      class = "sdm_invalid", call = NULL)
  }
  class(bundle) <- c("sdm_diagnostics", "list")
  if (!is.null(path)) {
    sdm_write(bundle, path)
    attr(bundle, "path") <- path
  }
  bundle
}

#' @export
print.sdm_diagnostics <- function(x, ...) {
  curves <- vapply(x$response_curves %||% list(), function(c) c$predictor, character(1))
  cli::cli_text("{.cls sdm_diagnostics} bundle")
  cli::cli_bullets(c(
    "*" = "response curves: {if (length(curves)) paste(curves, collapse = ', ') else 'none'}",
    "*" = "variable importance: {length(x$variable_importance %||% list())} predictor{?s}",
    "*" = "evaluation: {if (length(x$evaluation)) paste(names(x$evaluation), collapse = ', ') else 'none'}"))
  if (!is.null(attr(x, "path"))) cli::cli_text("written to {.path {attr(x, 'path')}}")
  invisible(x)
}

#' Attach a diagnostic to an Item
#'
#' Adds an asset with the role `diagnostic` and the field `sdm:diagnostic`: a figure, or a
#' diagnostics bundle (`kind = "bundle"`), which is validated before it is attached.
#'
#' @param item Item from [sdm_item()]
#' @param path the file: a local path (copied next to the Item by [sdm_write_catalog()]), or a
#'   bundle returned by [sdm_diagnostics()] that was written to a file
#' @param kind what the asset shows (open vocabulary): `"bundle"`, `"response_curve"`,
#'   `"variable_importance"`, `"roc"`, `"precision_recall"`, `"calibration"`, `"residuals"`,
#'   `"spatial_cv"`
#' @param predictor for a per-predictor diagnostic such as a response curve: the predictor's name
#' @param key asset key; default from `kind` and `predictor`
#' @param href where the file will be served from; default `path`
#' @param title human-readable title
#' @return the Item with the asset added
#' @examples
#' item <- sdm_read(sdm_example("item-am-static.json"))
#' f <- tempfile(fileext = ".json")
#' sdm_diagnostics(variable_importance = c(depth = 0.6, sst = 0.4), path = f)
#' item <- sdm_add_diagnostic(item, f, "bundle")
#' item$assets$diagnostics[["sdm:diagnostic"]]
#' @export
#' @concept diagnostics
sdm_add_diagnostic <- function(item, path, kind = "bundle", predictor = NULL, key = NULL,
                               href = NULL, title = NULL) {
  stopifnot(identical(item$type, "Feature"), is_string(kind))
  if (inherits(path, "sdm_diagnostics")) {
    path <- attr(path, "path") %||% stop("the bundle was not written to a file: give `path` to sdm_diagnostics().", call. = FALSE)
  }
  stopifnot(is_string(path))
  local <- !is_url(path) && file.exists(path)
  if (!local && !is_url(path)) stop("file not found: ", path, call. = FALSE)
  if (kind == "bundle" && local) {
    v <- sdm_validate(path, schema = "diagnostics-1.1.0", advice = FALSE)
    stop_invalid(v, "The diagnostics bundle")
  }
  if (kind == "response_curve" && is.null(predictor)) {
    cli::cli_warn("A response curve should name its predictor: give {.arg predictor}.")
  }
  if (is.null(key)) key <- if (kind == "bundle") "diagnostics" else sdm_slug(paste(c(kind, predictor), collapse = "_"))
  if (is.null(title)) {
    title <- switch(kind,
      bundle = "Diagnostics bundle: the numbers behind the diagnostic figures",
      paste0(gsub("_", " ", kind), if (!is.null(predictor)) paste0(": ", predictor) else ""))
  }
  args <- compact(list(href = href %||% path, roles = "diagnostic", title = title,
                       type = if (kind == "bundle") "application/json" else sdm_media_type(path),
                       path = if (local) path, diagnostic = kind, predictor = predictor))
  item$assets[[key]]   <- do.call(sdm_asset, args)
  item$stac_extensions <- as.list(unique(c(used_extensions(item), unlist(item$stac_extensions))))
  item
}

# curves from predictions ----

#' Receiver operating characteristic curve from predictions
#'
#' @param observed 0/1 (or logical) observations: presence and absence, or presence and background
#' @param predicted predicted values, higher for presence
#' @param partition data the curve was computed on: `"train"`, `"validation"`, `"test"`, `"cv"`
#' @param max_points the curve is thinned to at most this many points, so the bundle stays small
#' @return list with `fpr`, `tpr`, `thresholds` (arrays of equal length), `auc` and `partition`,
#'   as the diagnostics bundle expects
#' @examples
#' roc <- sdm_roc(c(1, 1, 0, 1, 0, 0), c(0.9, 0.8, 0.7, 0.6, 0.3, 0.1), partition = "test")
#' roc$auc
#' @export
#' @concept diagnostics
sdm_roc <- function(observed, predicted, partition = NULL, max_points = 101) {
  observed <- as.integer(as.logical(observed))
  ok <- !is.na(observed) & !is.na(predicted)
  observed  <- observed[ok]
  predicted <- as.numeric(predicted[ok])
  stopifnot("`observed` and `predicted` must have the same length" = length(observed) == length(predicted),
            "`observed` needs both 0 and 1" = all(c(0L, 1L) %in% observed))
  thr <- sort(unique(predicted), decreasing = TRUE)
  n1  <- sum(observed == 1)
  n0  <- sum(observed == 0)
  tpr <- vapply(thr, function(t) sum(predicted >= t & observed == 1) / n1, numeric(1))
  fpr <- vapply(thr, function(t) sum(predicted >= t & observed == 0) / n0, numeric(1))
  # the rank statistic: probability that a presence scores higher than an absence
  r   <- rank(predicted)
  auc <- (sum(r[observed == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  fpr <- c(0, fpr)
  tpr <- c(0, tpr)
  thr <- c(NA, thr)
  if (length(fpr) > max_points) {
    keep <- unique(round(seq(1, length(fpr), length.out = max_points)))
    fpr <- fpr[keep]; tpr <- tpr[keep]; thr <- thr[keep]
  }
  compact(list(fpr = num_array(fpr), tpr = num_array(tpr), thresholds = num_array(thr), auc = auc, partition = partition))
}

# score of a set of predictions: auc for a 0/1 response, minus rmse otherwise (higher is better)
score_predictions <- function(observed, predicted) {
  if (all(observed %in% c(0, 1)) && length(unique(observed)) == 2) {
    n1 <- sum(observed == 1)
    n0 <- sum(observed == 0)
    (sum(rank(predicted)[observed == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  } else {
    -sqrt(mean((observed - predicted)^2))
  }
}

# permutation importance: the drop in score when one predictor is shuffled, mean and sd over
# repeats; negative drops are reported as they are
permutation_importance <- function(predict_fun, data, observed, vars, n = 5) {
  base <- score_predictions(observed, predict_fun(data))
  out  <- lapply(vars, function(v) {
    drops <- vapply(seq_len(n), function(i) {
      d      <- data
      d[[v]] <- sample(d[[v]])
      base - score_predictions(observed, predict_fun(d))
    }, numeric(1))
    list(predictor = v, value = mean(drops), sd = stats::sd(drops), metric = "permutation")
  })
  out
}

# marginal response curves: each predictor over its range, the others at a reference value
marginal_curves <- function(predict_fun, reference, ranges, levels = list(), n = 50) {
  lapply(names(ranges), function(v) {
    x <- if (!is.null(levels[[v]])) levels[[v]] else seq(ranges[[v]][1], ranges[[v]][2], length.out = n)
    d <- reference[rep(1, length(x)), , drop = FALSE]
    d[[v]] <- if (!is.null(levels[[v]])) factor(x, levels = levels[[v]]) else x
    sdm_response_curve(v, x = if (!is.null(levels[[v]])) as.character(x) else x,
                       y = as.numeric(predict_fun(d)), type = "marginal")
  })
}

# adapters ----

#' Diagnostics bundle from a fitted model
#'
#' An S3 generic that pulls response curves, variable importance and evaluation out of a model
#' object and returns a diagnostics bundle (see [sdm_diagnostics()]). Methods:
#'
#' - `maxnet`: marginal response curves (each predictor over its training range, the others at
#'   their sample means). With `data` and `p`, also permutation importance and the training
#'   ROC curve and AUC.
#' - `ENMevaluation` (package ENMeval): the metrics of the chosen model from the results table
#'   (training AUC, validation AUC, the continuous Boyce index), the variable importance ENMeval
#'   recorded, and for a `maxnet` model its response curves.
#' - `gam` (package mgcv): each one-dimensional smooth as a curve of type `smooth` with an
#'   interval of two standard errors, deviance explained, and for a binomial model the training
#'   ROC curve, AUC and permutation importance.
#' - `list`: a plain list with any of `response_curves`, `variable_importance`, `evaluation`, in
#'   the forms [sdm_diagnostics()] takes.
#'
#' Metrics and curves from the data a model was fitted to are labelled with the partition
#' `train`; the extension recommends adding one from held-out data.
#'
#' @param x a fitted model object
#' @param path JSON file to write; `NULL` (default) only builds and validates
#' @param ... arguments of the methods, and of [sdm_diagnostics()] (`title`, `description`)
#' @return a bundle of class `sdm_diagnostics`
#' @examples
#' sdm_diagnostics_from(list(variable_importance = c(depth = 0.6, sst = 0.4)))
#' @export
#' @concept diagnostics
sdm_diagnostics_from <- function(x, path = NULL, ...) {
  UseMethod("sdm_diagnostics_from")
}

#' @rdname sdm_diagnostics_from
#' @export
sdm_diagnostics_from.default <- function(x, path = NULL, ...) {
  cli::cli_abort(c(
    "No diagnostics adapter for an object of class {.cls {class(x)[1]}}.",
    "i" = "Build the pieces yourself and pass them to {.fn sdm_diagnostics}, or as a plain list to {.fn sdm_diagnostics_from}."),
    call = NULL)
}

#' @rdname sdm_diagnostics_from
#' @export
sdm_diagnostics_from.list <- function(x, path = NULL, ...) {
  known <- c("response_curves", "variable_importance", "evaluation")
  if (!any(known %in% names(x))) {
    stop("the list needs at least one of: ", paste(known, collapse = ", "), call. = FALSE)
  }
  do.call(sdm_diagnostics, c(x[intersect(known, names(x))], list(path = path), x[setdiff(names(x), c(known, "$schema"))], list(...)))
}

#' @rdname sdm_diagnostics_from
#' @param data for `maxnet`: data frame of the predictors at the presence and background points
#' @param p for `maxnet`: the 0/1 vector that goes with `data` (1 presence, 0 background)
#' @param type for `maxnet`: scale of the response, one of `"cloglog"`, `"logistic"`,
#'   `"exponential"`, `"link"`
#' @param n_points number of points of a response curve
#' @param n_permutations repeats of the permutation importance
#' @export
sdm_diagnostics_from.maxnet <- function(x, path = NULL, data = NULL, p = NULL, type = "cloglog",
                                        n_points = 50, n_permutations = 5, ...) {
  need_pkg("maxnet", "to predict from a maxnet model")
  vars    <- names(x$samplemeans)
  lev     <- x$levels[vars]
  ref     <- as.data.frame(lapply(stats::setNames(vars, vars), function(v) {
    if (!is.null(lev[[v]])) factor(x$samplemeans[[v]], levels = lev[[v]]) else x$samplemeans[[v]]
  }), stringsAsFactors = FALSE)
  pred    <- function(d) as.numeric(stats::predict(x, d, type = type))
  numeric_vars <- vars[vapply(vars, function(v) is.null(lev[[v]]), logical(1))]
  ranges  <- lapply(stats::setNames(vars, vars), function(v) if (v %in% numeric_vars) c(x$varmin[[v]], x$varmax[[v]]) else c(NA, NA))
  curves  <- marginal_curves(pred, ref, ranges, levels = compact(lev), n = n_points)
  importance <- NULL
  evaluation <- NULL
  if (!is.null(data) && !is.null(p)) {
    stopifnot(is.data.frame(data), length(p) == nrow(data), all(vars %in% names(data)))
    importance <- permutation_importance(pred, data, p, vars, n_permutations)
    roc        <- sdm_roc(p, pred(data), partition = "train")
    evaluation <- list(metrics = list(sdm_metric("auc", roc$auc, "train")), roc = roc)
  }
  sdm_diagnostics(curves, importance, evaluation, path = path, ...)
}

#' @rdname sdm_diagnostics_from
#' @param model for `ENMevaluation`: which model, as a value of `tune.args` or a row number of
#'   the results table; default the one with the lowest AICc, else the first
#' @export
sdm_diagnostics_from.ENMevaluation <- function(x, path = NULL, model = NULL, n_points = 50, ...) {
  res <- x@results
  stopifnot("the ENMevaluation object has no results" = is.data.frame(res) && nrow(res) > 0)
  i <- if (is.null(model)) {
    if ("delta.AICc" %in% names(res) && any(!is.na(res$delta.AICc))) which.min(res$delta.AICc) else 1L
  } else if (is.numeric(model)) {
    as.integer(model)
  } else {
    match(as.character(model), as.character(res$tune.args))
  }
  if (is.na(i) || i < 1 || i > nrow(res)) stop("no such model in the ENMevaluation results: ", model, call. = FALSE)
  name <- as.character(res$tune.args[i])

  metric_map <- list(auc.train = c("auc", "train"), auc.val.avg = c("auc", "cv"),
                     cbi.train = c("boyce", "train"), cbi.val.avg = c("boyce", "cv"))
  metrics <- compact(lapply(names(metric_map), function(col) {
    v <- if (col %in% names(res)) res[[col]][i] else NA
    if (!is.na(v)) sdm_metric(metric_map[[col]][1], v, metric_map[[col]][2])
  }))

  imp <- tryCatch(x@variable.importance[[name]], error = function(e) NULL)
  importance <- NULL
  if (is.data.frame(imp) && nrow(imp)) {
    col    <- intersect(c("permutation.importance", "percent.contribution"), names(imp))[1]
    metric <- if (identical(col, "permutation.importance")) "permutation" else "contribution"
    if (!is.na(col)) importance <- data.frame(predictor = as.character(imp$variable), value = imp[[col]], metric = metric, stringsAsFactors = FALSE)
  }

  curves <- NULL
  fit    <- tryCatch(x@models[[name]], error = function(e) NULL)
  if (inherits(fit, "maxnet")) {
    inner  <- sdm_diagnostics_from(fit, n_points = n_points)
    curves <- inner$response_curves
  }
  sdm_diagnostics(curves, importance, if (length(metrics)) list(metrics = metrics), path = path,
                  description = sprintf("ENMeval model %s (%s)", name, x@algorithm), ...)
}

#' @rdname sdm_diagnostics_from
#' @export
sdm_diagnostics_from.gam <- function(x, path = NULL, n_points = 50, n_permutations = 5, ...) {
  need_pkg("mgcv", "to predict from a gam")
  frame <- x$model
  resp  <- names(frame)[1]
  # one curve per one-dimensional smooth of a numeric variable
  smooths <- Filter(function(s) length(s$term) == 1 && is.numeric(frame[[s$term]]) && identical(s$by, "NA"), x$smooth)
  ref <- frame[1, , drop = FALSE]
  for (v in names(frame)) if (is.numeric(frame[[v]])) ref[[v]] <- stats::median(frame[[v]])
  curves <- lapply(smooths, function(s) {
    v  <- s$term
    xs <- seq(min(frame[[v]]), max(frame[[v]]), length.out = n_points)
    d  <- ref[rep(1, n_points), , drop = FALSE]
    d[[v]] <- xs
    tm <- stats::predict(x, d, type = "terms", terms = s$label, se.fit = TRUE)
    y  <- as.numeric(tm$fit[, 1])
    se <- as.numeric(tm$se.fit[, 1])
    sdm_response_curve(v, xs, y, type = "smooth", lower = y - 2 * se, upper = y + 2 * se)
  })
  metrics <- list(sdm_metric("deviance_explained", summary(x)$dev.expl, "train"))
  evaluation <- list(metrics = metrics)
  importance <- NULL
  observed   <- as.numeric(x$y)
  vars       <- unique(unlist(lapply(x$smooth, `[[`, "term")))
  vars       <- vars[vars %in% names(frame)]
  pred       <- function(d) as.numeric(stats::predict(x, d, type = "response"))
  if (length(vars) && length(observed) == nrow(frame)) {
    importance <- permutation_importance(pred, frame, observed, vars, n_permutations)
  }
  if (identical(x$family$family, "binomial") && all(observed %in% c(0, 1)) && length(unique(observed)) == 2) {
    roc <- sdm_roc(observed, pred(frame), partition = "train")
    evaluation$metrics <- c(metrics, list(sdm_metric("auc", roc$auc, "train")))
    evaluation$roc     <- roc
  }
  sdm_diagnostics(if (length(curves)) curves, importance, evaluation, path = path, ...)
}
