# bundle ----
test_that("a bundle is built from curves, importance and evaluation, and validates", {
  b <- sdm_diagnostics(
    response_curves     = list(sdm_response_curve("depth", c(0, 100, 200), c(0.1, 0.6, 0.3), type = "marginal", unit = "m")),
    variable_importance = c(depth = 0.41, salinity = 0.22),
    evaluation          = list(metrics = list(sdm_metric("auc", 0.88, "cv")), roc = sdm_roc(c(1, 1, 0, 1, 0, 0), c(0.9, 0.8, 0.7, 0.6, 0.3, 0.1), "test")),
    title               = "Diagnostics")
  expect_s3_class(b, "sdm_diagnostics")
  expect_equal(b[["$schema"]], "https://oceanmetrics.io/stac-sdm/v1.1.0/diagnostics.json")
  expect_equal(b$variable_importance[[2]], list(predictor = "salinity", value = 0.22))
  expect_true(sdm_validate(unclass(b))$ok)
  expect_equal(sdm_validate(unclass(b))$schema, "diagnostics-1.1.0")
  expect_true(any(grepl("response curves: depth", cli::cli_fmt(print(b)), fixed = TRUE)))
})

test_that("a curve of one point keeps its arrays; category labels are allowed on x", {
  b <- sdm_diagnostics(list(sdm_response_curve("substrate", "sand", 0.4), sdm_response_curve("sst", 12, 0.2)))
  j <- sdm_to_json(b, pretty = FALSE)
  expect_match(j, '"x":["sand"],"y":[0.4]', fixed = TRUE)
  expect_match(j, '"x":[12],"y":[0.2]', fixed = TRUE)
  f <- sdm_response_curve("substrate", factor(c("mud", "sand")), c(0.1, 0.4))
  expect_equal(unclass(f$x), c("mud", "sand"))
})

test_that("arrays of unequal length are refused, by the constructor and by the reader check", {
  expect_error(sdm_response_curve("depth", c(0, 100, 200), c(0.1, 0.6)), "equal length")
  expect_error(sdm_response_curve("depth", c(0, 100), c(0.1, 0.6), lower = 0.05), "equal length")
  hand <- list(response_curves = list(list(predictor = "depth", x = I(c(0, 100, 200)), y = I(c(0.1, 0.6)))))
  expect_error(sdm_diagnostics(hand$response_curves), "length")
  v <- sdm_validate(hand, schema = "diagnostics-1.1.0")
  expect_false(v$ok)
  expect_equal(v$errors$rule, "reader:equal-length")
  expect_equal(v$errors$pointer, "/response_curves/0/y")
  roc <- list(evaluation = list(roc = list(fpr = I(c(0, 1)), tpr = I(c(0, 0.5, 1)))))
  expect_equal(sdm_validate(roc, schema = "diagnostics-1.1.0")$errors$pointer, "/evaluation/roc/tpr")
})

test_that("the schema of the bundle is enforced", {
  expect_error(sdm_diagnostics(list(list(predictor = "depth", x = I(1)))), "missing required property 'y'")
  expect_error(sdm_diagnostics(variable_importance = list(list(predictor = "depth"))), "value")
  expect_error(sdm_diagnostics(list(sdm_response_curve("depth", 1, 1, type = "wiggly"))), "type")
})

test_that("curves and importance are taken from data frames", {
  long <- data.frame(predictor = rep(c("depth", "sst"), each = 3), x = c(0, 50, 100, 5, 10, 15), y = c(0.1, 0.5, 0.2, 0.3, 0.6, 0.4),
                     lower = 0, upper = 1, type = "partial")
  b <- sdm_diagnostics(long, data.frame(predictor = c("depth", "sst"), value = c(0.7, 0.3), sd = c(0.02, NA), metric = "permutation"))
  expect_equal(vapply(b$response_curves, `[[`, "", "predictor"), c("depth", "sst"))
  expect_equal(b$response_curves[[2]]$type, "partial")
  expect_equal(unclass(b$response_curves[[2]]$x), c(5, 10, 15))
  expect_equal(b$variable_importance[[1]], list(predictor = "depth", value = 0.7, sd = 0.02, metric = "permutation"))
  expect_equal(b$variable_importance[[2]], list(predictor = "sst", value = 0.3, metric = "permutation"))
  by_name <- sdm_diagnostics(list(depth = data.frame(x = 1:2, y = c(0.2, 0.4))))
  expect_equal(by_name$response_curves[[1]]$predictor, "depth")
})

test_that("the ROC curve starts at the origin, ends at (1, 1), and its AUC is the rank statistic", {
  roc <- sdm_roc(c(1, 1, 0, 1, 0, 0), c(0.9, 0.8, 0.7, 0.6, 0.3, 0.1), partition = "test")
  expect_equal(roc$auc, 8 / 9)
  expect_equal(unclass(roc$fpr)[c(1, 7)], c(0, 1))
  expect_equal(unclass(roc$tpr)[c(1, 7)], c(0, 1))
  expect_length(roc$thresholds, length(roc$fpr))
  expect_equal(roc$partition, "test")
  expect_equal(sdm_roc(c(TRUE, FALSE), c(0.9, 0.1))$auc, 1)
  expect_equal(sdm_roc(c(1, 0, 1, 0), c(0.5, 0.5, 0.5, 0.5))$auc, 0.5)
  set.seed(1)
  big <- sdm_roc(rbinom(2000, 1, 0.5), runif(2000), max_points = 51)
  expect_length(big$fpr, 51)
  expect_error(sdm_roc(c(1, 1), c(0.1, 0.2)), "both 0 and 1")
})

# attach ----
test_that("a written bundle is attached with the role diagnostic and sdm:diagnostic", {
  dir <- fx_dir()
  b <- sdm_diagnostics(variable_importance = c(depth = 0.6), path = file.path(dir, "diag.json"))
  expect_equal(attr(b, "path"), file.path(dir, "diag.json"))
  item <- sdm_add_diagnostic(fx_item(), b)
  a <- item$assets$diagnostics
  expect_equal(a$roles, list("diagnostic"))
  expect_equal(a[["sdm:diagnostic"]], "bundle")
  expect_equal(a$type, "application/json")
  expect_equal(a[["file:size"]], file.size(file.path(dir, "diag.json")))
  expect_true("https://stac-extensions.github.io/file/v2.1.0/schema.json" %in% unlist(item$stac_extensions))
  expect_equal(unlist(item$stac_extensions)[length(item$stac_extensions)], sdm_extension())
  expect_true(sdm_validate(item)$ok)
  expect_error(sdm_add_diagnostic(fx_item(), sdm_diagnostics(variable_importance = c(depth = 1))), "not written")
})

test_that("a figure is attached per predictor; an invalid bundle and a missing file are refused", {
  item <- sdm_add_diagnostic(fx_item(), "https://example.org/sdm/curve_depth.png", "response_curve", predictor = "depth")
  a <- item$assets$response_curve_depth
  expect_equal(a[["sdm:diagnostic"]], "response_curve")
  expect_equal(a[["sdm:predictor"]], "depth")
  expect_equal(a$type, "image/png")
  expect_equal(a$title, "response curve: depth")
  expect_warning(sdm_add_diagnostic(fx_item(), "https://example.org/c.png", "response_curve"), "predictor")
  item2 <- sdm_add_diagnostic(item, "https://example.org/roc.png", "roc", key = "roc_plot", title = "ROC")
  expect_named(item2$assets, c("data", "response_curve_depth", "roc_plot"))
  bad <- file.path(fx_dir(), "bad.json")
  writeLines('{"response_curves": [{"predictor": "depth", "x": [1, 2], "y": [1]}]}', bad)
  expect_error(sdm_add_diagnostic(fx_item(), bad), "not valid|length")
  expect_error(sdm_add_diagnostic(fx_item(), file.path(tempdir(), "absent.json")), "file not found")
})

# adapters ----
test_that("a plain list is an adapter; an unknown class says what to do", {
  b <- sdm_diagnostics_from(list(variable_importance = c(depth = 0.6, sst = 0.4), my_extra = list(a = 1)), title = "t")
  expect_s3_class(b, "sdm_diagnostics")
  expect_equal(b$title, "t")
  expect_equal(b$my_extra, list(a = 1))
  expect_error(sdm_diagnostics_from(list(a = 1)), "at least one of")
  expect_error(sdm_diagnostics_from(structure(list(), class = "randomForest")), "No diagnostics adapter")
})

fx_pa <- function(n = 400) {
  set.seed(42)
  d <- data.frame(depth = runif(n, 0, 200), sst = runif(n, 5, 25))
  d$p <- rbinom(n, 1, plogis(3 - 0.04 * d$depth + 0.05 * d$sst))
  d
}

test_that("maxnet: marginal curves over the training range, permutation importance, training ROC", {
  skip_if_not_installed("maxnet")
  d <- fx_pa()
  m <- maxnet::maxnet(d$p, d[, c("depth", "sst")], maxnet::maxnet.formula(d$p, d[, c("depth", "sst")], classes = "lq"))
  b <- sdm_diagnostics_from(m, n_points = 20)
  expect_equal(vapply(b$response_curves, `[[`, "", "predictor"), c("depth", "sst"))
  depth <- b$response_curves[[1]]
  expect_length(depth$x, 20)
  expect_equal(range(depth$x), range(d$depth), tolerance = 1e-6)
  expect_true(all(depth$y >= 0 & depth$y <= 1))
  expect_equal(depth$type, "marginal")
  # the simulated response falls with depth
  expect_gt(depth$y[1], depth$y[20])
  expect_null(b$variable_importance)
  full <- sdm_diagnostics_from(m, data = d[, c("depth", "sst")], p = d$p, n_points = 10, path = file.path(fx_dir(), "d.json"))
  imp  <- stats::setNames(vapply(full$variable_importance, `[[`, 0, "value"), vapply(full$variable_importance, `[[`, "", "predictor"))
  expect_gt(imp[["depth"]], imp[["sst"]])
  expect_equal(full$variable_importance[[1]]$metric, "permutation")
  expect_equal(full$evaluation$metrics[[1]]$partition, "train")
  expect_gt(full$evaluation$roc$auc, 0.7)
  expect_true(sdm_validate(attr(full, "path"))$ok)
})

test_that("mgcv gam: smooths with an interval, deviance explained, binomial ROC", {
  skip_if_not_installed("mgcv")
  d <- fx_pa()
  g <- mgcv::gam(p ~ s(depth, k = 4) + s(sst, k = 4), data = d, family = binomial)
  b <- sdm_diagnostics_from(g, n_points = 15)
  expect_equal(vapply(b$response_curves, `[[`, "", "predictor"), c("depth", "sst"))
  curve <- b$response_curves[[1]]
  expect_equal(curve$type, "smooth")
  expect_length(curve$lower, 15)
  expect_true(all(curve$lower <= curve$y & curve$y <= curve$upper))
  names_m <- vapply(b$evaluation$metrics, `[[`, "", "name")
  expect_equal(names_m, c("deviance_explained", "auc"))
  expect_equal(b$evaluation$metrics[[1]]$value, summary(g)$dev.expl)
  expect_equal(b$evaluation$roc$partition, "train")
  expect_length(b$variable_importance, 2)
  # a gaussian gam has no roc curve
  d$y <- 2 + 0.01 * d$depth + rnorm(nrow(d), sd = 0.1)
  g2 <- mgcv::gam(y ~ s(depth, k = 4), data = d)
  b2 <- sdm_diagnostics_from(g2)
  expect_null(b2$evaluation$roc)
  expect_gt(b2$variable_importance[[1]]$value, 0)
})

test_that("ENMevaluation: metrics, importance and curves of the chosen model", {
  skip_if_not_installed("ENMeval")
  skip_if_not_installed("maxnet")
  skip_if_not_installed("terra")
  set.seed(7)
  envs <- c(terra::rast(nrows = 30, ncols = 30, xmin = 0, xmax = 30, ymin = 0, ymax = 30, vals = runif(900, 0, 200)),
            terra::rast(nrows = 30, ncols = 30, xmin = 0, xmax = 30, ymin = 0, ymax = 30, vals = runif(900, 5, 25)))
  names(envs) <- c("depth", "sst")
  v    <- terra::values(envs)
  pres <- sample(900, 60, prob = plogis(3 - 0.04 * v[, "depth"]))
  occs <- as.data.frame(terra::xyFromCell(envs, pres))
  bg   <- as.data.frame(terra::xyFromCell(envs, sample(900, 300)))
  names(occs) <- names(bg) <- c("longitude", "latitude")
  e <- tryCatch(
    suppressWarnings(suppressMessages(ENMeval::ENMevaluate(
      occs, envs, bg, algorithm = "maxnet", partitions = "randomkfold", partition.settings = list(kfolds = 2),
      tune.args = list(fc = "L", rm = 1:2), quiet = TRUE, parallel = FALSE))),
    error = function(e) e)
  if (inherits(e, "error")) skip(paste("ENMevaluate did not run here:", conditionMessage(e)))
  b <- sdm_diagnostics_from(e, n_points = 10)
  expect_s3_class(b, "sdm_diagnostics")
  expect_match(b$description, "^ENMeval model fc\\.L_rm\\.[12] \\(maxnet\\)$")
  m <- b$evaluation$metrics
  expect_true(all(c("train", "cv") %in% vapply(m, `[[`, "", "partition")))
  expect_true("auc" %in% vapply(m, `[[`, "", "name"))
  expect_equal(vapply(b$response_curves, `[[`, "", "predictor"), c("depth", "sst"))
  second <- sdm_diagnostics_from(e, model = 2, n_points = 5)
  expect_match(second$description, as.character(e@results$tune.args[2]), fixed = TRUE)
  expect_error(sdm_diagnostics_from(e, model = "fc.H_rm.9"), "no such model")
})
