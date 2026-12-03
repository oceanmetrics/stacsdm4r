# schemas ----

# parsed bundled schema for a manifest key such as "sdm-1.1.0", cached
read_schema <- function(key) {
  schemas <- spec_manifest()$schemas
  if (!key %in% names(schemas)) {
    cli::cli_abort("Unknown schema {.val {key}}; bundled: {.val {names(schemas)}}.", call = NULL)
  }
  slot <- paste0("schema:", key)
  if (is.null(.cache[[slot]])) {
    .cache[[slot]] <- jsonlite::fromJSON(spec_path(schemas[[key]]$path), simplifyVector = FALSE)
  }
  .cache[[slot]]
}

# compiled validator (ajv, through jsonvalidate) for a manifest key, cached
schema_validator <- function(key) {
  slot <- paste0("validator:", key)
  if (is.null(.cache[[slot]])) {
    read_schema(key)
    .cache[[slot]] <- jsonvalidate::json_validator(spec_path(spec_manifest()$schemas[[key]]$path), engine = "ajv")
  }
  .cache[[slot]]
}

# what a parsed document is
doc_kind <- function(doc) {
  if (!is.list(doc) || (length(doc) > 0 && is.null(names(doc)))) return("other")
  switch(
    if (is_string(doc$type)) doc$type else "",
    Feature           = "item",
    Collection        = "collection",
    Catalog           = "catalog",
    FeatureCollection = "item_collection",
    "diagnostics")
}

# identifiers of the released versions of the extension, named by schema key, newest first
sdm_identifiers <- function() {
  keys <- paste0("sdm-", sdm_versions())
  vapply(stats::setNames(keys, keys), function(k) spec_manifest()$schemas[[k]]$id, character(1))
}

# the bundled schema a stac document is validated against: the one whose identifier it lists in
# stac_extensions (the newest, should it list several). NA when it lists none of them: the
# specification forbids falling back to another version (conformance/README.md), so such a
# document is not validated against any schema; see identifier_error()
choose_schema <- function(doc) {
  ids <- sdm_identifiers()
  hit <- names(ids)[ids %in% as.character(unlist(doc$stac_extensions))]
  if (length(hit)) hit[1] else NA_character_
}

# the one error of a document that names no identifier of a released version: at
# /stac_extensions, saying what was found and which identifiers are known
identifier_error <- function(doc) {
  ext   <- as.character(unlist(doc$stac_extensions))
  known <- paste(sdm_identifiers(), collapse = ", ")
  looks <- ext[grepl("stac-sdm", ext, fixed = TRUE)]
  msg <- if (length(looks)) {
    sprintf("'%s' is not the identifier of a released version of the SDM extension; known identifiers: %s",
            paste(looks, collapse = "', '"), known)
  } else {
    sprintf("stac_extensions names no identifier of the SDM extension; known identifiers: %s", known)
  }
  hint <- if (SDM_1_0_0_DOWNLOAD %in% looks) {
    sprintf("%s is a download location of the 1.0.0 schema, not its identifier: use %s", SDM_1_0_0_DOWNLOAD, sdm_extension("1.0.0"))
  } else {
    "the document is not checked against another version of the schema"
  }
  finding("/stac_extensions", msg, "identifier", hint)
}

# an empty table of errors or advice
no_findings <- function() {
  data.frame(pointer = character(), message = character(), rule = character(), hint = character(),
             stringsAsFactors = FALSE)
}

finding <- function(pointer, message, rule, hint = NA_character_) {
  data.frame(pointer = pointer, message = message, rule = rule, hint = hint, stringsAsFactors = FALSE)
}

# json schema errors as (pointer, message, rule), with the noise of the branch that does not apply
# removed. the extension schema is a oneOf of an item and a collection branch, and the collection
# branch an anyOf of four places an sdm field can be, so a validator that lists every error also
# lists those of the branches the document was never meant to match.
schema_errors <- function(json, key, doc) {
  v   <- schema_validator(key)
  res <- v(json, verbose = TRUE, greedy = TRUE)
  if (isTRUE(as.logical(res))) return(no_findings())
  e <- attr(res, "errors")
  p <- e$params
  col <- function(n) if (!is.null(p) && n %in% names(p)) p[[n]] else rep(NA, nrow(e))
  missing_prop <- as.character(col("missingProperty"))
  extra_prop   <- as.character(col("additionalProperty"))
  allowed      <- col("allowedValues")

  kind <- doc_kind(doc)
  keep <- rep(TRUE, nrow(e))
  if (startsWith(key, "sdm-")) {
    sp        <- e$schemaPath
    in_branch <- function(prefix) startsWith(sp, prefix)
    if (kind == "item") {
      keep <- !in_branch("#/oneOf/1/") & sp != "#/oneOf"
      # the collection branch also applies the field definitions to the root of the document
      keep <- keep & !(e$instancePath == "" & !in_branch("#/oneOf/") & !grepl("stac_extensions", sp))
    } else if (kind == "collection") {
      keep <- !in_branch("#/oneOf/0/") & sp != "#/oneOf"
      if (any(startsWith(names(doc), "sdm:"))) {
        keep <- keep & !in_branch("#/oneOf/1/anyOf/1") & !in_branch("#/oneOf/1/anyOf/2") &
          !in_branch("#/oneOf/1/anyOf/3") & sp != "#/oneOf/1/anyOf"
      } else {
        # no top-level sdm field: one error that says where a field can go
        keep <- keep & !(e$keyword == "required" & in_branch("#/oneOf/1/anyOf/"))
      }
    }
    if (!any(keep)) keep <- rep(TRUE, nrow(e))
  }
  # `contains` fails once for the array and once for each of its entries: keep the one that
  # says what is missing
  has_contains <- e$instancePath[e$keyword == "contains"]
  keep <- keep & !(e$keyword != "contains" & sub("/[0-9]+$", "", e$instancePath) %in% has_contains &
                     grepl("/contains/", e$schemaPath, fixed = TRUE))

  out <- lapply(which(keep), function(i) {
    at      <- e$instancePath[i]
    keyword <- e$keyword[i]
    msg     <- e$message[i]
    pointer <- at
    if (keyword == "required" && !is.na(missing_prop[i])) {
      pointer <- paste0(at, "/", ptr_escape(missing_prop[i]))
      msg     <- sprintf("missing required property '%s'", missing_prop[i])
    } else if (keyword == "additionalProperties" && !is.na(extra_prop[i])) {
      pointer <- paste0(at, "/", ptr_escape(extra_prop[i]))
      msg     <- if (startsWith(extra_prop[i], "sdm:")) {
        sprintf("unknown field '%s': the sdm: namespace is closed, keep producer fields in their own namespace", extra_prop[i])
      } else {
        sprintf("unknown property '%s'", extra_prop[i])
      }
    } else if (keyword == "enum" && is.list(allowed) && length(allowed[[i]])) {
      msg <- paste0("must be one of: ", paste(unlist(allowed[[i]]), collapse = ", "))
    } else if (keyword == "not") {
      here <- ptr_get(doc, at)
      if (is.list(here) && all(c("sdm:taxon", "sdm:taxa") %in% names(here))) {
        pointer <- paste0(at, "/sdm:taxa")
        msg     <- "sdm:taxon and sdm:taxa are mutually exclusive on one node"
      } else if (grepl("/(assets|item_assets)$", at)) {
        msg <- "no entry carries a valid sdm: field"
      }
    } else if (keyword == "contains" && grepl("stac_extensions$", at)) {
      msg <- sprintf("must contain the identifier %s", spec_manifest()$schemas[[key]]$id)
    } else if (keyword == "pattern" && grepl("/sdm:reviews/[0-9]+/reviewer/(name|affiliation)$", at)) {
      msg <- "holds an @: a review is public and holds no contact detail; name the reviewer by an id URL (ORCID iD, OceanExpert profile)"
    } else if (keyword == "pattern" && grepl("/sdm:reviews/[0-9]+/reviewer/id$", at)) {
      msg <- "must be an http(s) URL without an @, such as an ORCID iD or an OceanExpert profile; not an email address"
    } else if (keyword == "anyOf" && at == "" && kind == "collection") {
      msg <- "a Collection that declares the extension needs sdm: fields at the top level, in assets, in item_assets or in summaries"
    } else if (keyword == "anyOf" && at == "" && startsWith(key, "diagnostics")) {
      msg <- "a diagnostics bundle needs at least one of response_curves, variable_importance, evaluation"
    }
    finding(pointer, msg, paste0("schema:", keyword))
  })
  unique(do.call(rbind, out))
}

# reader checks of a diagnostics bundle that json schema cannot express: the arrays of one curve
# have equal length
length_errors <- function(bundle) {
  unequal <- function(obj, keys, where) {
    if (!is.list(obj) || !is.list(obj[[keys[1]]])) return(NULL)
    n <- length(obj[[keys[1]]])
    lapply(keys[-1], function(k) {
      if (is.list(obj[[k]]) && length(obj[[k]]) != n) {
        finding(paste0(where, "/", k),
                sprintf("length %d, expected %d (as %s)", length(obj[[k]]), n, keys[1]), "reader:equal-length")
      }
    })
  }
  curves <- if (is.list(bundle$response_curves)) bundle$response_curves else list()
  out <- unlist(lapply(seq_along(curves), function(i) {
    unequal(curves[[i]], PAIRED_ARRAYS$response_curve, sprintf("/response_curves/%d", i - 1))
  }), recursive = FALSE)
  ev <- if (is.list(bundle$evaluation)) bundle$evaluation else list()
  for (k in c("roc", "precision_recall", "calibration")) {
    out <- c(out, unequal(ev[[k]], PAIRED_ARRAYS[[k]], paste0("/evaluation/", k)))
  }
  out <- compact(out)
  if (length(out)) do.call(rbind, out) else no_findings()
}

# validate ----

#' Validate a STAC document or a diagnostics bundle against the SDM extension
#'
#' Works offline with the JSON Schemas bundled from the specification. The schema is chosen from
#' the identifier the document lists in `stac_extensions`: that of 1.1.0 or that of 1.0.0 (see
#' [sdm_extension()]). An Item or Collection that names neither is invalid at `/stac_extensions`
#' and is not checked against another version, whether it names an unknown version of the
#' extension (for example an unreleased one, or the address
#' `https://oceanmetrics.io/stac-sdm/v1.0.0/schema.json`, which is a download location of the
#' 1.0.0 schema and not an identifier) or none at all. A JSON object that is not a STAC document
#' is treated as a diagnostics bundle, which is also checked for the rule JSON Schema cannot
#' express (the arrays of one curve have equal length).
#'
#' Three verdicts. Besides valid and invalid there is *not applicable*: a Catalog, and an Item or
#' a Collection that neither names the extension in `stac_extensions` nor carries a field with
#' the `sdm:` prefix anywhere, is not a document of the extension. It is returned with
#' `applicable = FALSE`, `ok = NA`, level `"not_applicable"` and no errors, so that a catalog
#' that mixes SDM documents with others can be validated as a whole. Test `applicable` (or
#' `isTRUE(ok)` / `isFALSE(ok)`) before using `ok` in an `if`. Fields with the `sdm:` prefix
#' *without* an identifier are a different case: that document is invalid at `/stac_extensions`.
#' With an explicit `schema` every document is judged by that schema.
#'
#' A JSON string or a file is validated as the text it is: it is parsed for the checks, never
#' written again from R, so what is judged is what is published. A list from R is judged in the
#' form [sdm_to_json()] writes, which makes arrays of the keys STAC defines as arrays.
#'
#' Two levels:
#'
#' - `"valid"`: the document passes the schema (and the reader checks).
#' - `"conformant"`: it is valid, and every asset is where the document says: a local file
#'   exists, a remote one answers an HTTP range request; a Cloud-Optimized GeoTIFF, a Parquet
#'   file or a PMTiles archive has the layout its media type promises; `file:checksum` and
#'   `file:size` match the bytes. A directory holding a static catalog is checked file by file.
#'
#' When Portolan's `rashid` validator is on the `PATH`, a directory at level `"conformant"` is
#' also checked by it (`rashid check --json`; version 0.5.1 or later, an older one is reported
#' and not used). `rashid`'s own severity decides: a finding it calls an error is an error here,
#' a warning or an info is advice, and the rule id (`PTL-...`), JSON pointer and fix hint are
#' kept. Its structural, extension and data passes run, and with `base_url` its live pass
#' against that server (range requests, CORS, link targets). Findings of its metadata pass,
#' which enforces Portolan's own profile (`AGENTS.md`, titles, thumbnails, providers), are left
#' out: only the rule families GEN, STR, EXT, DAT, ZAR and LIV are kept.
#'
#' Advice never changes the verdict. It lists recommended things that are missing: diagnostics
#' (response curves, variable importance, an evaluation curve), the partition of each metric,
#' checksums, a reporting-standard record (ODMAP or RMMS) and how much of an ODMAP protocol the
#' document could fill.
#'
#' @param x a document as a list (e.g. from [sdm_item()] or [sdm_read()]), a JSON string (text
#'   that starts with an opening brace or bracket, also of class `json`), a path or a URL; or a
#'   directory holding a static catalog, of which every STAC document is validated
#' @param level `"valid"` (default) or `"conformant"`
#' @param schema `"auto"` (default) or a key of the bundled schemas, to judge the document by
#'   that schema whatever it names: `"sdm-1.1.0"`, `"sdm-1.0.0"`, `"diagnostics-1.1.0"`
#' @param advice whether to compute advice
#' @param base_url for `level = "conformant"`: the URL that the folder of the document (or the
#'   directory `x`) is served from, so that assets with relative hrefs are also probed over HTTP
#' @param checksum for `level = "conformant"`: whether to verify `file:checksum`, which reads
#'   every asset (remote ones up to `max_bytes`)
#' @param max_bytes largest remote asset to download for its checksum
#' @param rashid for a directory at `level = "conformant"`: `"auto"` (default) also runs `rashid`
#'   (0.5.1 or later) when it is on the `PATH`, `"never"` skips it
#' @return a list of class `sdm_validation` with `ok` (the verdict at the level asked for:
#'   `TRUE`, `FALSE`, or `NA` when the extension does not apply), `applicable` (`FALSE` for the
#'   third verdict, else `TRUE`), `level` (the level reached: `"invalid"`, `"valid"`,
#'   `"conformant"` or `"not_applicable"`), `kind`, `schema`, `errors` and `advice` (data frames
#'   with `pointer`, `message`, `rule`, `hint`; for a directory also `file`)
#' @examples
#' res <- sdm_validate(sdm_example("item-gam-diagnostics.json"))
#' res$ok
#' res$advice[, c("rule", "message")]
#'
#' bad <- sdm_read(sdm_example("item-am-static.json"))
#' bad$properties[["sdm:response_type"]] <- "vibes"
#' sdm_validate(bad)$errors
#' @export
#' @concept validate
sdm_validate <- function(x, level = c("valid", "conformant"), schema = "auto", advice = TRUE,
                         base_url = NULL, checksum = TRUE, max_bytes = 100 * 1024^2,
                         rashid = c("auto", "never")) {
  level  <- match.arg(level)
  rashid <- match.arg(rashid)
  stopifnot(is_string(schema), is.logical(advice), length(advice) == 1,
            is.null(base_url) || is_url(base_url))

  if (is_string(x) && !is_json_text(x) && !is_url(x) && dir.exists(x)) {
    return(validate_dir(x, level, advice, base_url, checksum, max_bytes, rashid))
  }
  r    <- read_json(x)
  doc  <- r$doc
  kind <- doc_kind(doc)
  if (kind == "other") stop("`x` is not a JSON object.", call. = FALSE)
  json <- r$json %||% sdm_to_json(doc, pretty = FALSE)
  # an r list is checked in the form it is written in: vectors as json arrays
  if (is.null(r$json)) doc <- jsonlite::fromJSON(json, simplifyVector = FALSE)

  if (kind == "item_collection") {
    return(validate_features(doc, level, schema, advice, base_url, checksum, max_bytes, r$source))
  }

  errors <- no_findings()
  tips   <- no_findings()
  key    <- NA_character_
  # the third verdict: the extension has nothing to say about a Catalog, nor about an Item or a
  # Collection that neither names it in stac_extensions nor carries an sdm: field. such a
  # document is not judged. (sdm: fields without the identifier are judged, and are invalid.)
  applicable <- schema != "auto" || !(kind == "catalog" || (kind %in% c("item", "collection") && !uses_sdm(doc)))
  if (!applicable) {
    tip <- if (kind == "catalog") {
      finding("", "a Catalog carries no sdm: fields; its Collections and Items are what is validated", "catalog-no-fields")
    } else {
      finding("", "the document does not declare the SDM extension and carries no sdm: field; nothing was checked", "not-applicable")
    }
    return(structure(
      list(ok = NA, applicable = FALSE, level = "not_applicable", kind = kind, schema = NA_character_,
           errors = errors, advice = if (advice) tip else tips),
      class = "sdm_validation"))
  }
  if (kind == "catalog") {
    # a catalog judged by a schema that was asked for by name
    errors <- schema_errors(json, schema, doc)
    key    <- schema
  } else {
    key <- if (schema != "auto") schema else if (kind == "diagnostics") "diagnostics-1.1.0" else choose_schema(doc)
    # no identifier of a released version: invalid at /stac_extensions, and no other schema is tried
    errors <- if (is.na(key)) identifier_error(doc) else schema_errors(json, key, doc)
    if (!is.na(key) && startsWith(key, "diagnostics")) {
      kind <- "diagnostics"
      if (!nrow(errors)) errors <- length_errors(doc)
    }
  }
  valid <- nrow(errors) == 0

  reached <- if (valid) "valid" else "invalid"
  if (valid && level == "conformant") {
    if (kind %in% c("item", "collection")) {
      a      <- check_assets(doc, r$source, base_url, checksum, max_bytes)
      errors <- rbind(errors, a$errors)
      tips   <- rbind(tips, a$advice)
    }
    if (!nrow(errors)) reached <- "conformant"
  }
  if (advice && kind != "catalog") tips <- rbind(tips, sdm_advice(doc, kind, key, r$source))

  structure(
    list(ok = nrow(errors) == 0, applicable = TRUE, level = reached, kind = kind, schema = key,
         errors = errors, advice = if (advice) tips else no_findings()),
    class = "sdm_validation")
}

# whether a document uses the extension: it names an identifier of it in stac_extensions
# (of any version, known or not), or carries a key with the sdm: prefix anywhere
uses_sdm <- function(doc) {
  if (any(grepl("stac-sdm", as.character(unlist(doc$stac_extensions)), fixed = TRUE))) return(TRUE)
  has_key <- function(x) {
    if (!is.list(x)) return(FALSE)
    if (any(startsWith(names(x) %||% character(), "sdm:"))) return(TRUE)
    for (e in x) if (has_key(e)) return(TRUE)
    FALSE
  }
  has_key(doc)
}

# the level a set of documents reached together; those the extension does not apply to do not
# hold it back
reached_level <- function(res) {
  levels <- vapply(res, `[[`, character(1), "level")
  levels <- levels[vapply(res, function(v) !isFALSE(v$applicable), logical(1))]
  if (!length(levels)) "not_applicable" else if (any(levels == "invalid")) "invalid" else if (all(levels == "conformant")) "conformant" else "valid"
}

# every feature of a stac api item collection
validate_features <- function(doc, level, schema, advice, base_url, checksum, max_bytes, source) {
  res <- lapply(seq_along(doc$features), function(i) {
    f <- doc$features[[i]]
    if (!is.null(source)) attr(f, "sdm_source") <- source
    v <- sdm_validate(f, level, schema, advice, base_url, checksum, max_bytes)
    prefix <- sprintf("/features/%d", i - 1)
    if (nrow(v$errors)) v$errors$pointer <- paste0(prefix, v$errors$pointer)
    if (nrow(v$advice)) v$advice$pointer <- paste0(prefix, v$advice$pointer)
    v
  })
  errors  <- do.call(rbind, c(list(no_findings()), lapply(res, `[[`, "errors")))
  tips    <- do.call(rbind, c(list(no_findings()), lapply(res, `[[`, "advice")))
  reached <- reached_level(res)
  structure(
    list(ok = if (reached == "not_applicable") NA else nrow(errors) == 0, applicable = reached != "not_applicable",
         level = reached, kind = "item_collection",
         schema = unique(vapply(res, function(v) v$schema %||% NA_character_, character(1))),
         errors = errors, advice = tips),
    class = "sdm_validation")
}

# every stac document under a directory (a static catalog); with rashid when asked and available
validate_dir <- function(dir, level, advice, base_url, checksum, max_bytes, rashid) {
  dir   <- normalizePath(dir)
  files <- stac_files(dir)
  if (!length(files)) cli::cli_abort("No STAC document found under {.path {dir}}.", call = NULL)
  res <- lapply(files, function(f) {
    rel <- substring(f, nchar(dir) + 2)
    url <- if (is.null(base_url)) NULL else sub("/[^/]*$", "", paste0(sub("/+$", "", base_url), "/", rel))
    v   <- sdm_validate(f, level, "auto", advice, url, checksum, max_bytes)
    v$errors$file <- rep(rel, nrow(v$errors))
    v$advice$file <- rep(rel, nrow(v$advice))
    v
  })
  bind <- function(what) {
    empty      <- no_findings()
    empty$file <- character()
    do.call(rbind, c(list(empty), lapply(res, `[[`, what)))
  }
  errors <- bind("errors")
  tips   <- bind("advice")
  # catalogs, and documents that do not use the extension, do not hold the level back
  reached <- reached_level(res)

  if (level == "conformant" && rashid == "auto" && nzchar(Sys.which("rashid"))) {
    r      <- rashid_findings(dir, live_base_url = base_url)
    errors <- rbind(errors, r$errors)
    tips   <- rbind(tips, r$advice)
    if (nrow(r$errors) && reached == "conformant") reached <- "valid"
  }
  structure(
    list(ok = if (reached == "not_applicable" && !nrow(errors)) NA else nrow(errors) == 0,
         applicable = reached != "not_applicable", level = reached, kind = "directory",
         schema = unique(stats::na.omit(vapply(res, function(v) v$schema %||% NA_character_, character(1)))),
         files = substring(files, nchar(dir) + 2), errors = errors, advice = tips),
    class = "sdm_validation")
}

# json files under a directory that are stac documents (catalog, collection, item)
stac_files <- function(dir) {
  files <- list.files(dir, "\\.json$", recursive = TRUE, full.names = TRUE)
  is_stac <- vapply(files, function(f) {
    doc <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
    is.list(doc) && is_string(doc$type) && doc$type %in% c("Feature", "Collection", "Catalog") &&
      !is.null(doc$stac_version)
  }, logical(1))
  unname(files[is_stac])
}

#' @export
print.sdm_validation <- function(x, ...) {
  what <- switch(x$kind, item = "Item", collection = "Collection", catalog = "Catalog",
                 diagnostics = "diagnostics bundle", directory = "catalog directory",
                 item_collection = "ItemCollection", x$kind)
  if (is.na(x$ok)) {
    cli::cli_alert_info("{what}: not applicable (it does not use the SDM extension); nothing was checked")
  } else if (x$ok) {
    cli::cli_alert_success("{what}: {x$level}{if (!all(is.na(x$schema))) paste0(' (', paste(x$schema, collapse = ', '), ')') else ''}")
  } else {
    cli::cli_alert_danger("{what}: {nrow(x$errors)} error{?s}; level reached: {x$level}")
  }
  show <- function(df, bullet) {
    for (i in seq_len(nrow(df))) {
      where <- paste0(if ("file" %in% names(df)) paste0(df$file[i], " ") else "",
                      if (nzchar(df$pointer[i])) df$pointer[i] else "(document)")
      hint  <- if (!is.na(df$hint[i])) paste0(" [", df$hint[i], "]") else ""
      cli::cli_bullets(stats::setNames(paste0("{.field ", "{where}", "}: {df$message[i]}{hint}"), bullet))
    }
  }
  show(x$errors, "x")
  if (nrow(x$advice)) {
    cli::cli_text("{nrow(x$advice)} piece{?s} of advice:")
    show(x$advice, "i")
  }
  invisible(x)
}

# advice ----

# things the specification recommends and the document lacks; never an error
sdm_advice <- function(doc, kind, key = NA_character_, source = NULL) {
  out <- list()
  add <- function(rule, pointer, message, hint = NA_character_) {
    out[[length(out) + 1]] <<- finding(pointer, message, rule, hint)
  }
  if (kind == "diagnostics") {
    ev <- if (is.list(doc$evaluation)) doc$evaluation else list()
    for (k in intersect(c("roc", "precision_recall", "calibration"), names(ev))) {
      if (is.null(ev[[k]]$partition)) {
        add("curve-partition", paste0("/evaluation/", k), "say which partition the curve was computed on",
            "add partition: train, validation, test or cv")
      }
    }
    if (is.null(doc[["$schema"]])) {
      add("bundle-schema", "", "name the schema of the bundle in $schema, so the file says what it is",
          spec_manifest()$schemas[["diagnostics-1.1.0"]]$id)
    }
    return(if (length(out)) do.call(rbind, out) else no_findings())
  }
  if (!kind %in% c("item", "collection")) return(no_findings())

  is_item <- kind == "item"
  props   <- if (is_item) doc$properties else doc
  base    <- if (is_item) "/properties" else ""
  if (!is.list(props)) props <- list()
  assets  <- if (is.list(doc$assets)) doc$assets else list()
  roles   <- lapply(assets, function(a) unlist(a$roles))
  has_role <- function(role) vapply(roles, function(r) role %in% r, logical(1))
  afield  <- function(field) lapply(assets, function(a) if (is.list(a)) a[[field]] else NULL)
  akeys   <- names(assets)

  if (!is.na(key) && key == "sdm-1.0.0") {
    add("identifier-1.0.0", "/stac_extensions",
        "written for version 1.0.0 of the extension; 1.1.0 is additive, so updating the identifier keeps the document valid",
        sdm_extension("1.1.0"))
  }

  # evaluation ----
  metrics <- props[["sdm:evaluation"]]$metrics
  if (is.list(metrics) && length(metrics)) {
    parts <- vapply(metrics, function(m) m$partition %||% NA_character_, character(1))
    for (i in which(is.na(parts))) {
      add("metric-partition", sprintf("%s/sdm:evaluation/metrics/%d", base, i - 1),
          sprintf("metric '%s' does not say which partition it was computed on", metrics[[i]]$name %||% "?"),
          "add partition: train, validation, test or cv")
    }
    if (!any(!is.na(parts) & parts != "train")) {
      add("metric-held-out", paste0(base, "/sdm:evaluation/metrics"),
          "no metric from data the model was not fitted to", "report one with partition validation, test or cv")
    }
  }

  # predictors and diagnostics ----
  preds      <- props[["sdm:predictors"]]
  pred_names <- if (is.list(preds)) vapply(preds, function(p) if (is.list(p)) p$name %||% NA_character_ else as.character(p), character(1)) else character()
  if (anyDuplicated(pred_names)) {
    add("predictor-unique", paste0(base, "/sdm:predictors"),
        sprintf("predictor names are not unique: %s", paste(unique(pred_names[duplicated(pred_names)]), collapse = ", ")))
  }
  for (i in seq_along(preds)) {
    p <- preds[[i]]
    if (is.list(p) && !is.null(p$asset) && !p$asset %in% akeys) {
      add("predictor-asset", sprintf("%s/sdm:predictors/%d/asset", base, i - 1),
          sprintf("predictor '%s' names the asset '%s', which this document does not have", p$name %||% "?", p$asset))
    }
  }
  diag_kind <- afield("sdm:diagnostic")
  diag_pred <- afield("sdm:predictor")
  kinds     <- unlist(diag_kind)
  if (is_item && length(pred_names)) {
    bundle <- read_local_bundle(assets, source)
    curved <- c(unlist(diag_pred[vapply(diag_kind, identical, logical(1), "response_curve")]),
                vapply(bundle$response_curves %||% list(), function(c) c$predictor %||% NA_character_, character(1)))
    has_bundle <- "bundle" %in% kinds
    if (!has_bundle || !is.null(bundle)) {
      lacking <- setdiff(pred_names, curved)
      if (length(lacking)) {
        add("diagnostic-response-curve", "/assets",
            sprintf("no response curve for predictor%s: %s", if (length(lacking) > 1) "s" else "", paste(lacking, collapse = ", ")),
            "attach a figure with sdm:diagnostic response_curve and sdm:predictor, or a diagnostics bundle")
      }
    }
    has_importance <- any(vapply(preds, function(p) is.list(p) && !is.null(p$importance), logical(1))) ||
      "variable_importance" %in% kinds || (has_bundle && (is.null(bundle) || !is.null(bundle$variable_importance)))
    if (!has_importance) {
      add("diagnostic-variable-importance", "/assets", "no variable importance",
          "give importance in each Predictor Object, or attach sdm:diagnostic variable_importance or a bundle")
    }
    has_curve <- any(c("roc", "precision_recall", "calibration") %in% kinds) ||
      (has_bundle && (is.null(bundle) || any(c("roc", "precision_recall", "calibration") %in% names(bundle$evaluation))))
    if (!has_curve) {
      add("diagnostic-evaluation-curve", "/assets",
          "no evaluation curve (roc, precision_recall or calibration)",
          "attach one computed on data the model was not fitted to, as a figure or in a diagnostics bundle")
    }
  }

  # assets ----
  n_data <- sum(has_role("data"))
  for (k in akeys) {
    a  <- assets[[k]]
    at <- paste0("/assets/", ptr_escape(k))
    if (!is.list(a)) next
    r  <- roles[[k]]
    if ("uncertainty" %in% r && is.null(a[["sdm:uncertainty_type"]])) {
      add("uncertainty-type", at, "an asset with role uncertainty should name its statistic",
          paste("sdm:uncertainty_type:", paste(sdm_vocab("uncertainty_type"), collapse = ", ")))
    }
    if ("uncertainty" %in% r && n_data > 1 && is.null(a[["sdm:of"]])) {
      add("uncertainty-of", at, "the Item has more than one data asset: say which one this uncertainty belongs to",
          "sdm:of: the key of the data asset")
    }
    if (!is.null(a[["sdm:of"]]) && !a[["sdm:of"]] %in% akeys) {
      add("of-unknown", paste0(at, "/sdm:of"), sprintf("sdm:of names the asset '%s', which this document does not have", a[["sdm:of"]]))
    }
    # the asset fields came with 1.1.0: no advice to add one to a document of 1.0.0, whose
    # schema would refuse it
    since_1_1 <- !identical(key, "sdm-1.0.0")
    utype     <- a[["sdm:uncertainty_type"]]
    leveled   <- isTRUE(utype %in% UNCERTAINTY_LEVELED)
    if (leveled && is.null(a[["sdm:uncertainty_level"]])) {
      add("uncertainty-level", at,
          sprintf("an uncertainty asset of type %s should state its level", utype),
          if (utype == "quantile") "sdm:uncertainty_level: the probability of the quantile, e.g. 0.05" else "sdm:uncertainty_level: the level of the interval, e.g. 0.95")
    }
    if (!is.null(a[["sdm:uncertainty_level"]]) && !leveled) {
      add("uncertainty-level-not-applicable", paste0(at, "/sdm:uncertainty_level"),
          if (is.null(utype)) "sdm:uncertainty_level is given without sdm:uncertainty_type" else sprintf("sdm:uncertainty_level does not apply to the uncertainty type %s", utype),
          sprintf("it states the level of %s; leave it out for se, sd, cv and range", paste(UNCERTAINTY_LEVELED, collapse = ", ")))
    }
    if (since_1_1 && any(c("data", "uncertainty") %in% r) && is_table_asset(a)) {
      columns <- vapply(a[["table:columns"]] %||% list(), function(col) if (is.list(col)) col$name %||% "" else "", character(1))
      if (is.null(a[["sdm:value_column"]])) {
        add("value-column", at, "a table asset should name the column that holds its value",
            if (length(columns)) paste("sdm:value_column: one of", paste(columns, collapse = ", ")) else "sdm:value_column")
      } else if (length(columns) && !a[["sdm:value_column"]] %in% columns) {
        add("value-column-unknown", paste0(at, "/sdm:value_column"),
            sprintf("sdm:value_column names '%s', which is not in table:columns", a[["sdm:value_column"]]),
            paste("one of", paste(columns, collapse = ", ")))
      }
    }
    if ("diagnostic" %in% r && is.null(a[["sdm:diagnostic"]])) {
      add("diagnostic-kind", at, "an asset with role diagnostic should say what it shows",
          "sdm:diagnostic: response_curve, variable_importance, roc, precision_recall, calibration, residuals, spatial_cv, bundle")
    }
    if (identical(a[["sdm:diagnostic"]], "response_curve") && is.null(a[["sdm:predictor"]])) {
      add("response-curve-predictor", at, "a response curve should name its predictor", "sdm:predictor")
    }
    if ("predictor" %in% r && is.null(a[["sdm:predictor"]])) {
      add("predictor-asset-name", at, "an asset with role predictor should name its predictor", "sdm:predictor")
    }
    if (!is.null(a[["sdm:predictor"]]) && length(pred_names) && !a[["sdm:predictor"]] %in% pred_names) {
      add("predictor-unknown", paste0(at, "/sdm:predictor"),
          sprintf("sdm:predictor '%s' is not a name in sdm:predictors", a[["sdm:predictor"]]))
    }
    if ("report" %in% r && is.null(a[["sdm:report_standard"]])) {
      add("report-standard", at, "an asset with role report should name its standard", "sdm:report_standard: odmap or rmms")
    }
    if (!is.null(a[["sdm:h3_resolution"]])) {
      add("h3-resolution-deprecated", paste0(at, "/sdm:h3_resolution"), "sdm:h3_resolution is deprecated since 1.1.0",
          sprintf("sdm:spatial_key: {column, scheme: h3, resolution: %s}", a[["sdm:h3_resolution"]]))
    }
    sk <- a[["sdm:spatial_key"]]
    if (is.list(sk)) {
      if (isTRUE(sk$scheme %in% c("h3", "s2")) && is.null(sk$resolution)) {
        add("spatial-key-resolution", paste0(at, "/sdm:spatial_key"), sprintf("scheme '%s' is a discrete global grid: give its resolution", sk$scheme))
      }
      if (isTRUE(sk$scheme %in% c("places", "grid")) && is.null(sk$href)) {
        add("spatial-key-href", paste0(at, "/sdm:spatial_key"), sprintf("scheme '%s' needs an href to where the geometries live", sk$scheme))
      }
      if (is.null(sk$scheme)) {
        add("spatial-key-scheme", paste0(at, "/sdm:spatial_key"), "say which identifier scheme the key column uses", "scheme: h3, s2, places or grid")
      }
    }
  }
  if (!is.null(props[["sdm:h3_resolution"]])) {
    add("h3-resolution-deprecated", paste0(base, "/sdm:h3_resolution"), "sdm:h3_resolution is deprecated since 1.1.0",
        "sdm:spatial_key on the asset")
  }
  no_sum <- akeys[has_role("data") & vapply(afield("file:checksum"), is.null, logical(1))]
  if (length(no_sum)) {
    add("checksum-missing", "/assets", sprintf("no file:checksum on data asset%s: %s", if (length(no_sum) > 1) "s" else "", paste(no_sum, collapse = ", ")),
        "a checksum lets a harvested copy be verified")
  }

  # areas ----
  areas <- props[["sdm:areas"]]
  # an area of a Collection can name an asset every Item has
  area_keys <- c(akeys, if (!is_item && is.list(doc$item_assets)) names(doc$item_assets))
  if (is.list(areas) && is.null(names(areas))) {
    for (i in seq_along(areas)) {
      a <- areas[[i]]
      if (!is.list(a)) next
      at    <- sprintf("%s/sdm:areas/%d", base, i - 1)
      label <- a$title %||% a$scheme %||% paste(unlist(a$roles), collapse = ", ")
      if (!(is_string(a$gazetteer) && length(a$ids)) && is.null(a$asset) && is.null(a$href)) {
        add("area-geometry", at, sprintf("area '%s' gives no geometry a client can fetch", label),
            "gazetteer with ids (preferred), or asset: the key of an asset with role area, or href")
      }
      if (is_string(a$asset) && !a$asset %in% area_keys) {
        add("area-asset", paste0(at, "/asset"),
            sprintf("area '%s' names the asset '%s', which this document does not have", label, a$asset),
            "an asset with role area that holds the polygons")
      }
    }
  }

  # taxa ----
  agg  <- props[["sdm:aggregation"]]
  taxa <- props[["sdm:taxa"]]
  if (is.list(taxa) && is.list(agg) && !is.null(agg$n_taxa) && length(taxa) != agg$n_taxa) {
    add("taxa-count", paste0(base, "/sdm:taxa"),
        sprintf("sdm:taxa lists %d taxa and sdm:aggregation.n_taxa says %s", length(taxa), agg$n_taxa),
        "when the list is complete the two should agree; for a long list, omit sdm:taxa and attach a table asset with role taxa")
  }
  if (is_item && is.null(props[["sdm:taxon"]]) && is.null(taxa) && is.null(agg) && !any(has_role("taxa"))) {
    add("taxon-missing", base, "the Item does not say which taxon or taxa it predicts",
        "sdm:taxon, or sdm:taxa with sdm:aggregation")
  }

  # reporting standards and federation ----
  if (is_item) {
    links     <- if (is.list(doc$links)) doc$links else list()
    described <- any(vapply(links, function(l) identical(l$rel, "describedby"), logical(1)))
    if (!any(has_role("report")) && !described) {
      add("report-missing", "/assets", "no reporting-standard record is attached",
          "attach an ODMAP or RMMS record as an asset with role report and sdm:report_standard")
    }
    cover <- odmap_coverage(doc)
    if (cover$n > 0 && length(cover$missing)) {
      add("odmap-coverage", "",
          sprintf("fills %d of the %d ODMAP elements the extension maps directly; not found: %s",
                  cover$n - length(cover$missing), cover$n, paste(cover$missing, collapse = "; ")),
          "see sdm_odmap_draft()")
    }
    if (is.null(props$version)) {
      add("version-missing", base, "no version: a harvested copy cannot be told from a newer original",
          "version (version extension), and deprecated: true on a superseded Item")
    }
  }
  if (length(out)) do.call(rbind, out) else no_findings()
}

# the diagnostics bundle of an item when it is a local file next to the document; else NULL
read_local_bundle <- function(assets, source) {
  for (a in assets) {
    if (is.list(a) && identical(a[["sdm:diagnostic"]], "bundle") && is_string(a$href)) {
      path <- resolve_href(a$href, if (is_url(source %||% "")) NULL else source)
      if (!is.na(path) && !is_url(path) && file.exists(path)) {
        return(tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL))
      }
    }
  }
  NULL
}

# conformant: assets ----

# check that every asset of a document is where it says and is what its media type promises
check_assets <- function(doc, source = NULL, base_url = NULL, checksum = TRUE, max_bytes = 100 * 1024^2) {
  errors <- list()
  tips   <- list()
  err <- function(rule, pointer, message, hint = NA_character_) errors[[length(errors) + 1]] <<- finding(pointer, message, rule, hint)
  tip <- function(rule, pointer, message, hint = NA_character_) tips[[length(tips) + 1]] <<- finding(pointer, message, rule, hint)
  assets <- if (is.list(doc$assets)) doc$assets else list()
  not_probed <- character()

  for (k in names(assets)) {
    a  <- assets[[k]]
    at <- paste0("/assets/", ptr_escape(k))
    if (!is.list(a) || !is_string(a$href)) {
      err("asset-href", at, "asset has no href")
      next
    }
    href   <- sub("^file://", "", a$href)
    target <- resolve_href(href, source)
    if (is.na(target)) {
      err("asset-unresolved", paste0(at, "/href"),
          sprintf("relative href '%s' cannot be resolved: the place of the document is unknown", a$href),
          "validate the file or URL the document lives at, not a list in memory")
      next
    }
    local <- if (is_url(target)) NULL else target
    url   <- if (is_url(target)) target else if (!is.null(base_url) && !grepl("^/", href)) {
      resolve_href(href, paste0(sub("/+$", "", base_url), "/_"))
    } else NULL
    kind  <- asset_format(a)
    size  <- NA_real_

    # the file itself ----
    if (!is.null(local)) {
      if (!file.exists(local) || dir.exists(local)) {
        err("asset-missing", paste0(at, "/href"), sprintf("file not found: %s", a$href))
        next
      }
      size <- file.size(local)
      msg  <- layout_local(kind, local, a)
      if (!is.null(msg$error)) err(paste0("layout-", kind), at, msg$error, msg$hint %||% NA_character_)
      if (!is.null(msg$advice)) tip(paste0("layout-", kind), at, msg$advice)
    }
    # the server behind it ----
    if (!is.null(url)) {
      probe <- probe_range(url)
      if (!probe$ok) {
        err("http-range", paste0(at, "/href"), sprintf("%s: %s", url, probe$message),
            "serve the file from a host that answers range requests with 206 Partial Content")
        if (is.null(local)) next
      } else {
        if (is.na(size)) size <- probe$size
        if (is.null(local)) {
          msg <- layout_remote(kind, url, probe, a)
          if (!is.null(msg$error)) err(paste0("layout-", kind), at, msg$error, msg$hint %||% NA_character_)
          if (!is.null(msg$advice)) tip(paste0("layout-", kind), at, msg$advice)
        }
      }
    } else {
      not_probed <- c(not_probed, k)
    }
    # size and checksum against the metadata ----
    declared <- a[["file:size"]]
    if (!is.null(declared) && !is.na(size) && !isTRUE(all.equal(as.numeric(declared), as.numeric(size)))) {
      err("file-size", paste0(at, "/file:size"), sprintf("file:size is %s, the file has %s bytes", format(declared, scientific = FALSE), format(size, scientific = FALSE)))
    }
    sum_declared <- a[["file:checksum"]]
    if (!is.null(sum_declared) && checksum) {
      path <- local
      if (is.null(path)) {
        if (!is.na(size) && size > max_bytes) {
          tip("checksum-not-verified", paste0(at, "/file:checksum"),
              sprintf("checksum not verified: the asset is larger than max_bytes (%s)", fmt_bytes(max_bytes)))
        } else {
          path <- tryCatch(download_tmp(url), error = function(e) NULL)
          if (is.null(path)) err("asset-download", paste0(at, "/href"), sprintf("could not download %s for its checksum", url))
        }
      }
      if (!is.null(path)) {
        actual <- sdm_checksum(path)
        if (!identical(tolower(sum_declared), actual)) {
          err("file-checksum", paste0(at, "/file:checksum"),
              sprintf("file:checksum does not match the bytes (expected %s, file has %s)", sum_declared, actual),
              "a multihash: 1220 followed by the sha-256 digest in hex; see sdm_checksum()")
        }
        if (is.null(local)) unlink(path)
      }
    }
  }
  if (length(not_probed)) {
    tip("http-not-probed", "/assets",
        sprintf("local file%s (%s): range requests are not checked until the files are hosted",
                if (length(not_probed) > 1) "s" else "", paste(not_probed, collapse = ", ")),
        "pass base_url to probe the server they will be served from")
  }
  list(errors = if (length(errors)) do.call(rbind, errors) else no_findings(),
       advice = if (length(tips)) do.call(rbind, tips) else no_findings())
}

# which of the cloud-native formats an asset claims to be: cog, parquet, pmtiles or other
asset_format <- function(a) {
  type <- tolower(a$type %||% "")
  ext  <- tolower(sub(".*\\.", "", sub("[?#].*$", "", a$href)))
  if (grepl("profile=cloud-optimized", type, fixed = TRUE) || (grepl("^image/tiff", type) && ext %in% c("tif", "tiff")) ||
      (!nzchar(type) && ext %in% c("tif", "tiff"))) return("cog")
  if (grepl("parquet", type, fixed = TRUE) || ext == "parquet") return("parquet")
  if (grepl("pmtiles", type, fixed = TRUE) || ext == "pmtiles") return("pmtiles")
  "other"
}

# layout of a local file; list(error=, hint=) or list(advice=) or an empty list
layout_local <- function(kind, path, asset = list()) {
  if (kind == "cog") {
    if (!requireNamespace("terra", quietly = TRUE)) {
      return(list(advice = "layout not checked: the terra package is needed to inspect a GeoTIFF"))
    }
    ok <- tryCatch(sdm_is_cog(path), error = function(e) NA)
    if (is.na(ok)) return(list(error = "not readable as a GeoTIFF"))
    if (!ok) return(list(error = "not a Cloud-Optimized GeoTIFF (not tiled, or no overviews)", hint = "rewrite it with sdm_cog()"))
  } else if (kind == "parquet") {
    msg <- parquet_footer(readBin_head(path, 4), readBin_tail(path, 8), file.size(path))
    if (!is.null(msg)) return(list(error = msg))
    if (requireNamespace("arrow", quietly = TRUE)) {
      meta <- tryCatch(parquet_meta(path), error = function(e) NULL)
      if (is.null(meta)) return(list(error = "Parquet footer is not readable"))
      if (meta$num_row_groups < 1 && meta$num_rows > 0) return(list(error = "Parquet file has rows and no row group"))
      geo <- asset[["table:primary_geometry"]]
      if (!is.null(geo) && is.null(asset[["sdm:spatial_key"]]) && !meta$has_geo) {
        return(list(error = sprintf("table:primary_geometry is '%s', and the file has no GeoParquet 'geo' metadata", geo),
                    hint = "write it with sdm_polygons()"))
      }
      sk <- asset[["sdm:spatial_key"]]
      if (is.list(sk) && is_string(sk$column) && !sk$column %in% meta$columns) {
        return(list(error = sprintf("sdm:spatial_key names the column '%s', which the file does not have", sk$column)))
      }
      if (is.list(sk) && meta$has_geo) {
        return(list(advice = "a keyed table (sdm:spatial_key) is expected to have no geometry column, and this file has GeoParquet metadata"))
      }
    }
  } else if (kind == "pmtiles") {
    msg <- pmtiles_header(readBin_head(path, 8))
    if (!is.null(msg)) return(list(error = msg))
  }
  list()
}

# layout of a remote file from the bytes of ranged requests
layout_remote <- function(kind, url, probe, asset = list()) {
  if (kind == "cog") {
    head <- probe$head
    if (!length(head) || !tiff_magic(head)) return(list(error = "not a TIFF file (wrong magic bytes)"))
    # gdal's cog driver writes a marker of its layout right after the tiff header
    if (grepl("LAYOUT=IFDS_BEFORE_DATA", rawToChar(head[head != as.raw(0)]), fixed = TRUE, useBytes = TRUE)) return(list())
    if (isTRUE(getOption("stacsdm4r.remote_gdal", TRUE)) && requireNamespace("terra", quietly = TRUE)) {
      ok <- tryCatch(sdm_is_cog(url), error = function(e) NA)
      if (isTRUE(ok)) return(list())
      if (identical(ok, FALSE)) return(list(error = "not a Cloud-Optimized GeoTIFF (not tiled, or no overviews)", hint = "rewrite it with sdm_cog()"))
    }
    return(list(advice = "cloud-optimized layout not confirmed: no GDAL layout marker in the first bytes, and the file could not be opened remotely"))
  }
  if (kind == "parquet") {
    if (length(probe$head) < 4 || !identical(probe$head[1:4], charToRaw("PAR1"))) {
      return(list(error = "not a Parquet file (wrong magic bytes at the start)"))
    }
    tail <- probe_tail(url, 8)
    if (is.null(tail)) return(list(error = "could not read the Parquet footer by a suffix range request"))
    msg <- parquet_footer(probe$head[seq_len(min(4, length(probe$head)))], tail, probe$size)
    if (!is.null(msg)) return(list(error = msg))
  }
  if (kind == "pmtiles") {
    msg <- pmtiles_header(probe$head)
    if (!is.null(msg)) return(list(error = msg))
  }
  list()
}

tiff_magic <- function(b) {
  length(b) >= 4 && (identical(b[1:4], as.raw(c(0x49, 0x49, 0x2a, 0x00))) || identical(b[1:4], as.raw(c(0x4d, 0x4d, 0x00, 0x2a))) ||
                       identical(b[1:4], as.raw(c(0x49, 0x49, 0x2b, 0x00))) || identical(b[1:4], as.raw(c(0x4d, 0x4d, 0x00, 0x2b))))
}

# NULL when the first and last bytes are those of a parquet file with a plausible footer
parquet_footer <- function(head, tail, size = NA_real_) {
  magic <- charToRaw("PAR1")
  if (length(head) < 4 || !identical(head[1:4], magic)) return("not a Parquet file (wrong magic bytes at the start)")
  if (length(tail) < 8 || !identical(tail[5:8], magic)) return("not a complete Parquet file (no footer magic at the end)")
  footer_len <- sum(as.numeric(tail[1:4]) * 256^(0:3))
  if (footer_len <= 0 || (!is.na(size) && footer_len + 12 > size)) return("Parquet footer length is not plausible")
  NULL
}

pmtiles_header <- function(head) {
  if (length(head) < 8 || !identical(head[1:7], charToRaw("PMTiles"))) return("not a PMTiles archive (wrong magic bytes)")
  if (as.integer(head[8]) != 3) return(sprintf("PMTiles version %d; version 3 is expected", as.integer(head[8])))
  NULL
}

readBin_head <- function(path, n) readBin(path, "raw", n = n)

readBin_tail <- function(path, n) {
  con <- file(path, "rb")
  on.exit(close(con))
  size <- file.size(path)
  if (size < n) return(raw())
  seek(con, size - n)
  readBin(con, "raw", n = n)
}

# footer metadata of a local parquet file, through arrow
parquet_meta <- function(path) {
  rd <- arrow::ParquetFileReader$create(path)
  sc <- rd$GetSchema()
  list(num_rows = rd$num_rows, num_row_groups = rd$num_row_groups, columns = sc$names,
       has_geo = "geo" %in% names(sc$metadata))
}

# ranged GET of the first bytes: does the server answer 206, and what is there
probe_range <- function(url, n = 1024, timeout = 30) {
  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_user_agent(user_agent()) |>
      httr2::req_headers(Range = sprintf("bytes=0-%d", n - 1)) |>
      httr2::req_timeout(timeout) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform(),
    error = function(e) e)
  if (inherits(resp, "error")) return(list(ok = FALSE, message = paste("not reachable:", conditionMessage(resp))))
  status <- httr2::resp_status(resp)
  if (status >= 400) return(list(ok = FALSE, message = sprintf("HTTP %d", status)))
  if (status != 206) {
    return(list(ok = FALSE, message = sprintf("the server ignored the Range header (HTTP %d instead of 206)", status)))
  }
  cr   <- httr2::resp_header(resp, "Content-Range")
  size <- if (!is.null(cr) && grepl("/[0-9]+$", cr)) as.numeric(sub(".*/", "", cr)) else NA_real_
  body <- tryCatch(httr2::resp_body_raw(resp), error = function(e) raw())
  list(ok = TRUE, status = status, size = size, head = body)
}

# last n bytes by a suffix range; NULL when the server does not give them
probe_tail <- function(url, n = 8, timeout = 30) {
  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_user_agent(user_agent()) |>
      httr2::req_headers(Range = sprintf("bytes=-%d", n)) |>
      httr2::req_timeout(timeout) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform(),
    error = function(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) != 206) return(NULL)
  body <- httr2::resp_body_raw(resp)
  if (length(body) != n) NULL else body
}

download_tmp <- function(url, timeout = 600) {
  path <- tempfile("sdm_asset_")
  resp <- httr2::request(url) |>
    httr2::req_user_agent(user_agent()) |>
    httr2::req_timeout(timeout) |>
    httr2::req_perform()
  writeBin(httr2::resp_body_raw(resp), path)
  path
}

# uncertainty types that have a level: the bounds of an interval and a quantile
UNCERTAINTY_LEVELED <- c("ci_lower", "ci_upper", "quantile")

# whether an asset is a table: a parquet file, or one described by the table extension or
# keyed by sdm:spatial_key
is_table_asset <- function(a) {
  isTRUE(grepl("parquet", a$type %||% "", ignore.case = TRUE)) || !is.null(a[["table:columns"]]) ||
    !is.null(a[["table:primary_geometry"]]) || !is.null(a[["sdm:spatial_key"]])
}

# conformant: rashid ----

# oldest release of portolan's rashid whose command line and json report (report_version 1) this
# package reads; the mapping below was written against 0.5.1
RASHID_MIN_VERSION <- "0.5.1"

# rule families of rashid that say whether the catalog can be read and the files are what it
# claims: the tree is readable (GEN), every object is valid stac (STR) and satisfies the
# extensions it declares (EXT), asset bytes match the metadata and are cloud-optimized (DAT,
# ZAR), and the host serves them (LIV). every other family belongs to the metadata pass, which
# enforces portolan's own profile (AGENTS.md, titles, thumbnails, providers, its schema
# identifier, ...): a stac-sdm catalog is not a portolan catalog, and rashid has no option to
# switch that pass off, so its findings are dropped here.
RASHID_FAMILIES <- c("GEN", "STR", "EXT", "DAT", "ZAR", "LIV")

# version of a rashid executable, from the first line of `rashid --version`
# ("rashid, version 0.5.1"); NA when it cannot be read
rashid_version <- function(exe = Sys.which("rashid")) {
  out <- suppressWarnings(tryCatch(system2(exe, "--version", stdout = TRUE, stderr = FALSE), error = function(e) character()))
  ver <- regmatches(out[1] %||% "", regexpr("[0-9]+(\\.[0-9]+)+", out[1] %||% ""))
  if (length(ver)) numeric_version(ver) else numeric_version(NA_character_, strict = FALSE)
}

# a note about rashid itself, as advice in the shape of a directory validation
rashid_note <- function(rule, message, hint = NA_character_) {
  empty      <- no_findings()
  empty$file <- character()
  tip        <- finding("", message, rule, hint)
  tip$file   <- ""
  list(errors = empty, advice = tip)
}

# run rashid on a catalog directory and map its findings to the package's shape. the passes
# that run: metadata (always; dropped afterwards), structural, extensions and data, and with
# `live_base_url` the live pass against the server the directory is published on. the profile
# schema pass is off. exit status: 0 no error, 1 findings with errors, 2 the command failed.
rashid_findings <- function(dir, live_base_url = NULL, exe = Sys.which("rashid")) {
  ver <- rashid_version(exe)
  if (is.na(ver) || ver < RASHID_MIN_VERSION) {
    found <- if (is.na(ver)) "of an unknown version" else as.character(ver)
    cli::cli_warn(c(
      "rashid {found} is on the PATH; {.pkg stacsdm4r} reads the report of rashid {RASHID_MIN_VERSION} or later.",
      "i" = "Only the package's own checks ran. Upgrade it, for example {.code uv tool upgrade rashid} or {.code pip install --upgrade rashid}, or pass {.code rashid = \"never\"}."),
      class = "sdm_rashid_version")
    return(rashid_note("rashid-version",
                       sprintf("rashid %s was not used: version %s or later is needed; only the package's own checks ran", found, RASHID_MIN_VERSION),
                       "upgrade rashid, or pass rashid = \"never\""))
  }
  args <- c("check", "--json", "--all", "--no-schema",
            if (is.null(live_base_url)) "--no-live" else c("--live", "--live-base-url", shQuote(live_base_url)),
            shQuote(dir))
  out    <- suppressWarnings(tryCatch(system2(exe, args, stdout = TRUE, stderr = FALSE), error = function(e) NULL))
  status <- attr(out, "status") %||% 0L
  report <- tryCatch(jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(out) || !status %in% c(0L, 1L) || !is.list(report) || is.null(report$findings)) {
    return(rashid_note("rashid-unreadable",
                       sprintf("rashid %s is on the PATH and its report could not be read (exit status %s); only the package's own checks ran", as.character(ver), status)))
  }
  if (!identical(sub("\\..*$", "", as.character(report$report_version %||% "1")), "1")) {
    return(rashid_note("rashid-unreadable",
                       sprintf("rashid %s writes report version %s, which this package does not read; only the package's own checks ran", as.character(ver), report$report_version)))
  }
  map_rashid(report)
}

# rashid report (parsed json) -> list(errors, advice). each finding has rule_id, severity
# (error, warning or info), message, path (the file, relative to the catalog), and where they
# apply json_pointer, fix_hint, expected, actual, object_id. rashid's own severity decides:
# error is an error here, warning and info are advice.
map_rashid <- function(report) {
  empty      <- no_findings()
  empty$file <- character()
  rows <- lapply(report$findings %||% list(), function(f) {
    rule <- f$rule_id %||% NA_character_
    if (rashid_portolan_only(rule)) return(NULL)
    detail <- c(if (!is.null(f$expected)) paste("expected", rashid_text(f$expected)),
                if (!is.null(f$actual)) paste("actual", rashid_text(f$actual)))
    row <- finding(
      pointer = f$json_pointer %||% "",
      message = paste0(f$message %||% rule, if (length(detail)) paste0(" (", paste(detail, collapse = "; "), ")") else ""),
      rule    = rule,
      hint    = f$fix_hint %||% NA_character_)
    # rashid validates only the extensions its registry pins; this package checks the sdm one itself
    if (identical(rule, "PTL-EXT-002") && grepl("stac-sdm", f$message %||% "", fixed = TRUE) && is.na(row$hint)) {
      row$hint <- "sdm_validate() checks the SDM extension against its bundled schema"
    }
    row$file     <- if (identical(f$path, ".")) "" else f$path %||% ""
    row$severity <- tolower(f$severity %||% "error")
    row
  })
  rows <- compact(rows)
  if (!length(rows)) return(list(errors = empty, advice = empty))
  all    <- do.call(rbind, rows)
  is_err <- all$severity == "error"
  all$severity <- NULL
  list(errors = all[is_err, , drop = FALSE], advice = all[!is_err, , drop = FALSE])
}

rashid_text <- function(x) if (is.list(x)) as.character(jsonlite::toJSON(x, auto_unbox = TRUE)) else paste(x, collapse = ", ")

# whether a rule belongs to rashid's metadata pass (portolan's own profile)
rashid_portolan_only <- function(rule) {
  is.na(rule) || !grepl(sprintf("^PTL-(%s)-", paste(RASHID_FAMILIES, collapse = "|")), rule)
}
