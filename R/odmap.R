# the crosswalk is the specification's own docs/odmap-crosswalk.csv. the dictionary of the ODMAP
# application (GPL-3) is not bundled: a protocol is read from the csv a user supplies.

# objectives of an ODMAP protocol, by the names the ODMAP application uses
ODMAP_OBJECTIVES <- c(
  inference  = "Inference and explanation",
  prediction = "Prediction and mapping",
  projection = "Projection and transfer")

#' The ODMAP crosswalk of the specification
#'
#' How each of the 84 elements of the ODMAP protocol (Zurell et al. 2020) maps to `sdm:` fields,
#' to STAC core and other extensions, and to RMMS. It is the file `docs/odmap-crosswalk.csv` of
#' the specification repository, bundled with the package.
#'
#' @return data frame with `section`, `subsection`, `element`, `element_id`, `optional`
#'   (logical), `match` (`direct`, `partial` or `none`), `sdm`, `stac`, `rmms`, `note`
#' @examples
#' cw <- sdm_odmap_crosswalk()
#' table(cw$section, cw$match)
#' @export
#' @concept odmap
sdm_odmap_crosswalk <- function() {
  if (is.null(.cache$crosswalk)) {
    cw <- utils::read.csv(spec_path("docs", "odmap-crosswalk.csv"), stringsAsFactors = FALSE,
                          na.strings = character(), encoding = "UTF-8")
    cw$optional <- tolower(as.character(cw$optional)) == "true"
    .cache$crosswalk <- cw
  }
  .cache$crosswalk
}

#' Read an ODMAP protocol
#'
#' Reads the CSV that the ODMAP application exports (columns `section`, `subsection`, `element`,
#' `Value`) and matches each row to an element of the crosswalk.
#'
#' @param csv path of the CSV file
#' @return data frame with `section`, `subsection`, `element`, `element_id` (`NA` for a row the
#'   crosswalk does not know) and `value` (`NA` when empty)
#' @examples
#' f <- tempfile(fileext = ".csv")
#' write.csv(data.frame(
#'   section = "Overview", subsection = "Authorship", element = "Study title",
#'   Value = "An example"), f, row.names = FALSE)
#' sdm_odmap_read(f)
#' @export
#' @concept odmap
sdm_odmap_read <- function(csv) {
  stopifnot(is_string(csv), file.exists(csv))
  d <- utils::read.csv(csv, stringsAsFactors = FALSE, na.strings = c("NA", "", "NULL"), encoding = "UTF-8", check.names = FALSE)
  names(d)[tolower(names(d)) == "value"] <- "value"
  need <- c("section", "subsection", "element", "value")
  if (!all(need %in% names(d))) {
    cli::cli_abort(c(
      "{.path {csv}} is not an ODMAP protocol: missing column{?s} {.val {setdiff(need, names(d))}}.",
      "i" = "Expected the CSV export of the ODMAP application, with the columns section, subsection, element, Value."),
      call = NULL)
  }
  cw  <- sdm_odmap_crosswalk()
  key <- function(x) tolower(trimws(paste(x$section, x$subsection, x$element, sep = "|")))
  d$element_id <- cw$element_id[match(key(d), key(cw))]
  d$value      <- trimws(as.character(d$value))
  d$value[!is.na(d$value) & !nzchar(d$value)] <- NA_character_
  unknown <- sum(is.na(d$element_id))
  if (unknown) cli::cli_warn("{unknown} row{?s} of the protocol match no element of the crosswalk.")
  d[, c("section", "subsection", "element", "element_id", "value")]
}

# short name of an objective from either naming
odmap_objective <- function(objective) {
  if (is.null(objective) || is.na(objective)) return(NA_character_)
  o <- tolower(trimws(objective))
  hit <- names(ODMAP_OBJECTIVES)[o == names(ODMAP_OBJECTIVES) | o == tolower(ODMAP_OBJECTIVES)]
  if (!length(hit)) hit <- names(ODMAP_OBJECTIVES)[vapply(names(ODMAP_OBJECTIVES), function(n) grepl(n, o, fixed = TRUE), logical(1))]
  if (!length(hit)) {
    cli::cli_abort("Unknown ODMAP objective {.val {objective}}; one of {.val {names(ODMAP_OBJECTIVES)}}.", call = NULL)
  }
  hit[1]
}

#' Check how complete an ODMAP protocol is
#'
#' Reports, element by element, whether the protocol answers it. The result is advice: nothing
#' here makes a document invalid.
#'
#' Which elements apply depends on the objective of the model. The ODMAP application leaves the
#' elements that do not apply to the chosen objective out of its export, so an element that is
#' absent from a protocol with a known objective counts as not applicable; for the objective
#' `"inference"` the whole Prediction section does not apply. The crosswalk does not carry
#' ODMAP's per-objective flags, so a protocol written by hand for another objective is checked
#' against every element it lists.
#'
#' @param odmap protocol from [sdm_odmap_read()], or the path of the CSV
#' @param objective `"inference"`, `"prediction"` or `"projection"` (or the names the ODMAP
#'   application uses); default the value of the protocol's "Model objective" element
#' @return data frame of class `sdm_odmap_check`, one row per element of the crosswalk, with
#'   `element_id`, `section`, `subsection`, `element`, `optional`, `status` (`filled`, `missing`,
#'   `optional` for an empty optional element, `not_applicable`) and `sdm`, `stac` (where the
#'   same answer belongs in a STAC document). The attribute `objective` holds the objective used.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' write.csv(data.frame(
#'   section = "Overview", subsection = c("Authorship", "Model objective"),
#'   element = c("Study title", "Model objective"),
#'   Value = c("An example", "Prediction and mapping")), f, row.names = FALSE)
#' chk <- sdm_odmap_check(f)
#' table(chk$status)
#' @export
#' @concept odmap
sdm_odmap_check <- function(odmap, objective = NULL) {
  if (is_string(odmap)) odmap <- suppressWarnings(sdm_odmap_read(odmap))
  stopifnot(is.data.frame(odmap), all(c("element_id", "value") %in% names(odmap)))
  cw <- sdm_odmap_crosswalk()
  if (is.null(objective)) objective <- odmap$value[match("o_objective_1", odmap$element_id)]
  objective <- odmap_objective(objective)

  present <- cw$element_id %in% odmap$element_id
  value   <- odmap$value[match(cw$element_id, odmap$element_id)]
  filled  <- !is.na(value)
  applies <- if (is.na(objective)) rep(TRUE, nrow(cw)) else present
  if (identical(objective, "inference")) applies <- applies & cw$section != "Prediction"
  status  <- ifelse(!applies, "not_applicable",
             ifelse(filled, "filled",
             ifelse(cw$optional, "optional", "missing")))
  out <- data.frame(cw[, c("element_id", "section", "subsection", "element", "optional")],
                    status = status, cw[, c("sdm", "stac")], stringsAsFactors = FALSE)
  structure(out, objective = objective, class = c("sdm_odmap_check", "data.frame"))
}

#' @export
print.sdm_odmap_check <- function(x, ...) {
  n <- table(factor(x$status, c("filled", "missing", "optional", "not_applicable")))
  objective <- attr(x, "objective")
  cli::cli_text("ODMAP protocol{if (!is.na(objective)) paste0(' (objective: ', objective, ')') else ''}: {n[['filled']]} filled, {n[['missing']]} missing, {n[['optional']]} optional and empty, {n[['not_applicable']]} not applicable")
  miss <- x[x$status == "missing", , drop = FALSE]
  for (i in seq_len(min(nrow(miss), 20))) {
    cli::cli_bullets(c("!" = "{miss$section[i]} / {miss$subsection[i]} / {miss$element[i]} ({.field {miss$element_id[i]}})"))
  }
  if (nrow(miss) > 20) cli::cli_text("... and {nrow(miss) - 20} more")
  invisible(x)
}

# resolving the crosswalk against a document ----

# one value as text for a protocol cell: a taxon by its name, a geometry by its type, an array
# by its entries, any other object as json
odmap_text_one <- function(v) {
  if (is.null(v)) return(character())
  if (is.list(v)) {
    if (!length(v)) return(character())
    if (is.null(names(v))) return(paste(unlist(lapply(v, odmap_text_one)), collapse = ", "))
    if (is_string(v$scientific_name)) {
      return(paste0(v$scientific_name, if (is_string(v$common_name)) paste0(" (", v$common_name, ")")))
    }
    if (is_string(v$type) && !is.null(v$coordinates)) return(paste(v$type, "geometry"))
    return(as.character(jsonlite::toJSON(json_prep(v), auto_unbox = TRUE, null = "null", digits = NA)))
  }
  v <- v[!is.na(v)]
  if (!length(v)) character() else paste(as.character(v), collapse = ", ")
}

# the values found for one field, as one text
odmap_text <- function(values) {
  txt <- unlist(lapply(values, odmap_text_one))
  txt <- unique(txt[nzchar(txt)])
  if (!length(txt)) character() else paste(txt, collapse = ", ")
}

# an Area Object as text: its name, then where its geometry is, then how it was made
odmap_area_text <- function(a) {
  where <- c(
    if (length(a$ids)) paste0(paste(unlist(a$ids), collapse = ", "), if (is_string(a$gazetteer)) paste(" in", a$gazetteer)),
    if (is_string(a$asset)) paste("asset", a$asset),
    if (is_string(a$href)) a$href)
  label <- c(a$title, if (is_string(a$scheme)) a$scheme)
  paste0(
    if (length(label)) paste(label, collapse = ", ") else "area",
    if (length(where)) paste0(" (", paste(where, collapse = "; "), ")"),
    if (is_string(a$description)) paste0(": ", a$description))
}

# a Review Object as text: who, when, the rating, the version reviewed, then the comment
odmap_review_text <- function(r) {
  who <- r$reviewer
  who <- if (is.list(who)) c(who$name, if (is_string(who$id)) if (is.null(who$name)) who$id else paste0("(", who$id, ")"))
  paste0(
    paste(c(
      if (length(who)) paste(who, collapse = " ") else "reviewer",
      r$date,
      if (!is.null(r$rating)) paste("rating", r$rating, "of 5"),
      if (!is.null(r$version)) paste("version", r$version)), collapse = ", "),
    if (is_string(r$comment)) paste0(": ", r$comment))
}

# walk a dotted path with [] for arrays, e.g. "sdm:predictors[].importance"; a string entry of
# sdm:predictors stands for an object with only a name
path_values <- function(node, segments) {
  if (!length(segments)) return(list(node))
  seg   <- segments[1]
  each  <- grepl("\\[\\]$", seg)
  name  <- sub("\\[\\]$", "", seg)
  if (!is.list(node) || is.null(names(node)) || !name %in% names(node)) return(list())
  value <- node[[name]]
  if (!each) return(path_values(value, segments[-1]))
  if (!is.list(value)) return(list())
  unlist(lapply(value, function(v) {
    if (is.character(v) && length(segments) > 1) v <- list(name = v)
    path_values(v, segments[-1])
  }), recursive = FALSE)
}

# values of a field path: in the properties of an item (or the top level of a collection), then
# at the top level, then in every asset
field_values <- function(doc, path) {
  segments <- strsplit(path, ".", fixed = TRUE)[[1]]
  props    <- if (identical(doc$type, "Feature")) doc$properties else doc
  found    <- compact(path_values(props, segments))
  if (!length(found)) found <- compact(path_values(doc, segments))
  if (!length(found)) {
    found <- compact(unlist(lapply(unname(doc$assets %||% list()), path_values, segments), recursive = FALSE))
  }
  found
}

assets_with_role <- function(doc, roles) {
  Filter(function(a) is.list(a) && any(roles %in% unlist(a$roles)), doc$assets %||% list())
}

# the values a document holds for one cell of the crosswalk's `sdm` or `stac` column, as a named
# character vector (name = where the value was found)
odmap_resolve <- function(doc, expr) {
  out <- character()
  put <- function(label, values) {
    txt <- odmap_text(values)
    if (length(txt) && nzchar(txt)) out[[label]] <<- txt
  }
  for (token in trimws(strsplit(expr, ";", fixed = TRUE)[[1]])) {
    if (!nzchar(token) || grepl("predictor's|^Collection ", token)) next
    if (grepl("^link rel=", token)) {
      rel <- sub("^link rel=", "", token)
      put(token, lapply(Filter(function(l) identical(l$rel, rel), doc$links %||% list()), `[[`, "href"))
    } else if (grepl("^assets? with role ", token)) {
      roles <- trimws(strsplit(sub("^assets? with role ", "", token), ",| or ")[[1]])
      for (r in roles) put(paste("asset with role", r), lapply(assets_with_role(doc, r), `[[`, "href"))
    } else if (grepl(" on the [a-z]+ asset$", token)) {
      role  <- sub("^.* on the ([a-z]+) asset$", "\\1", token)
      field <- sub(" on the [a-z]+ asset$", "", token)
      put(token, compact(lapply(assets_with_role(doc, role), `[[`, field)))
    } else if (grepl(":\\*", token)) {
      props <- if (identical(doc$type, "Feature")) doc$properties else doc
      for (prefix in regmatches(token, gregexpr("[a-z0-9_]+:(?=\\*)", token, perl = TRUE))[[1]]) {
        for (f in names(props)[startsWith(names(props), prefix)]) put(f, list(props[[f]]))
      }
    } else if (grepl("^sdm:diagnostic ", token)) {
      kinds <- trimws(strsplit(sub(" with sdm:predictor$", "", sub("^sdm:diagnostic ", "", token)), ",")[[1]])
      for (k in kinds) {
        hit <- Filter(function(a) is.list(a) && identical(a[["sdm:diagnostic"]], k), doc$assets %||% list())
        put(paste("sdm:diagnostic", k), lapply(hit, function(a) paste0(a$href, if (!is.null(a[["sdm:predictor"]])) paste0(" (", a[["sdm:predictor"]], ")") else "")))
      }
    } else if (grepl("^sdm:areas with role ", token)) {
      role  <- sub("^sdm:areas with role ", "", token)
      areas <- Filter(function(a) is.list(a) && role %in% unlist(a$roles), field_values(doc, "sdm:areas[]"))
      if (length(areas)) put(token, list(paste(vapply(areas, odmap_area_text, character(1)), collapse = " | ")))
    } else if (identical(token, "sdm:reviews")) {
      reviews <- Filter(is.list, field_values(doc, "sdm:reviews[]"))
      if (length(reviews)) put(token, list(paste(vapply(reviews, odmap_review_text, character(1)), collapse = " | ")))
    } else if (grepl("^sdm:evaluation\\.metrics\\[\\] with partition ", token)) {
      parts   <- trimws(strsplit(sub("^.* with partition ", "", token), " or ")[[1]])
      metrics <- field_values(doc, "sdm:evaluation.metrics[]")
      hit     <- Filter(function(m) isTRUE(m$partition %in% parts), metrics)
      put(token, lapply(hit, function(m) sprintf("%s=%s (%s)", m$name, format(m$value), m$partition)))
    } else {
      # plain field paths; " or " and " with " join alternatives, ", .x" repeats the last segment
      paths <- trimws(unlist(strsplit(token, " or | with |,")))
      paths <- sub(" \\(.*\\)$", "", paths)
      first <- paths[1]
      for (p in paths) {
        if (startsWith(p, ".")) p <- paste0(sub("\\.[^.]*$", "", first), p)
        if (!grepl("^[A-Za-z0-9_:.\\[\\]-]+$", p, perl = TRUE)) next
        put(p, field_values(doc, p))
      }
    }
  }
  out
}

# how many of the directly mapped, mandatory elements a document can fill, and which it cannot.
# the transfer-data elements only apply to projections, so they are left out of the count.
odmap_coverage <- function(doc) {
  cw   <- sdm_odmap_crosswalk()
  cw   <- cw[cw$match == "direct" & !cw$optional & cw$subsection != "Transfer data", , drop = FALSE]
  got  <- vapply(seq_len(nrow(cw)), function(i) {
    length(c(odmap_resolve(doc, cw$sdm[i]), odmap_resolve(doc, cw$stac[i]))) > 0
  }, logical(1))
  list(n = nrow(cw), missing = paste0(cw$subsection, ": ", cw$element)[!got])
}

#' Draft an ODMAP protocol from a STAC document
#'
#' Fills the elements of the ODMAP protocol that the crosswalk maps to fields the document
#' carries, so a producer starts the protocol from what the catalog already says instead of
#' from an empty form. Elements the extension does not cover stay empty: the draft is a start,
#' not a finished protocol.
#'
#' @param item Item (or Collection) as a list, or its path or URL
#' @param path CSV file to write, in the layout the ODMAP application imports (`section`,
#'   `subsection`, `element`, `Value`); `NULL` (default) writes nothing
#' @return data frame with `section`, `subsection`, `element`, `element_id`, `value` (`NA` where
#'   the document has nothing), `match` and `optional`
#' @examples
#' draft <- sdm_odmap_draft(sdm_example("item-gam-diagnostics.json"))
#' draft[!is.na(draft$value), c("element", "value")][1:5, ]
#' @export
#' @concept odmap
sdm_odmap_draft <- function(item, path = NULL) {
  doc <- read_json(item)$doc
  # an r list is read in the form it is written in: vectors as json arrays
  if (is.list(item)) doc <- jsonlite::fromJSON(sdm_to_json(doc, pretty = FALSE), simplifyVector = FALSE)
  stopifnot("`item` must be a STAC Item or Collection" = isTRUE(doc$type %in% c("Feature", "Collection")))
  cw  <- sdm_odmap_crosswalk()
  value <- vapply(seq_len(nrow(cw)), function(i) {
    found <- c(odmap_resolve(doc, cw$sdm[i]), odmap_resolve(doc, cw$stac[i]))
    if (!length(found)) return(NA_character_)
    if (length(found) == 1) unname(found) else paste(sprintf("%s: %s", names(found), found), collapse = "; ")
  }, character(1))
  out <- data.frame(cw[, c("section", "subsection", "element", "element_id")], value = value,
                    cw[, c("match", "optional")], stringsAsFactors = FALSE)
  if (!is.null(path)) {
    stopifnot(is_string(path))
    csv <- data.frame(out[, c("section", "subsection", "element")], Value = out$value, stringsAsFactors = FALSE)
    utils::write.csv(csv, path, na = "", row.names = FALSE, fileEncoding = "UTF-8")
  }
  out
}
