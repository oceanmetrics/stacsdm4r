# constants ----

# structural extensions the assemble functions fill from files
STAC_EXT <- c(
  projection    = "https://stac-extensions.github.io/projection/v2.0.0/schema.json",
  raster        = "https://stac-extensions.github.io/raster/v1.1.0/schema.json",
  table         = "https://stac-extensions.github.io/table/v1.2.0/schema.json",
  file          = "https://stac-extensions.github.io/file/v2.1.0/schema.json",
  version       = "https://stac-extensions.github.io/version/v1.2.0/schema.json",
  scientific    = "https://stac-extensions.github.io/scientific/v1.0.0/schema.json",
  processing    = "https://stac-extensions.github.io/processing/v1.2.0/schema.json",
  web_map_links = "https://stac-extensions.github.io/web-map-links/v1.2.0/schema.json",
  datacube      = "https://stac-extensions.github.io/datacube/v2.2.0/schema.json",
  item_assets   = "https://stac-extensions.github.io/item-assets/v1.0.0/schema.json")

# versions of stac the assemble functions write, the default first
STAC_VERSIONS <- c("1.1.0", "1.0.0")

# media types of the three representations and their companions
MEDIA_TYPES <- c(
  tif     = "image/tiff; application=geotiff; profile=cloud-optimized",
  tiff    = "image/tiff; application=geotiff; profile=cloud-optimized",
  parquet = "application/vnd.apache.parquet",
  pmtiles = "application/vnd.pmtiles",
  json    = "application/json",
  geojson = "application/geo+json",
  csv     = "text/csv",
  png     = "image/png",
  svg     = "image/svg+xml",
  pdf     = "application/pdf",
  html    = "text/html",
  rds     = "application/octet-stream",
  r       = "text/plain",
  txt     = "text/plain")

# where a copy of the 1.0.0 schema can be downloaded. it is not an identifier: a document that
# names it in stac_extensions does not declare the extension (specification, conformance/README.md)
SDM_1_0_0_DOWNLOAD <- "https://oceanmetrics.io/stac-sdm/v1.0.0/schema.json"

# the four fields required on every sdm item and on a collection with top-level sdm fields
SDM_REQUIRED <- c("sdm:response_type", "sdm:method", "sdm:source_authority", "sdm:temporal_interval")

# arrays of a diagnostics bundle that must be as long as the first one named, per object
PAIRED_ARRAYS <- list(
  response_curve   = c("x", "y", "lower", "upper", "density"),
  roc              = c("fpr", "tpr", "thresholds"),
  precision_recall = c("recall", "precision", "thresholds"),
  calibration      = c("predicted", "observed", "n"))

# package-level cache: parsed manifest, compiled validators
.cache <- new.env(parent = emptyenv())

# small helpers ----

`%||%` <- function(a, b) if (is.null(a)) b else a

# drop NULL elements of a list
compact <- function(x) x[!vapply(x, is.null, logical(1))]

# a length-one, non-missing, non-empty string
is_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)

is_count <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 1 && x == floor(x)
is_url <- function(x) is_string(x) && grepl("^https?://", x)

# whether an optional package is installed
has_pkg <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# stop with a clear message when an optional package is missing
need_pkg <- function(pkg, why) {
  miss <- pkg[!vapply(pkg, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) {
    cli::cli_abort(c(
      "{.pkg {miss}} {?is/are} needed {why}.",
      "i" = "Install with {.code install.packages(c({paste0('\"', miss, '\"', collapse = ', ')}))}."),
      class = "sdm_missing_package", call = NULL)
  }
  invisible(TRUE)
}

# path of a file bundled from the specification repository (inst/extdata/spec)
spec_path <- function(...) {
  p <- system.file("extdata", "spec", ..., package = "stacsdm4r")
  if (!nzchar(p)) stop("bundled specification file not found: ", file.path(...), call. = FALSE)
  p
}

# the conformance manifest, parsed once
spec_manifest <- function() {
  if (is.null(.cache$manifest)) {
    .cache$manifest <- jsonlite::fromJSON(spec_path("conformance", "manifest.json"), simplifyVector = FALSE)
  }
  .cache$manifest
}

# json pointers (rfc 6901) ----

ptr_escape <- function(key) gsub("/", "~1", gsub("~", "~0", as.character(key), fixed = TRUE), fixed = TRUE)

ptr_unescape <- function(key) gsub("~0", "~", gsub("~1", "/", key, fixed = TRUE), fixed = TRUE)

ptr_parent <- function(pointer) sub("/[^/]*$", "", pointer)

# value at a pointer in a parsed document (arrays are zero-based); NULL when absent
ptr_get <- function(doc, pointer) {
  if (!nzchar(pointer)) return(doc)
  for (k in ptr_unescape(strsplit(sub("^/", "", pointer), "/", fixed = TRUE)[[1]])) {
    if (!is.list(doc)) return(NULL)
    if (is.null(names(doc))) {
      i <- suppressWarnings(as.integer(k))
      if (is.na(i) || i < 0 || i >= length(doc)) return(NULL)
      doc <- doc[[i + 1]]
    } else {
      if (!k %in% names(doc)) return(NULL)
      doc <- doc[[k]]
    }
  }
  doc
}

# exported helpers ----

#' Make a URL and file-system safe identifier
#'
#' Lowercases, replaces anything that is not a letter, digit, dot or dash with an underscore and
#' collapses repeats, so the same input always yields the same slug. The slug starts and ends
#' with a letter or digit and holds no `--` and no `..`, which is what the hosted publish API
#' takes as the name of a Collection or an Item.
#'
#' @param x character vector
#' @return character vector of the same length
#' @examples
#' sdm_slug("Gadus morhua")
#' @export
#' @concept utils
sdm_slug <- function(x = character()) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9.-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("-{2,}", "-", x)
  x <- gsub("\\.{2,}", ".", x)
  gsub("^[^a-z0-9]+|[^a-z0-9]+$", "", x)
}

#' Deterministic STAC Item id from its parts
#'
#' Slugs each part with [sdm_slug()] and joins them with a dash. The same inputs always give the
#' same id, so publishing the same surface again overwrites it instead of duplicating it.
#'
#' @param ... character parts, e.g. producer, taxon, method, variant; `NULL` and empty parts are dropped
#' @return a string
#' @examples
#' sdm_item_id("example", "Gadus morhua", "gam", 2019)
#' @export
#' @concept utils
sdm_item_id <- function(...) {
  parts <- sdm_slug(unlist(list(...)))
  parts <- parts[nzchar(parts)]
  stopifnot("at least one non-empty part is needed" = length(parts) > 0)
  paste(parts, collapse = "-")
}

#' Checksum of a file as the STAC file extension expects it
#'
#' A multihash: the SHA-256 digest in hex, prefixed by `1220` (the code of the function and the
#' length of the digest).
#'
#' @param path path to a file
#' @return a string of 68 hex characters
#' @examples
#' f <- tempfile()
#' writeLines("abc", f)
#' sdm_checksum(f)
#' @importFrom digest digest
#' @export
#' @concept utils
sdm_checksum <- function(path) {
  stopifnot(is_string(path), file.exists(path))
  paste0("1220", digest::digest(path, algo = "sha256", file = TRUE))
}

#' Media type of a file from its extension
#'
#' @param path file name, path or URL
#' @return the media type, or `NULL` when the extension is not known
#' @examples
#' sdm_media_type("surface.tif")
#' sdm_media_type("cells.parquet")
#' @export
#' @concept utils
sdm_media_type <- function(path) {
  stopifnot(is_string(path))
  ext <- tolower(sub(".*\\.", "", sub("[?#].*$", "", basename(path))))
  if (ext %in% names(MEDIA_TYPES)) unname(MEDIA_TYPES[ext]) else NULL
}

#' Identifier of the SDM extension
#'
#' The URL a document lists in `stac_extensions`, taken from the bundled specification.
#'
#' @param version `"1.1.0"` (default) or `"1.0.0"`
#' @return a URL
#' @examples
#' sdm_extension()
#' sdm_extension("1.0.0")
#' @export
#' @concept utils
sdm_extension <- function(version = "1.1.0") {
  key <- paste0("sdm-", version)
  schemas <- spec_manifest()$schemas
  if (!key %in% names(schemas)) {
    cli::cli_abort("Unknown version {.val {version}} of the SDM extension; bundled: {.val {sdm_versions()}}.", call = NULL)
  }
  schemas[[key]]$id
}

# versions of the extension schema bundled with the package, newest first
sdm_versions <- function() {
  keys <- grep("^sdm-", names(spec_manifest()$schemas), value = TRUE)
  v <- sub("^sdm-", "", keys)
  v[order(numeric_version(v), decreasing = TRUE)]
}

#' Closed vocabularies of the SDM extension
#'
#' Read from the bundled JSON Schema, so they cannot drift from what [sdm_validate()] accepts.
#'
#' @param field one of `"response_type"`, `"temporal_interval"`, `"season"`, `"uncertainty_type"`,
#'   `"redlist_code"`, `"predictor_temporal"`; `NULL` (default) returns all of them as a list
#' @param version version of the extension
#' @return a character vector, or a named list of them
#' @examples
#' sdm_vocab("response_type")
#' sdm_vocab("temporal_interval", version = "1.0.0")
#' @export
#' @concept utils
sdm_vocab <- function(field = NULL, version = "1.1.0") {
  schema <- read_schema(paste0("sdm-", version))
  f      <- schema$definitions$fields$properties
  vocab  <- list(
    response_type      = unlist(f[["sdm:response_type"]]$enum),
    temporal_interval  = unlist(f[["sdm:temporal_interval"]]$enum),
    season             = unlist(f[["sdm:season"]]$enum),
    uncertainty_type   = unlist(f[["sdm:uncertainty_type"]]$enum),
    redlist_code       = unlist((schema$definitions$taxon %||% f[["sdm:taxon"]])$properties$redlist_code$enum),
    predictor_temporal = unlist(schema$definitions$predictor$properties$temporal$enum))
  if (is.null(field)) return(vocab)
  stopifnot(is_string(field))
  if (!field %in% names(vocab)) {
    cli::cli_abort("Unknown vocabulary {.val {field}}; one of {.val {names(vocab)}}.", call = NULL)
  }
  vocab[[field]]
}

#' Conformance fixtures bundled with the package
#'
#' The fixtures of the specification repository with their expected verdicts, as a data frame.
#' Every implementation of the extension must agree with the `valid` column.
#'
#' @return data frame with the columns `path` (relative), `file` (absolute), `schema`, `valid`,
#'   `rule`, `description`, `error_pointer` (`NA` for valid fixtures) and `schema_valid`
#' @examples
#' fx <- sdm_conformance()
#' table(fx$schema, fx$valid)
#' @export
#' @concept validate
sdm_conformance <- function() {
  fx  <- spec_manifest()$fixtures
  chr <- function(k) vapply(fx, function(f) f[[k]] %||% NA_character_, character(1))
  data.frame(
    path          = chr("path"),
    file          = file.path(spec_path("conformance"), chr("path")),
    schema        = chr("schema"),
    valid         = vapply(fx, function(f) isTRUE(f$valid), logical(1)),
    rule          = chr("rule"),
    description   = chr("description"),
    error_pointer = chr("error_pointer"),
    schema_valid  = vapply(fx, function(f) f$schema_valid %||% NA, logical(1)),
    stringsAsFactors = FALSE)
}

#' Examples bundled from the specification
#'
#' @param name file name of an example, e.g. `"item-gam-diagnostics.json"`; `NULL` (default) lists
#'   the available names
#' @return a path, or the vector of names
#' @examples
#' sdm_example()
#' sdm_validate(sdm_example("item-am-static.json"))$ok
#' @export
#' @concept utils
sdm_example <- function(name = NULL) {
  dir <- spec_path("examples")
  all <- list.files(dir, "\\.json$", recursive = TRUE)
  if (is.null(name)) return(all)
  stopifnot(is_string(name))
  if (!name %in% all) cli::cli_abort("No example {.val {name}}; see {.code sdm_example()}.", call = NULL)
  file.path(dir, name)
}

#' Read a STAC document or a diagnostics bundle
#'
#' A thin helper over `jsonlite`: arrays stay lists, so that [sdm_write()] writes back what was
#' read. The place the document was read from is kept in the attribute `sdm_source`, which
#' [sdm_validate()] uses to resolve relative asset hrefs.
#'
#' @param x path or URL of a JSON document, or a JSON string
#' @return the document as a nested list
#' @examples
#' item <- sdm_read(sdm_example("item-am-static.json"))
#' item$properties[["sdm:method"]]
#' @importFrom jsonlite fromJSON
#' @export
#' @concept read
sdm_read <- function(x) {
  r   <- read_json(x)
  doc <- r$doc
  if (!is.null(r$source)) attr(doc, "sdm_source") <- r$source
  doc
}

# document, its json text and where it came from, for a list, a json string, a path or a url
# whether a string is json text (an object or an array) and not a path or a url. looked at
# before anything asks the file system: a document is far longer than a path may be
is_json_text <- function(x) {
  is.character(x) && length(x) == 1 && !is.na(x) && grepl("^[[:space:]]*[\\[{]", substr(x, 1, 256))
}

read_json <- function(x) {
  if (is.list(x)) {
    return(list(doc = x, json = NULL, source = attr(x, "sdm_source", exact = TRUE)))
  }
  if (!is.character(x) || length(x) != 1 || is.na(x)) {
    stop("`x` must be a list, a JSON string, a path or a URL.", call. = FALSE)
  }
  x <- as.character(x)
  if (is_json_text(x)) {
    # the text itself is what is parsed and validated: it is never tried as a path
    json   <- x
    source <- NULL
  } else if (is_url(x)) {
    resp <- httr2::request(x) |>
      httr2::req_user_agent(user_agent()) |>
      httr2::req_perform()
    json   <- httr2::resp_body_string(resp)
    source <- x
  } else {
    if (!file.exists(x)) stop("file not found: ", x, call. = FALSE)
    json   <- paste(readLines(x, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    source <- normalizePath(x)
  }
  list(doc = jsonlite::fromJSON(json, simplifyVector = FALSE), json = json, source = source)
}

user_agent <- function() paste0("stacsdm4r/", utils::packageVersion("stacsdm4r"))

# resolve an href against the place its document lives (a url or a local path); absolute hrefs
# are returned unchanged, a relative one with no base as NA
resolve_href <- function(href, base = NULL) {
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*://", href) || grepl("^/", href)) return(href)
  if (is.null(base)) return(NA_character_)
  rel <- sub("^\\./", "", href)
  if (is_url(base)) {
    dir <- sub("/[^/]*$", "", base)
    while (grepl("^\\.\\./", rel)) {
      rel <- sub("^\\.\\./", "", rel)
      dir <- sub("/[^/]*$", "", dir)
    }
    return(paste0(dir, "/", rel))
  }
  normalizePath(file.path(dirname(base), rel), mustWork = FALSE)
}

# bytes as a short human-readable string
fmt_bytes <- function(b) {
  if (is.null(b) || is.na(b)) return("?")
  if (is.infinite(b)) return("unlimited")
  # binary units, labelled as such (the hosted api names its plans 10 MiB, 1 GiB): one decimal,
  # dropped when it is zero
  unit <- if (b < 1024) 0 else if (b < 1024^2) 1 else if (b < 1024^3) 2 else 3
  if (unit == 0) return(sprintf("%d B", as.integer(b)))
  sprintf("%s %s", sub("\\.0$", "", sprintf("%.1f", b / 1024^unit)), c("KiB", "MiB", "GiB")[unit])
}
