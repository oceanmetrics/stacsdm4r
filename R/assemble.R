#' @include utils.R
NULL

# json ----

# keys whose value is a json array even when it has one element. jsonlite unboxes every atomic
# vector of length one, which turns `roles = "data"` into a string and breaks the document; an
# unnamed list is always an array, so these are converted to lists before serialising. an
# array of objects (sdm:areas, sdm:reviews, links) is an unnamed list already, at any length;
# one object given in its place is written as the object it is, and is invalid: a document read
# from a file must get the same verdict when it is written back (conformance fixture
# invalid/item-areas-object.json), so the wrapping is done by sdm_props() and sdm_add_area().
ARRAY_KEYS <- c(
  "stac_extensions", "roles", "bbox", "keywords", "links", "providers", "conformsTo",
  "sdm:derived_from", "sdm:predictors", "sdm:taxa", "sdm:value_range", "sdm:env_datetime",
  "ids",
  "proj:shape", "proj:transform", "proj:bbox", "raster:bands", "bands", "table:columns",
  "pmtiles:layers", "interval", "coordinates", "values", "extent", "features",
  "metrics", "response_curves", "variable_importance", "errors",
  unique(unlist(PAIRED_ARRAYS)))

# keys whose value is a json object even when it is empty
OBJECT_KEYS <- c("properties", "assets", "item_assets", "summaries", "authorities", "cube:dimensions",
                 "cube:variables", "processing:software")

# make a nested list safe for jsonlite::toJSON(auto_unbox = TRUE)
json_prep <- function(x, key = "", parent = "") {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) {
    x <- lapply(seq_len(nrow(x)), function(i) lapply(as.list(x), function(col) {
      v <- col[[i]]
      if (length(v) == 1 && is.na(v)) NULL else v
    }) |> compact())
  }
  if (is.list(x)) {
    x <- unclass(x)
    attr(x, "sdm_source") <- NULL
    if (!length(x)) {
      return(if (!is.null(names(x)) || key %in% OBJECT_KEYS) stats::setNames(list(), character()) else list())
    }
    n <- names(x)
    if (is.null(n)) {
      return(lapply(x, json_prep, key = "", parent = key))
    }
    return(stats::setNames(lapply(seq_along(x), function(i) json_prep(x[[i]], key = n[i], parent = key)), n))
  }
  if (is.factor(x)) x <- as.character(x)
  if (inherits(x, c("Date", "POSIXt"))) x <- vapply(seq_along(x), function(i) as_datetime(x[i]) %||% NA_character_, character(1))
  if (inherits(x, "AsIs") || key %in% ARRAY_KEYS || parent == "summaries") {
    return(as.list(unname(unclass(x))))
  }
  unname(x)
}

#' Serialise a STAC document to JSON
#'
#' Arrays stay arrays: `jsonlite` turns every vector of length one into a scalar when it
#' unboxes, so `roles = "data"` would be written as a string. Here the keys that STAC and the
#' extension define as arrays (`stac_extensions`, `roles`, `bbox`, `keywords`, `links`,
#' `sdm:predictors`, `sdm:derived_from`, `raster:bands`, the `roles` and `ids` of an area, the
#' arrays of a diagnostics bundle, every entry of `summaries`, ...) are written as arrays
#' whatever their length, and so is anything wrapped in `I()`. An array of objects, such as
#' `sdm:areas` and `sdm:reviews`, is an unnamed list, which is an array at any length:
#' [sdm_props()], [sdm_add_area()] and [sdm_add_review()] build it from one object or several.
#' An object, such as the `reviewer` of a review, stays an object. Empty `assets` and
#' `properties` are written as objects, `NULL` as `null`, and numbers with full precision.
#'
#' @param x a document as a nested list
#' @param pretty indent the output
#' @param arrays layout of an array of scalars (`bbox`, `stac_extensions`, `roles`,
#'   `sdm:value_range`, a coordinate pair, ...) in pretty output: `"expanded"` (default) writes
#'   one element per line, `"inline"` writes the array on one line. Arrays of objects and of
#'   arrays are laid out the same either way, and the two layouts parse to the same document.
#' @return a JSON string
#' @examples
#' doc <- list(type = "Feature", stac_extensions = sdm_extension(), bbox = c(-71, 40, -65, 45),
#'   assets = list(data = list(href = "https://example.org/surface.tif", roles = "data")))
#' sdm_to_json(doc)
#' cat(sdm_to_json(doc, arrays = "inline"))
#' @importFrom jsonlite toJSON
#' @export
#' @concept assemble
sdm_to_json <- function(x, pretty = TRUE, arrays = c("expanded", "inline")) {
  stopifnot(is.list(x))
  arrays <- match.arg(arrays)
  x      <- json_prep(x)
  if (arrays == "inline") x <- inline_scalars(x)
  json <- jsonlite::toJSON(x, auto_unbox = TRUE, pretty = pretty, null = "null",
                           na = "null", digits = NA)
  as.character(json)
}

# after json_prep(): an array whose entries are all scalars of one kind (or null) becomes an
# atomic vector kept as an array, which jsonlite writes on one line. an array that mixes
# strings with numbers or booleans stays a list, as json has no vector for it.
inline_scalars <- function(x) {
  if (!is.list(x)) return(x)
  if (!is.null(names(x)) || !length(x)) return(lapply(x, inline_scalars))
  scalar <- vapply(x, function(e) is.null(e) || (is.atomic(e) && length(e) == 1 && is.null(names(e))), logical(1))
  if (!all(scalar)) return(lapply(x, inline_scalars))
  kind <- unique(vapply(Filter(function(e) !is.null(e) && !is.na(e), x), function(e) {
    if (is.character(e)) "character" else if (is.logical(e)) "logical" else "numeric"
  }, character(1)))
  if (length(kind) > 1) return(x)
  I(unlist(lapply(x, function(e) if (is.null(e)) NA else e)))
}

#' Write a STAC document or a diagnostics bundle as JSON
#'
#' @param x a document as a nested list
#' @param path file to write; folders are created
#' @param pretty indent the output
#' @param arrays layout of arrays of scalars, `"expanded"` (default) or `"inline"`; see
#'   [sdm_to_json()]
#' @return `path`, invisibly
#' @examples
#' f <- tempfile(fileext = ".json")
#' sdm_write(sdm_catalog("example", "An example catalog"), f)
#' sdm_read(f)$type
#' @seealso [sdm_to_json()] for the rules that keep arrays arrays
#' @export
#' @concept assemble
sdm_write <- function(x, path, pretty = TRUE, arrays = c("expanded", "inline")) {
  stopifnot(is.list(x), is_string(path))
  arrays <- match.arg(arrays)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- file(path, open = "wb", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(enc2utf8(sdm_to_json(x, pretty = pretty, arrays = arrays)), con, useBytes = TRUE)
  invisible(path)
}

# pieces ----

# bbox [w, s, e, n] -> geojson polygon
bbox_polygon <- function(bbox) {
  ring <- list(c(bbox[1], bbox[2]), c(bbox[3], bbox[2]), c(bbox[3], bbox[4]),
               c(bbox[1], bbox[4]), c(bbox[1], bbox[2]))
  list(type = "Polygon", coordinates = list(lapply(ring, as.numeric)))
}

#' A STAC link
#'
#' @param rel relation, e.g. `"self"`, `"canonical"`, `"via"`, `"describedby"`, `"pmtiles"`
#' @param href target
#' @param type media type of the target
#' @param title human-readable title
#' @param ... further fields, e.g. `"pmtiles:layers" = "range"`
#' @return a named list
#' @examples
#' sdm_link("pmtiles", "https://example.org/range.pmtiles", "application/vnd.pmtiles",
#'   "pmtiles:layers" = "range")
#' @export
#' @concept assemble
sdm_link <- function(rel, href, type = NULL, title = NULL, ...) {
  stopifnot(is_string(rel), is_string(href))
  compact(c(list(rel = rel, href = href, type = type, title = title), list(...)))
}

#' A STAC asset with its SDM fields
#'
#' Fills `file:size` and `file:checksum` from the file when it is local, guesses the media type
#' from the extension and checks the `sdm:` fields against the bundled schema.
#'
#' @param href where the asset is: a URL, or the path of a local file (which
#'   [sdm_write_catalog()] copies next to the Item and links relatively)
#' @param roles asset roles; the extension recommends `"data"`, `"uncertainty"`,
#'   `"observations"`, `"effort"`, `"predictor"`, `"model"`, `"code"`, `"diagnostic"`, `"report"`,
#'   `"taxa"`, and `"area"` for the polygons of an area that [sdm_area()] names by `asset`
#' @param title,description human-readable text
#' @param type media type; default from the extension of `href`
#' @param path local file to read size and checksum from; default `href` when that is a file
#' @param ... further fields: a name without a namespace gets the `sdm:` prefix
#'   (`uncertainty_type = "se"`, `of = "data"`, `diagnostic = "roc"`, `predictor = "depth"`,
#'   `report_standard = "odmap"`, `spatial_key = sdm_spatial_key(...)`, `month = 2`,
#'   `season = "winter"`); a namespaced name such as `"raster:bands"` passes through
#' @param value_column for a table asset (GeoParquet, or Parquet keyed by `sdm:spatial_key`): the
#'   one column that holds the value the asset stands for (`sdm:value_column`). A table with
#'   several value columns, such as a mean and its uncertainty, is listed as several assets with
#'   the same `href` and a different `value_column` each; [sdm_keyed_table()] and
#'   [sdm_polygons()] build them. Since 1.1.0.
#' @param uncertainty_level for an uncertainty asset of type `ci_lower` or `ci_upper`: the level
#'   of the interval (`0.95`); of type `quantile`: the probability of the quantile (`0.05`). A
#'   proportion greater than 0 and less than 1 (`sdm:uncertainty_level`); it does not apply to
#'   `se`, `sd`, `cv` or `range`. Since 1.1.0.
#' @param version version of the extension to check the `sdm:` fields against: `"1.1.0"`
#'   (default) or `"1.0.0"`
#' @return a named list
#' @examples
#' sdm_asset("https://example.org/sdm/probability_se.tif", roles = "uncertainty",
#'   title = "Standard error", uncertainty_type = "se", of = "data")
#' @export
#' @concept assemble
sdm_asset <- function(href, roles = "data", title = NULL, description = NULL,
                      type = sdm_media_type(href), path = NULL, ..., value_column = NULL,
                      uncertainty_level = NULL, version = "1.1.0") {
  stopifnot(is_string(href), is.character(roles), length(roles) >= 1)
  version <- check_version(version)
  if (is.null(path) && !is_url(href) && file.exists(href) && !dir.exists(href)) path <- href
  extra <- sdm_names(c(list(...), compact(list(value_column = value_column, uncertainty_level = uncertainty_level))))
  for (f in intersect(c("sdm:month", "sdm:h3_resolution"), names(extra))) {
    v <- extra[[f]]
    if (is.numeric(v) && all(v == round(v))) extra[[f]] <- as.integer(v)
  }
  asset <- compact(c(list(href = href, type = type, title = title, description = description,
                          roles = as.list(roles)), extra))
  if (!is.null(path)) {
    stopifnot("`path` is not a file" = file.exists(path) && !dir.exists(path))
    asset[["file:size"]]     <- file.size(path)
    asset[["file:checksum"]] <- sdm_checksum(path)
    attr(asset, "sdm_path")  <- normalizePath(path)
  }
  check_fields(asset[startsWith(names(asset), "sdm:")], "asset", version = version, what = "asset fields")
  asset
}

# extension identifiers a document needs, from the field prefixes and link relations it uses
used_extensions <- function(doc) {
  props  <- if (identical(doc$type, "Feature")) doc$properties else doc
  assets <- c(doc$assets %||% list(), doc$item_assets %||% list())
  keys   <- unique(c(names(props), unlist(lapply(assets, names)), names(doc$summaries %||% list())))
  rels   <- vapply(doc$links %||% list(), function(l) l$rel %||% "", character(1))
  has    <- function(prefix) any(startsWith(keys, prefix))
  c(if (has("proj:")) STAC_EXT[["projection"]],
    if (has("raster:")) STAC_EXT[["raster"]],
    if (has("table:")) STAC_EXT[["table"]],
    if (has("file:")) STAC_EXT[["file"]],
    if (has("sci:")) STAC_EXT[["scientific"]],
    if (has("processing:")) STAC_EXT[["processing"]],
    if (has("cube:")) STAC_EXT[["datacube"]],
    if (any(c("version", "deprecated") %in% keys)) STAC_EXT[["version"]],
    if (any(rels %in% c("pmtiles", "xyz", "tilejson", "wmts", "3dtiles"))) STAC_EXT[["web_map_links"]],
    # item_assets is a core field from stac 1.1.0 on; before that it is an extension
    if (!is.null(doc$item_assets) && identical(doc$stac_version, "1.0.0")) STAC_EXT[["item_assets"]])
}

# a version of stac the constructors write
check_stac_version <- function(stac_version) {
  if (!is_string(stac_version) || !stac_version %in% STAC_VERSIONS) {
    stop("`stac_version` must be one of: ", paste(STAC_VERSIONS, collapse = ", "), call. = FALSE)
  }
  stac_version
}

# stac_extensions of a document: those its fields need, any others it already lists, and the
# sdm identifier last
extension_list <- function(doc, extra = NULL) {
  listed <- c(unlist(doc$stac_extensions), extra)
  is_sdm <- grepl("/stac-sdm/", listed, fixed = TRUE)
  as.list(unique(c(used_extensions(doc), listed[!is_sdm], listed[is_sdm])))
}

# stop with the errors of a validation
stop_invalid <- function(v, what) {
  if (!isFALSE(v$ok)) return(invisible(TRUE))
  cli::cli_abort(c(
    "{what} is not valid against the SDM extension:",
    stats::setNames(paste0(v$errors$pointer, ": ", v$errors$message), rep("x", nrow(v$errors)))),
    class = "sdm_invalid", call = NULL)
}

# item ----

#' Build a STAC Item for an SDM surface
#'
#' Assembles a STAC Item (1.1.0 unless `stac_version` says otherwise) around a `sdm:` block and
#' validates it. The structural
#' extensions in use (projection, raster, table, file, scientific, processing, version, datacube,
#' web-map-links) are recognised from the fields and listed in `stac_extensions`.
#'
#' @param id Item id; see [sdm_item_id()]
#' @param props the `sdm:` block from [sdm_props()] or [sdm_from_rmm()]
#' @param assets named list of assets from [sdm_asset()]
#' @param bbox `c(west, south, east, north)` in longitude and latitude
#' @param geometry a GeoJSON geometry as a list; default the polygon of `bbox`
#' @param datetime the single date-time of the Item: a string, `Date` or `POSIXct`. STAC needs
#'   either this or both `start_datetime` and `end_datetime`; when neither is given, now
#' @param start_datetime,end_datetime the observation window; `datetime` is then written as `null`
#' @param title,description human-readable text
#' @param collection id of the Collection the Item belongs to
#' @param links list of links from [sdm_link()]
#' @param version version of the Item itself, the `version` field of the version extension (a
#'   data version such as `"v7"`); not the version of the SDM extension, which is `sdm_version`
#' @param extensions further extension identifiers to list
#' @param ... further properties, e.g. `"sci:citation" = "..."`, `"processing:lineage" = "..."`
#' @param sdm_version version of the SDM extension the Item is written for: `"1.1.0"` (default)
#'   or `"1.0.0"`. It decides the identifier in `stac_extensions` and with it the schema the Item
#'   is checked against. Build `props` with the same `version` in [sdm_props()].
#' @param stac_version STAC version to stamp: `"1.1.0"` (default) or `"1.0.0"`
#' @return the Item as a nested list; write it with [sdm_write()]
#' @examples
#' item <- sdm_item(
#'   id     = sdm_item_id("example", "Gadus morhua", "gam"),
#'   props  = sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
#'   assets = list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
#'   bbox   = c(-71, 40, -65, 45),
#'   datetime = "2019-01-01")
#' item$stac_extensions
#' @export
#' @concept assemble
sdm_item <- function(id, props, assets = list(), bbox = NULL, geometry = NULL, datetime = NULL,
                     start_datetime = NULL, end_datetime = NULL, title = NULL, description = NULL,
                     collection = NULL, links = list(), version = NULL, extensions = NULL, ...,
                     sdm_version = "1.1.0", stac_version = "1.1.0") {
  sdm_version  <- check_version(sdm_version)
  stac_version <- check_stac_version(stac_version)
  stopifnot(is_string(id), is.list(props), is.list(assets), is.list(links),
            "`assets` must be named by asset key" = !length(assets) || !is.null(names(assets)),
            "`bbox` must be c(west, south, east, north)" = is.null(bbox) || (is.numeric(bbox) && length(bbox) == 4))
  ranged <- !is.null(start_datetime) || !is.null(end_datetime)
  if (ranged) stopifnot("give both `start_datetime` and `end_datetime`" = !is.null(start_datetime) && !is.null(end_datetime))
  if (is.null(datetime) && !ranged) datetime <- Sys.time()
  if (is.null(geometry) && !is.null(bbox)) geometry <- bbox_polygon(bbox)

  properties <- list(datetime = NULL)
  properties["datetime"] <- list(as_datetime(datetime))
  properties <- c(
    properties,
    compact(list(
      start_datetime = as_datetime(start_datetime),
      end_datetime   = as_datetime(end_datetime, end = TRUE),
      title          = title,
      description    = description,
      version        = if (!is.null(version)) as.character(version))),
    list(...),
    props)
  if (anyDuplicated(names(properties))) {
    stop("property given twice: ", paste(unique(names(properties)[duplicated(names(properties))]), collapse = ", "), call. = FALSE)
  }

  item <- list(
    type            = "Feature",
    stac_version    = stac_version,
    stac_extensions = list(),
    id              = id,
    geometry        = geometry,
    bbox            = if (!is.null(bbox)) as.numeric(bbox),
    properties      = properties,
    links           = unname(links),
    assets          = if (length(assets)) assets else stats::setNames(list(), character()),
    collection      = collection)
  # a null geometry is written as null (stac allows it); a null bbox or collection is left out
  item <- item[!vapply(item, is.null, logical(1)) | names(item) == "geometry"]
  item$stac_extensions <- extension_list(item, c(extensions, sdm_extension(sdm_version)))
  stop_invalid(sdm_validate(item, advice = FALSE), "The Item")
  item
}

# terra datatype -> raster extension data_type
RASTER_TYPES <- c(INT1U = "uint8", INT1S = "int8", INT2U = "uint16", INT2S = "int16", INT4U = "uint32",
                  INT4S = "int32", INT8U = "uint64", INT8S = "int64", FLT4S = "float32", FLT8S = "float64")

# statistics of each band of a raster, as gdal embeds them: minimum, maximum, mean, standard
# deviation (of the population) and the share of valid cells in percent
band_statistics <- function(r) {
  st <- terra::global(r, c("min", "max", "mean", "std", "notNA"), na.rm = TRUE)
  data.frame(min = st$min, max = st$max, mean = st$mean, std = st$std, valid = 100 * st$notNA / terra::ncell(r))
}

# projection and raster extension fields of a raster file, plus its lon/lat bbox
raster_fields <- function(path, unit = NULL, stats = TRUE) {
  need_pkg("terra", "to read a raster")
  r   <- terra::rast(path)
  ext <- terra::ext(r)
  bb  <- unname(as.vector(ext))[c(1, 3, 2, 4)]
  has_crs <- nzchar(terra::crs(r))
  if (!has_crs || terra::is.lonlat(r)) {
    bb_ll <- bb
  } else {
    poly  <- terra::project(terra::as.polygons(ext, crs = terra::crs(r)), "EPSG:4326")
    bb_ll <- unname(as.vector(terra::ext(poly)))[c(1, 3, 2, 4)]
    bb_ll <- pmin(pmax(bb_ll, c(-180, -90, -180, -90)), c(180, 90, 180, 90))
  }
  d    <- if (has_crs) terra::crs(r, describe = TRUE) else list(authority = NA, code = NA)
  code <- if (!is.na(d$code) && !is.na(d$authority)) paste0(d$authority, ":", d$code) else NULL
  res  <- terra::res(r)
  proj <- compact(list(
    `proj:code`      = code,
    `proj:wkt2`      = if (is.null(code) && has_crs) terra::crs(r),
    `proj:shape`     = c(terra::nrow(r), terra::ncol(r)),
    `proj:transform` = c(res[1], 0, bb[1], 0, -res[2], bb[4], 0, 0, 1),
    `proj:bbox`      = bb))
  dt <- terra::datatype(r)
  st <- if (stats) band_statistics(r) else NULL
  bands <- lapply(seq_len(terra::nlyr(r)), function(i) {
    compact(list(
      name       = if (nzchar(names(r)[i])) names(r)[i],
      data_type  = if (dt[i] %in% names(RASTER_TYPES)) unname(RASTER_TYPES[dt[i]]),
      nodata     = if (startsWith(dt[i], "FLT")) "nan" else if (!is.na(terra::NAflag(r))) terra::NAflag(r),
      unit       = unit,
      statistics = if (!is.null(st) && all(is.finite(unlist(st[i, ])))) list(
        minimum = st$min[i], maximum = st$max[i], mean = st$mean[i], stddev = st$std[i],
        valid_percent = st$valid[i])))
  })
  list(bbox = bb_ll, fields = c(proj, list(`raster:bands` = bands)))
}

#' Build a STAC Item from a raster file
#'
#' Fills what can be read from the file, so it cannot disagree with it: the bounding box and
#' geometry, the projection extension (`proj:code`, `proj:shape`, `proj:transform`, `proj:bbox`),
#' the raster extension (`raster:bands` with data type, nodata and statistics) and the file
#' extension (`file:size`, `file:checksum`).
#'
#' @param x path of a GeoTIFF (ideally from [sdm_cog()]), or the list [sdm_cog()] returns, whose
#'   EPSG:3857 copy is then added as a second asset with role `visual`
#' @param props the `sdm:` block from [sdm_props()]
#' @param id Item id; default the file name without its extension
#' @param href where the file will be served from; default the local path, which
#'   [sdm_write_catalog()] copies next to the Item and links relatively
#' @param asset_key key of the data asset
#' @param asset_title title of the data asset
#' @param assets further assets (named list of [sdm_asset()]), e.g. uncertainty and diagnostics
#' @param stats whether to compute band statistics, which reads the whole raster
#' @param ... further arguments of [sdm_item()], such as `title`, `datetime`, `collection`
#' @return the Item as a nested list
#' @examplesIf requireNamespace("terra", quietly = TRUE)
#' r   <- terra::rast(nrows = 20, ncols = 30, xmin = -71, xmax = -65, ymin = 40, ymax = 45,
#'   crs = "EPSG:4326", vals = runif(600))
#' cog <- sdm_cog(r, tempfile(fileext = ".tif"), web_mercator = FALSE)
#' item <- sdm_item_from_raster(cog,
#'   props = sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
#'   id = "example-gadus_morhua", datetime = "2019-01-01")
#' item$assets$data[["proj:shape"]]
#' @export
#' @concept assemble
sdm_item_from_raster <- function(x, props, id = NULL, href = NULL, asset_key = "data",
                                 asset_title = NULL, assets = list(), stats = TRUE, ...) {
  mercator <- NULL
  if (is.list(x) && !is.null(x$path)) {
    mercator <- x$web_mercator$path
    x        <- x$path
  }
  stopifnot("`x` must be the path of a raster file, or the result of sdm_cog()" = is_string(x) && file.exists(x),
            is.list(props), is_string(asset_key))
  if (is.null(id)) id <- sdm_slug(tools::file_path_sans_ext(basename(x)))
  raster_asset <- function(path, href, roles, title) {
    rf   <- raster_fields(path, unit = props[["sdm:value_unit"]], stats = stats)
    type <- if (isTRUE(tryCatch(sdm_is_cog(path), error = function(e) FALSE))) MEDIA_TYPES[["tif"]] else "image/tiff; application=geotiff"
    a    <- sdm_asset(href %||% path, roles = roles, title = title, type = type, path = path)
    list(asset = structure(c(a, rf$fields), sdm_path = attr(a, "sdm_path")), bbox = rf$bbox)
  }
  main <- raster_asset(x, href, "data", asset_title)
  out  <- stats::setNames(list(main$asset), asset_key)
  if (!is.null(mercator)) {
    merc_href <- if (is.null(href)) NULL else paste0(tools::file_path_sans_ext(href), "_3857.tif")
    out[["visual"]] <- raster_asset(mercator, merc_href, "visual", "EPSG:3857 copy for web maps")$asset
  }
  sdm_item(id = id, props = props, assets = c(out, assets), bbox = main$bbox, ...)
}

# areas and reviews of a document that exists ----

# append objects to an array field of an Item (its properties) or a Collection (its top level).
# nothing else of the document changes. an object the field already holds is not added again.
add_objects <- function(doc, field, new) {
  if (!is.list(doc) || !isTRUE(doc$type %in% c("Feature", "Collection"))) {
    stop("`item` must be a STAC Item or Collection as a list: read a file with sdm_read().", call. = FALSE)
  }
  listed  <- unlist(doc$stac_extensions)
  version <- Filter(function(v) sdm_extension(v) %in% listed, sdm_versions())
  if (!length(version)) {
    cli::cli_abort(c(
      "The document does not name the SDM extension in {.field stac_extensions}, so {.field {field}} cannot be added.",
      "i" = "Its identifier is {.url {sdm_extension()}}."),
      class = "sdm_invalid", call = NULL)
  }
  if (!field %in% names(read_schema(paste0("sdm-", version[1]))$definitions$fields$properties)) {
    cli::cli_abort(c(
      "{.field {field}} is not a field of version {version[1]} of the SDM extension, which the document names.",
      "i" = "It came with 1.1.0, which is additive: replace the identifier in {.field stac_extensions} with {.url {sdm_extension()}}."),
      class = "sdm_invalid", call = NULL)
  }
  is_item <- identical(doc$type, "Feature")
  props   <- if (is_item) doc$properties else doc
  old     <- props[[field]]
  if (!is.null(old) && (!is.list(old) || !is.null(names(old)))) {
    stop("`", field, "` of the document is not an array.", call. = FALSE)
  }
  text <- function(x) sdm_to_json(list(x = x), pretty = FALSE)
  have <- vapply(old %||% list(), text, character(1))
  for (x in new) {
    if (text(x) %in% have) next
    old  <- c(old, list(x))
    have <- c(have, text(x))
  }
  if (is_item) doc$properties[[field]] <- old else doc[[field]] <- old
  doc
}

#' Add an area or an expert review to an Item
#'
#' Appends to `sdm:areas` or `sdm:reviews` of an Item (in its `properties`) or of a Collection
#' (at its top level) that exists, for example one read with [sdm_read()]. Nothing else of the
#' document changes: not its `version`, its date-times or its `stac_extensions`. An area or a
#' review the document already holds, the same in every field, is not added a second time.
#'
#' Both fields came with version 1.1.0 of the extension: a document that names the 1.0.0
#' identifier is refused, with the identifier to replace it by.
#'
#' A review is of one version of a surface. `sdm_add_review()` does not guess which: give
#' `version` to [sdm_review()].
#'
#' @param item Item (or Collection) as a list
#' @param area one [sdm_area()] object, or a list of them
#' @param review one [sdm_review()] object, or a list of them
#' @return the document with the area or the review added
#' @examples
#' item <- sdm_read(sdm_example("item-nc-seasonal.json"))
#' item <- sdm_add_area(item, sdm_area("mask", scheme = "eez",
#'   gazetteer = "https://example.org/places", ids = "eez:8456"))
#' item <- sdm_add_review(item, sdm_review(
#'   sdm_reviewer("Josiah Carberry", "https://orcid.org/0000-0002-1825-0097"),
#'   date = "2026-11-20", rating = 4, comment = "Core range is right."))
#' str(item$properties[c("sdm:areas", "sdm:reviews")])
#' sdm_validate(item)$ok
#' @export
#' @concept assemble
sdm_add_area <- function(item, area) {
  areas <- as_objects(area, "roles", "area", "sdm_area()")
  check_fields(list(`sdm:areas` = areas), what = "Area Object")
  add_objects(item, "sdm:areas", areas)
}

#' @rdname sdm_add_area
#' @export
sdm_add_review <- function(item, review) {
  reviews <- as_objects(review, "reviewer", "review", "sdm_review()")
  for (r in reviews) if (is.list(r) && !is.null(r$reviewer)) check_reviewer(r$reviewer)
  check_fields(list(`sdm:reviews` = reviews), what = "Review Object")
  add_objects(item, "sdm:reviews", reviews)
}

# collection and catalog ----

# union of item bboxes and the span of their date-times
items_extent <- function(items) {
  bboxes <- compact(lapply(items, function(i) if (!is.null(i$bbox)) as.numeric(unlist(i$bbox))[1:4]))
  bbox <- if (length(bboxes)) {
    m <- do.call(rbind, bboxes)
    c(min(m[, 1]), min(m[, 2]), max(m[, 3]), max(m[, 4]))
  } else c(-180, -90, 180, 90)
  starts <- unlist(lapply(items, function(i) i$properties$start_datetime %||% i$properties$datetime))
  ends   <- unlist(lapply(items, function(i) i$properties$end_datetime %||% i$properties$datetime))
  list(bbox = bbox, interval = list(if (length(starts)) min(starts), if (length(ends)) max(ends)))
}

# the values the items take for the fields a catalog is searched by
items_summaries <- function(items) {
  fields <- c(SDM_REQUIRED, "sdm:value_unit")
  out <- lapply(fields, function(f) {
    v <- unique(unlist(lapply(items, function(i) i$properties[[f]])))
    if (length(v)) as.list(sort(v))
  })
  out <- compact(stats::setNames(out, fields))
  taxa <- unique(unlist(lapply(items, function(i) {
    c(i$properties[["sdm:taxon"]]$scientific_name,
      vapply(i$properties[["sdm:taxa"]] %||% list(), function(t) t$scientific_name, character(1)))
  })))
  if (length(taxa)) out[["sdm:taxon"]] <- lapply(sort(taxa), function(t) list(scientific_name = t))
  out
}

#' Build a STAC Collection of SDM Items
#'
#' The extent is the union of the Items, which are linked as `./items/<id>.json` (the layout
#' [sdm_write_catalog()] writes). `summaries` list the values the Items take for the required
#' `sdm:` fields and their taxa, which is also what declares the extension on a Collection that
#' has no `sdm:` block of its own.
#'
#' @param id Collection id
#' @param description what the Collection holds
#' @param items list of Items from [sdm_item()]
#' @param title human-readable title
#' @param props an `sdm:` block from [sdm_props()] for a Collection whose Items share it; `NULL`
#'   leaves the top level without `sdm:` fields
#' @param license SPDX identifier
#' @param providers list of providers, each a list with `name`, `roles`, `url`
#' @param keywords character vector
#' @param links further links from [sdm_link()]
#' @param assets,item_assets named lists of assets and asset definitions
#' @param version version of the Collection itself, the `version` field of the version
#'   extension; not the version of the SDM extension, which is `sdm_version`
#' @param ... further top-level fields, e.g. `"sci:citation" = "..."`
#' @param sdm_version version of the SDM extension the Collection is written for: `"1.1.0"`
#'   (default) or `"1.0.0"`; see [sdm_item()]
#' @param stac_version STAC version to stamp: `"1.1.0"` (default) or `"1.0.0"`. Under 1.0.0
#'   `item_assets` is not a core field, so the identifier of the item-assets extension is listed
#'   when it is used.
#' @return the Collection as a nested list
#' @examples
#' item <- sdm_item("example-gadus_morhua",
#'   sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
#'   list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
#'   bbox = c(-71, 40, -65, 45), datetime = "2019-01-01")
#' coll <- sdm_collection("example", "Example surfaces", list(item))
#' coll$summaries[["sdm:method"]]
#' @export
#' @concept assemble
sdm_collection <- function(id, description, items = list(), title = NULL, props = NULL,
                           license = "CC-BY-4.0", providers = NULL, keywords = NULL, links = list(),
                           assets = NULL, item_assets = NULL, version = NULL, ...,
                           sdm_version = "1.1.0", stac_version = "1.1.0") {
  sdm_version  <- check_version(sdm_version)
  stac_version <- check_stac_version(stac_version)
  stopifnot(is_string(id), is_string(description), is.list(items), is.list(links))
  if (length(items) && !is.null(items$type)) items <- list(items)
  ext       <- items_extent(items)
  summaries <- items_summaries(items)
  if (!length(summaries) && is.null(props) && is.null(assets) && is.null(item_assets)) {
    stop("a Collection needs `items` or `props`: without either it carries no sdm: field.", call. = FALSE)
  }
  coll <- c(
    compact(list(
      type            = "Collection",
      stac_version    = stac_version,
      stac_extensions = list(),
      id              = id,
      title           = title,
      description     = description,
      license         = license,
      keywords        = if (!is.null(keywords)) as.list(keywords),
      providers       = providers,
      version         = if (!is.null(version)) as.character(version),
      extent          = list(
        spatial  = list(bbox = list(ext$bbox)),
        temporal = list(interval = list(ext$interval))))),
    list(...),
    props %||% list(),
    compact(list(
      summaries   = if (length(summaries)) summaries,
      assets      = assets,
      item_assets = item_assets)),
    list(links = c(unname(links), lapply(items, item_link))))
  coll$stac_extensions <- extension_list(coll, sdm_extension(sdm_version))
  stop_invalid(sdm_validate(coll, advice = FALSE), "The Collection")
  coll
}

item_link <- function(item) {
  compact(list(rel = "item", href = sprintf("./items/%s.json", item$id), type = "application/geo+json",
               title = item$properties$title))
}

#' Merge an Item into a Collection
#'
#' Adds the Item link (or replaces it, by id), widens the spatial and temporal extent and adds
#' the Item's values to `summaries`. A pure function: merging the same Item twice changes
#' nothing, which is what makes publishing idempotent.
#'
#' @param collection Collection from [sdm_collection()] or [sdm_read()]
#' @param item Item from [sdm_item()]
#' @return the updated Collection
#' @examples
#' mk <- function(id, bbox) sdm_item(id,
#'   sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
#'   list(data = sdm_asset("https://example.org/sdm/surface.tif")), bbox = bbox,
#'   datetime = "2019-01-01")
#' coll <- sdm_collection("example", "Example surfaces", list(mk("a", c(-71, 40, -65, 45))))
#' coll <- sdm_collection_merge(coll, mk("b", c(-60, 30, -50, 42)))
#' unlist(coll$extent$spatial$bbox)
#' @export
#' @concept assemble
sdm_collection_merge <- function(collection, item) {
  stopifnot(identical(collection$type, "Collection"), identical(item$type, "Feature"))
  link <- item_link(item)
  keep <- vapply(collection$links, function(l) !(identical(l$rel, "item") && identical(l$href, link$href)), logical(1))
  first <- !any(vapply(collection$links, function(l) identical(l$rel, "item"), logical(1)))
  collection$links <- c(collection$links[keep], list(link))

  bb  <- as.numeric(unlist(collection$extent$spatial$bbox[[1]]))
  ibb <- if (!is.null(item$bbox)) as.numeric(unlist(item$bbox))[1:4]
  if (!is.null(ibb)) {
    bb <- if (first || length(bb) != 4) ibb else c(min(bb[1], ibb[1]), min(bb[2], ibb[2]), max(bb[3], ibb[3]), max(bb[4], ibb[4]))
    collection$extent$spatial$bbox <- list(bb)
  }
  iv <- collection$extent$temporal$interval[[1]]
  lo <- item$properties$start_datetime %||% item$properties$datetime
  hi <- item$properties$end_datetime %||% item$properties$datetime
  collection$extent$temporal$interval <- list(list(
    if (is.null(iv[[1]])) lo else if (is.null(lo)) iv[[1]] else min(iv[[1]], lo),
    if (length(iv) < 2 || is.null(iv[[2]])) hi else if (is.null(hi)) iv[[2]] else max(iv[[2]], hi)))

  new <- items_summaries(list(item))
  old <- collection$summaries %||% list()
  for (f in names(new)) {
    if (f == "sdm:taxon") {
      names_old <- vapply(old[[f]] %||% list(), function(t) t$scientific_name %||% "", character(1))
      add       <- new[[f]][!vapply(new[[f]], function(t) t$scientific_name, character(1)) %in% names_old]
      old[[f]]  <- c(old[[f]] %||% list(), add)
    } else {
      old[[f]] <- as.list(sort(unique(c(unlist(old[[f]]), unlist(new[[f]])))))
    }
  }
  if (length(old)) collection$summaries <- old
  collection$stac_extensions <- extension_list(collection)
  collection
}

#' Build a STAC Catalog
#'
#' The root of a static catalog: a node of the federation keeps one at `catalog.json`.
#'
#' @param id Catalog id
#' @param description what the Catalog holds
#' @param title human-readable title
#' @param children Collections (from [sdm_collection()]) or their ids, linked as
#'   `./<id>/collection.json`
#' @param links further links from [sdm_link()]
#' @param stac_version STAC version to stamp: `"1.1.0"` (default) or `"1.0.0"`
#' @return the Catalog as a nested list
#' @examples
#' sdm_catalog("example", "SDM surfaces of the Example Marine Institute", children = "ranges")$links
#' @export
#' @concept assemble
sdm_catalog <- function(id, description, title = NULL, children = list(), links = list(),
                        stac_version = "1.1.0") {
  stac_version <- check_stac_version(stac_version)
  stopifnot(is_string(id), is_string(description), is.list(links))
  if (is.list(children) && !is.null(children$type)) children <- list(children)
  ids <- vapply(children, function(ch) if (is.list(ch)) ch$id else as.character(ch), character(1))
  compact(list(
    type         = "Catalog",
    stac_version = stac_version,
    id           = id,
    title        = title,
    description  = description,
    links        = c(
      list(list(rel = "root", href = "./catalog.json", type = "application/json")),
      unname(links),
      lapply(ids, child_link))))
}

child_link <- function(id) list(rel = "child", href = sprintf("./%s/collection.json", id), type = "application/json")

# item index ----

#' Write the one-file index of a Collection's Items
#'
#' A Parquet file with one row per Item, so a harvester or a client reads a whole Collection in
#' one request instead of one per Item. It follows the layout of stac-geoparquet for the columns
#' a catalog is filtered by (`id`, `collection`, `geometry` as WKB with GeoParquet metadata,
#' `bbox`, `datetime`, `start_datetime`, `end_datetime`, and the scalar `sdm:` fields under their
#' own names), and keeps the complete Item as a JSON string in the column `item`, from which
#' [sdm_read_index()] restores it exactly. `assets` and `links` are JSON strings too.
#'
#' Link the file from the Collection as an asset with the key `items`, the media type
#' `application/vnd.apache.parquet` and the role `collection-mirror`; [sdm_write_catalog()]
#' does that.
#'
#' @param items list of Items
#' @param path Parquet file to write
#' @return `path`, invisibly
#' @examplesIf requireNamespace("arrow", quietly = TRUE)
#' item <- sdm_read(sdm_example("item-am-static.json"))
#' f <- sdm_item_index(list(item), tempfile(fileext = ".parquet"))
#' names(arrow::read_parquet(f))
#' @export
#' @concept assemble
sdm_item_index <- function(items, path) {
  need_pkg("arrow", "to write the item index")
  stopifnot(is.list(items), length(items) > 0, is_string(path))
  if (!is.null(items$type)) items <- list(items)
  chr <- function(f) vapply(items, function(i) {
    v <- f(i)
    if (is.null(v) || length(v) != 1) NA_character_ else as.character(v)
  }, character(1))
  prop <- function(name) function(i) i$properties[[name]]
  time <- function(name) as.POSIXct(chr(prop(name)), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  bb   <- lapply(items, function(i) if (is.null(i$bbox)) rep(NA_real_, 4) else as.numeric(unlist(i$bbox))[1:4])
  scalar_fields <- c(SDM_REQUIRED, "sdm:value_unit", "sdm:method_detail", "sdm:climatological", "sdm:month", "sdm:season")

  cols <- list(
    type            = chr(function(i) i$type),
    stac_version    = chr(function(i) i$stac_version),
    id              = chr(function(i) i$id),
    collection      = chr(function(i) i$collection),
    datetime        = time("datetime"),
    start_datetime  = time("start_datetime"),
    end_datetime    = time("end_datetime"),
    title           = chr(prop("title")))
  for (f in scalar_fields) {
    v <- lapply(items, prop(f))
    if (all(vapply(v, is.null, logical(1)))) next
    cols[[f]] <- if (f == "sdm:climatological") vapply(v, function(x) if (is.null(x)) NA else isTRUE(x), logical(1))
                 else if (f == "sdm:month") vapply(v, function(x) if (is.null(x)) NA_integer_ else as.integer(x), integer(1))
                 else vapply(v, function(x) if (is.null(x)) NA_character_ else as.character(x), character(1))
  }
  cols[["sdm:taxon"]] <- chr(function(i) i$properties[["sdm:taxon"]]$scientific_name)
  json <- function(x) as.character(jsonlite::toJSON(json_prep(x), auto_unbox = TRUE, null = "null", na = "null", digits = NA))
  cols$assets <- vapply(items, function(i) json(i$assets %||% stats::setNames(list(), character())), character(1))
  cols$links  <- vapply(items, function(i) json(i$links %||% list()), character(1))
  cols$item   <- vapply(items, sdm_to_json, character(1), pretty = FALSE)

  bbox_type <- arrow::struct(xmin = arrow::float64(), ymin = arrow::float64(), xmax = arrow::float64(), ymax = arrow::float64())
  bbox_df   <- data.frame(xmin = vapply(bb, `[`, 1, 1), ymin = vapply(bb, `[`, 1, 2), xmax = vapply(bb, `[`, 1, 3), ymax = vapply(bb, `[`, 1, 4))
  cols <- c(
    cols[1:3],
    list(stac_extensions = arrow::Array$create(lapply(items, function(i) as.character(unlist(i$stac_extensions))),
                                               type = arrow::list_of(arrow::utf8()))),
    cols[-(1:3)],
    list(bbox     = arrow::Array$create(bbox_df, type = bbox_type),
         geometry = arrow::Array$create(lapply(items, function(i) geometry_wkb(i$geometry)), type = arrow::binary())))
  tbl <- do.call(arrow::Table$create, cols)
  all_bb <- do.call(rbind, bb)
  geo <- list(version = "1.1.0", primary_column = "geometry", columns = list(geometry = compact(list(
    encoding       = "WKB",
    geometry_types = list(),
    bbox           = if (all(is.finite(all_bb))) c(min(all_bb[, 1]), min(all_bb[, 2]), max(all_bb[, 3]), max(all_bb[, 4])),
    covering       = BBOX_COVERING))))
  tbl <- tbl$ReplaceSchemaMetadata(c(tbl$metadata, list(
    geo               = as.character(jsonlite::toJSON(geo, auto_unbox = TRUE)),
    `stac-geoparquet` = as.character(jsonlite::toJSON(list(version = "1.1.0", writer = user_agent()), auto_unbox = TRUE)))))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(tbl, path)
  invisible(path)
}

#' Read the Items of an item index
#'
#' @param path path of a Parquet file written by [sdm_item_index()] (any Parquet file with the
#'   complete Item as JSON in a column `item`)
#' @return list of Items
#' @examplesIf requireNamespace("arrow", quietly = TRUE)
#' item <- sdm_read(sdm_example("item-am-static.json"))
#' f <- sdm_item_index(list(item), tempfile(fileext = ".parquet"))
#' sdm_read_index(f)[[1]]$id
#' @export
#' @concept read
sdm_read_index <- function(path) {
  need_pkg("arrow", "to read the item index")
  stopifnot(is_string(path), file.exists(path))
  tbl <- arrow::read_parquet(path, col_select = "item", as_data_frame = TRUE)
  lapply(tbl$item, jsonlite::fromJSON, simplifyVector = FALSE)
}

# geoparquet 1.1 covering: the struct column `bbox` holds the bounds of each row, so a reader
# can skip row groups by their statistics
BBOX_COVERING <- list(bbox = list(xmin = list("bbox", "xmin"), ymin = list("bbox", "ymin"),
                                  xmax = list("bbox", "xmax"), ymax = list("bbox", "ymax")))

# geojson geometry (as a list) -> wkb raw vector, for the simple types an item uses; a geometry
# of another type, or none, becomes a missing value
geometry_wkb <- function(g) {
  if (!is.list(g) || !is_string(g$type)) return(NULL)
  dbl  <- function(x) writeBin(as.numeric(x), raw(), size = 8, endian = "little")
  int  <- function(x) writeBin(as.integer(x), raw(), size = 4, endian = "little")
  head <- function(code) c(as.raw(1), int(code))
  pt   <- function(p) dbl(unlist(p)[1:2])
  ring <- function(r) c(int(length(r)), unlist(lapply(r, pt)))
  poly <- function(rings) c(head(3), int(length(rings)), unlist(lapply(rings, ring)))
  switch(g$type,
    Point        = c(head(1), pt(g$coordinates)),
    Polygon      = poly(g$coordinates),
    MultiPolygon = c(head(6), int(length(g$coordinates)), unlist(lapply(g$coordinates, poly))),
    NULL)
}

# static catalog ----

#' Write a Collection and its Items as a static catalog
#'
#' Lays the files out the way a federation node serves them:
#'
#' ```
#' <dir>/catalog.json
#' <dir>/<collection id>/collection.json
#' <dir>/<collection id>/items.parquet          the item index
#' <dir>/<collection id>/items/<item id>.json
#' <dir>/<collection id>/items/<asset files>
#' ```
#'
#' An asset whose `href` is a local file is copied next to its Item and linked relatively; a URL
#' is left as it is. Links between the nodes are relative, so the folder works wherever it is
#' served from; [sdm_publish()] adds absolute `self` links for a known address. An existing
#' `catalog.json` is kept and gets the Collection as a child (once); an existing
#' `collection.json` is replaced.
#'
#' @param dir folder to write to
#' @param collection Collection from [sdm_collection()]
#' @param items list of Items from [sdm_item()]; default none beyond those the Collection links
#' @param catalog Catalog from [sdm_catalog()] for a new folder; default a minimal one
#' @param index whether to write the item index with [sdm_item_index()] (needs the `arrow`
#'   package; skipped with a message when it is missing)
#' @return invisibly, the paths written, as a list with `catalog`, `collection`, `items`,
#'   `index`, `assets`
#' @examples
#' item <- sdm_item("example-gadus_morhua",
#'   sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
#'   list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
#'   bbox = c(-71, 40, -65, 45), datetime = "2019-01-01")
#' dir <- file.path(tempdir(), "example-catalog")
#' out <- sdm_write_catalog(dir, sdm_collection("example", "Example surfaces", list(item)),
#'   list(item), index = FALSE)
#' list.files(dir, recursive = TRUE)
#' @export
#' @concept assemble
sdm_write_catalog <- function(dir, collection, items = list(), catalog = NULL, index = TRUE) {
  stopifnot(is_string(dir), identical(collection$type, "Collection"), is.list(items))
  if (length(items) && !is.null(items$type)) items <- list(items)
  cid       <- collection$id
  dir_coll  <- file.path(dir, cid)
  dir_items <- file.path(dir_coll, "items")
  dir.create(dir_items, recursive = TRUE, showWarnings = FALSE)
  structural <- c("root", "parent", "collection", "self")
  copied <- character()

  item_paths <- character()
  for (i in seq_along(items)) {
    item <- items[[i]]
    for (k in names(item$assets)) {
      a    <- item$assets[[k]]
      path <- attr(a, "sdm_path", exact = TRUE)
      if (is.null(path) && is_string(a$href) && !is_url(a$href) && file.exists(a$href) && !dir.exists(a$href)) path <- a$href
      if (!is.null(path) && file.exists(path)) {
        dst <- file.path(dir_items, basename(path))
        if (normalizePath(path) != normalizePath(dst, mustWork = FALSE)) file.copy(path, dst, overwrite = TRUE)
        copied <- c(copied, dst)
        if (!is_url(a$href)) item$assets[[k]]$href <- paste0("./", basename(path))
      }
      attr(item$assets[[k]], "sdm_path") <- NULL
    }
    # a link to a local file (the pmtiles rendition of polygons) travels with the item too
    for (j in seq_along(item$links)) {
      href <- item$links[[j]]$href
      if (is_string(href) && !is_url(href) && !grepl("^\\.{1,2}/", href) && file.exists(href) && !dir.exists(href)) {
        dst <- file.path(dir_items, basename(href))
        if (normalizePath(href) != normalizePath(dst, mustWork = FALSE)) file.copy(href, dst, overwrite = TRUE)
        copied <- c(copied, dst)
        item$links[[j]]$href <- paste0("./", basename(href))
      }
    }
    item$collection <- cid
    keep <- vapply(item$links, function(l) !isTRUE(l$rel %in% structural), logical(1))
    item$links <- c(
      list(list(rel = "root", href = "../../catalog.json", type = "application/json"),
           list(rel = "parent", href = "../collection.json", type = "application/json"),
           list(rel = "collection", href = "../collection.json", type = "application/json")),
      item$links[keep])
    items[[i]]    <- item
    item_paths[i] <- sdm_write(item, file.path(dir_items, paste0(item$id, ".json")))
    collection    <- sdm_collection_merge(collection, item)
  }

  keep <- vapply(collection$links, function(l) !isTRUE(l$rel %in% structural), logical(1))
  collection$links <- c(
    list(list(rel = "root", href = "../catalog.json", type = "application/json"),
         list(rel = "parent", href = "../catalog.json", type = "application/json")),
    collection$links[keep])

  index_path <- NULL
  if (index) {
    all_items <- read_collection_items(dir_coll, collection)
    if (!length(all_items)) {
      index <- FALSE
    } else if (!requireNamespace("arrow", quietly = TRUE)) {
      cli::cli_inform("The item index was not written: the {.pkg arrow} package is not installed.")
    } else {
      index_path <- sdm_item_index(all_items, file.path(dir_coll, "items.parquet"))
      collection$assets <- c(collection$assets %||% list(), list())
      collection$assets[["items"]] <- index_asset(index_path)
      collection$stac_extensions <- extension_list(collection)
    }
  }
  coll_path <- sdm_write(collection, file.path(dir_coll, "collection.json"))

  cat_path <- file.path(dir, "catalog.json")
  # a root catalog that is made here follows the stac version of the collection
  root     <- if (file.exists(cat_path)) sdm_read(cat_path) else catalog %||% sdm_catalog(
    sdm_slug(basename(normalizePath(dir))), "Species distribution models",
    stac_version = if (isTRUE(collection$stac_version %in% STAC_VERSIONS)) collection$stac_version else STAC_VERSIONS[1])
  link     <- child_link(cid)
  if (!any(vapply(root$links, function(l) identical(l$rel, "child") && identical(l$href, link$href), logical(1)))) {
    root$links <- c(root$links, list(link))
  }
  sdm_write(root, cat_path)
  invisible(list(catalog = cat_path, collection = coll_path, items = item_paths, index = index_path,
                 assets = unique(copied)))
}

# the collection-level asset that points at the item index
index_asset <- function(path, href = "./items.parquet") {
  list(href = href, type = MEDIA_TYPES[["parquet"]], roles = list("collection-mirror"),
       title = "All Items of this Collection in one file (stac-geoparquet layout)",
       `file:size` = file.size(path), `file:checksum` = sdm_checksum(path))
}

# every item a collection.json links, read from its folder
read_collection_items <- function(dir_coll, collection) {
  hrefs <- unlist(lapply(collection$links, function(l) if (identical(l$rel, "item")) l$href))
  paths <- file.path(dir_coll, sub("^\\./", "", hrefs))
  lapply(paths[file.exists(paths)], function(p) {
    item <- sdm_read(p)
    attr(item, "sdm_source") <- NULL
    item
  })
}
