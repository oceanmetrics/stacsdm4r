# external tools ----

#' External tools the converters use
#'
#' Checks at run time what is available: the GDAL COG driver (through `terra`), `tippecanoe` or
#' the `freestiler` package for PMTiles, `arrow` and `sf` for Parquet and GeoParquet, and
#' Portolan's `rashid` validator (version 0.5.1 or later; an older one is listed as not
#' available, with its version).
#'
#' @return data frame with `tool`, `available`, `detail` (version or path) and `used_by`
#' @examples
#' sdm_tools()
#' @export
#' @concept convert
sdm_tools <- function() {
  has   <- function(pkg) requireNamespace(pkg, quietly = TRUE)
  ver   <- function(pkg) if (has(pkg)) as.character(utils::packageVersion(pkg)) else NA_character_
  exe   <- function(name) unname(Sys.which(name))
  gdal  <- if (has("terra")) terra::gdal() else NA_character_
  cog   <- has("terra") && "COG" %in% terra::gdal(drivers = TRUE)$name
  # rashid counts as available from the version whose report the package reads
  rashid_ver    <- if (nzchar(exe("rashid"))) rashid_version(exe("rashid")) else numeric_version(NA_character_, strict = FALSE)
  rashid_ok     <- !is.na(rashid_ver) && rashid_ver >= RASHID_MIN_VERSION
  rashid_detail <- if (!nzchar(exe("rashid"))) NA_character_ else if (is.na(rashid_ver)) "unknown version" else if (rashid_ok) as.character(rashid_ver) else sprintf("%s (needs %s or later)", as.character(rashid_ver), RASHID_MIN_VERSION)
  tools <- list(
    list("terra",       has("terra"),            ver("terra"),            "sdm_cog(), sdm_is_cog(), sdm_item_from_raster()"),
    list("gdal",        !is.na(gdal),            gdal,                    "sdm_cog()"),
    list("gdal_cog",    cog,                     if (cog) "COG driver" else NA_character_, "sdm_cog()"),
    list("sf",          has("sf"),               ver("sf"),               "sdm_polygons()"),
    list("arrow",       has("arrow"),            ver("arrow"),            "sdm_polygons(), sdm_keyed_table(), sdm_item_index()"),
    list("tippecanoe",  nzchar(exe("tippecanoe")), exe("tippecanoe"),     "sdm_polygons() (PMTiles)"),
    list("freestiler",  has("freestiler"),       ver("freestiler"),       "sdm_polygons() (PMTiles, when tippecanoe is absent)"),
    list("rashid",      rashid_ok,               rashid_detail,           "sdm_validate(level = \"conformant\") on a directory"))
  out <- data.frame(
    tool      = vapply(tools, `[[`, character(1), 1),
    available = vapply(tools, `[[`, logical(1), 2),
    detail    = vapply(tools, function(t) as.character(t[[3]]), character(1)),
    used_by   = vapply(tools, `[[`, character(1), 4),
    stringsAsFactors = FALSE)
  out$detail[(!out$available & out$tool != "rashid") | !nzchar(out$detail)] <- NA_character_
  out
}

# raster ----

# a SpatRaster from a SpatRaster, a Raster* object or a path
as_spat <- function(x) {
  need_pkg("terra", "to read and write rasters")
  if (inherits(x, "SpatRaster")) return(x)
  if (inherits(x, c("RasterLayer", "RasterStack", "RasterBrick"))) return(terra::rast(x))
  if (is_string(x) && (file.exists(x) || is_url(x))) return(terra::rast(x))
  stop("`src` must be a SpatRaster, a Raster* object or the path of a raster file.", call. = FALSE)
}

#' Test whether a GeoTIFF is cloud-optimized
#'
#' Inspects what GDAL reports: a file is accepted when GDAL says `LAYOUT=COG`, or, for a file
#' written without the COG driver, when it is tiled and carries overviews (or is too small to
#' need them: at most 512 pixels on its longer side).
#'
#' @param path path of a GeoTIFF, or its URL (read through GDAL's `/vsicurl/`)
#' @return `TRUE` or `FALSE`
#' @examplesIf requireNamespace("terra", quietly = TRUE)
#' r <- terra::rast(nrows = 20, ncols = 30, vals = runif(600))
#' sdm_is_cog(sdm_cog(r, tempfile(fileext = ".tif"), web_mercator = FALSE)$path)
#' @export
#' @concept convert
sdm_is_cog <- function(path) {
  need_pkg("terra", "to inspect a GeoTIFF")
  stopifnot(is_string(path))
  if (is_url(path)) {
    path <- paste0("/vsicurl/", path)
  } else if (!file.exists(path)) {
    stop("file not found: ", path, call. = FALSE)
  }
  info <- terra::describe(path)
  if (any(grepl("LAYOUT=COG", info, fixed = TRUE))) return(TRUE)
  # tiled: square blocks of a multiple of 16 (256x256, 512x512) or blocks narrower than the
  # image; strips are as wide as the image and a few rows high
  blk <- regmatches(info, regexpr("Block=\\d+x\\d+", info))
  if (!length(blk)) return(FALSE)
  wh    <- as.integer(strsplit(sub("Block=", "", blk[1]), "x")[[1]])
  r     <- terra::rast(path)
  tiled <- (wh[1] == wh[2] && wh[1] %% 16 == 0) || wh[1] < terra::ncol(r)
  overviews <- any(grepl("Overviews:", info, fixed = TRUE))
  small     <- max(terra::ncol(r), terra::nrow(r)) <= 512
  tiled && (overviews || small)
}

#' Write a raster as a Cloud-Optimized GeoTIFF
#'
#' Uses GDAL's COG driver through `terra` (DEFLATE compression, 256 pixel blocks, overviews
#' rebuilt), and can write a second copy reprojected to EPSG:3857 on the web-map tile grid
#' (`TILING_SCHEME=GoogleMapsCompatible`), which tile servers and web maps read without
#' resampling. The result is verified with [sdm_is_cog()].
#'
#' When the `sf` package is installed, each band carries its statistics in the file (minimum,
#' maximum, mean, standard deviation and the share of valid cells), which viewers use to stretch
#' the values without reading the whole raster and which Portolan's `rashid` validator requires
#' of a Cloud-Optimized GeoTIFF. Without `sf` the file has only the minimum and maximum.
#'
#' @param src a `SpatRaster`, a `Raster*` object or the path of a raster file; a raster without
#'   a coordinate reference system is taken to be longitude and latitude (EPSG:4326), with a
#'   warning
#' @param dst path of the GeoTIFF to write
#' @param web_mercator whether to also write `<dst>_3857.tif`, the EPSG:3857 copy
#' @param overwrite whether to replace existing files
#' @param datatype `terra` data type such as `"FLT4S"`; default that of `src`
#' @param resampling resampling of the overviews and of the EPSG:3857 copy: `"AVERAGE"` suits
#'   continuous surfaces, `"NEAREST"` categories and thresholded ranges
#' @return list with `path`, `bytes`, `is_cog`, `driver`, `statistics` (whether the full band
#'   statistics were embedded) and, when written, `web_mercator` (a list with the same elements)
#' @examplesIf requireNamespace("terra", quietly = TRUE)
#' r <- terra::rast(nrows = 20, ncols = 30, xmin = -71, xmax = -65, ymin = 40, ymax = 45,
#'   crs = "EPSG:4326", vals = runif(600))
#' out <- sdm_cog(r, tempfile(fileext = ".tif"))
#' out$is_cog
#' out$web_mercator$path
#' @export
#' @concept convert
sdm_cog <- function(src, dst, web_mercator = TRUE, overwrite = TRUE, datatype = NULL,
                    resampling = "AVERAGE") {
  r <- as_spat(src)
  stopifnot(is_string(dst), is.logical(web_mercator), length(web_mercator) == 1, is_string(resampling))
  if (!"COG" %in% terra::gdal(drivers = TRUE)$name) {
    cli::cli_abort(c(
      "This GDAL build ({terra::gdal()}) has no COG driver.",
      "i" = "GDAL 3.1 or later is needed; reinstall {.pkg terra} against a current GDAL."),
      class = "sdm_missing_tool", call = NULL)
  }
  if (!nzchar(terra::crs(r))) {
    cli::cli_warn("The raster has no coordinate reference system; assuming longitude and latitude (EPSG:4326).")
    terra::crs(r) <- "EPSG:4326"
  }
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  embed <- has_pkg("sf")
  write_one <- function(path, extra = character()) {
    if (file.exists(path) && !overwrite) stop("file exists: ", path, "; use overwrite = TRUE", call. = FALSE)
    options <- c("COMPRESS=DEFLATE", "BLOCKSIZE=256", "OVERVIEWS=IGNORE_EXISTING",
                 paste0("OVERVIEW_RESAMPLING=", resampling), extra)
    # with sf, written in two steps: terra writes the raster, and the copy that gdal makes of it
    # carries the statistics of each band
    stage <- if (embed) tempfile(fileext = ".tif") else path
    args  <- list(r, stage, filetype = "COG", overwrite = TRUE, gdal = options)
    if (!is.null(datatype)) args$datatype <- datatype
    do.call(terra::writeRaster, args)
    if (embed) {
      on.exit(unlink(stage), add = TRUE)
      embed_statistics(stage, path, options)
    }
    list(path = path, bytes = file.size(path), is_cog = sdm_is_cog(path), driver = "COG", statistics = embed)
  }
  out <- write_one(dst)
  if (web_mercator) {
    path_3857 <- paste0(tools::file_path_sans_ext(dst), "_3857.tif")
    out$web_mercator <- write_one(path_3857, c("TILING_SCHEME=GoogleMapsCompatible", paste0("WARP_RESAMPLING=", resampling)))
  }
  out
}

# copy a geotiff to a cog whose bands carry their full statistics (minimum, maximum, mean,
# standard deviation, valid percent) in the file. terra writes only the minimum and maximum, and
# a cog cannot be edited after it is written, so the statistics go into a vrt of the staged file
# and gdal's cog driver copies them.
embed_statistics <- function(stage, dst, options) {
  st  <- band_statistics(terra::rast(stage))
  vrt <- tempfile(fileext = ".vrt")
  on.exit(unlink(vrt))
  sf::gdal_utils("translate", stage, vrt, options = c("-of", "VRT"))
  xml <- paste(readLines(vrt, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  xml <- gsub("\\s*<MDI key=\"STATISTICS_[A-Z_]+\">[^<]*</MDI>", "", xml)
  for (k in seq_len(nrow(st))) {
    if (!all(is.finite(unlist(st[k, ])))) next
    mdi  <- sprintf(paste0(
      "<MDI key=\"STATISTICS_MINIMUM\">%.15g</MDI><MDI key=\"STATISTICS_MAXIMUM\">%.15g</MDI>",
      "<MDI key=\"STATISTICS_MEAN\">%.15g</MDI><MDI key=\"STATISTICS_STDDEV\">%.15g</MDI>",
      "<MDI key=\"STATISTICS_VALID_PERCENT\">%.6g</MDI>"), st$min[k], st$max[k], st$mean[k], st$std[k], st$valid[k])
    band <- sprintf("(<VRTRasterBand [^>]*band=\"%d\"[^>]*>)", k)
    # into the band's own metadata block when it has one, else a new block
    into <- paste0(band, "(\\s*<Metadata>)")
    xml  <- if (grepl(into, xml)) sub(into, paste0("\\1\\2", mdi), xml) else sub(band, paste0("\\1<Metadata>", mdi, "</Metadata>"), xml)
  }
  writeLines(xml, vrt, useBytes = TRUE)
  if (file.exists(dst)) unlink(dst)
  sf::gdal_utils("translate", vrt, dst, options = c("-of", "COG", as.vector(rbind("-co", options))))
  if (!file.exists(dst)) stop("gdal wrote no file at ", dst, call. = FALSE)
  invisible(dst)
}

# polygons ----

# arrow type names as the table extension writes them
arrow_type_name <- function(type) {
  s <- type$ToString()
  if (grepl("^timestamp", s)) "datetime" else if (grepl("^dictionary", s)) "string" else if (s == "large_string") "string" else s
}

# table:columns of a parquet file
table_columns <- function(path, descriptions = NULL) {
  sc <- arrow::ParquetFileReader$create(path)$GetSchema()
  lapply(seq_along(sc$names), function(i) {
    name <- sc$names[i]
    compact(list(name = name, type = arrow_type_name(sc$fields[[i]]$type),
                 description = if (!is.null(descriptions) && name %in% names(descriptions)) descriptions[[name]]))
  })
}

#' Write polygons as GeoParquet and PMTiles
#'
#' The representation of the extension for custom polygons, such as expert ranges: the
#' full-resolution polygons as GeoParquet with the geometry in EPSG:4326 for analysis, and a
#' PMTiles archive of vector tiles for display.
#'
#' GeoParquet is written with `sf` and `arrow` (geometry as WKB, GeoParquet 1.1 metadata with a
#' `bbox` covering column, so readers can skip row groups; the
#' coordinate reference system is left out of the metadata, which by the GeoParquet
#' specification means longitude and latitude on WGS 84). PMTiles needs the program
#' `tippecanoe` on the `PATH`, or the `freestiler` package.
#'
#' @param x an `sf` object, or the path of a vector file that `sf` reads
#' @param dir folder to write to
#' @param name file name without extension
#' @param layer name of the layer in the PMTiles archive
#' @param pmtiles whether to write the PMTiles archive: `TRUE` stops with instructions when no
#'   tiler is available, `FALSE` writes GeoParquet only
#' @param min_zoom,max_zoom zoom range of the tiles; `max_zoom = NULL` lets the tiler choose
#' @return list with `parquet` and `pmtiles` (each a list with `path` and `bytes`; `pmtiles` is
#'   `NULL` when not written), `bbox`, `layer`, `tiler`, and ready-made STAC pieces: `asset` (the
#'   `data` asset with `table:columns`, `table:primary_geometry`, `table:row_count`, `proj:code`,
#'   size and checksum) and `link` (the web-map-links `pmtiles` link)
#' @examplesIf requireNamespace("sf", quietly = TRUE) && requireNamespace("arrow", quietly = TRUE)
#' square <- sf::st_polygon(list(rbind(c(-71, 40), c(-65, 40), c(-65, 45), c(-71, 45), c(-71, 40))))
#' x <- sf::st_sf(season = "summer", geometry = sf::st_sfc(square, crs = 4326))
#' out <- sdm_polygons(x, tempdir(), name = "range", pmtiles = FALSE)
#' out$asset[["table:primary_geometry"]]
#' @export
#' @concept convert
sdm_polygons <- function(x, dir, name = "polygons", layer = name, pmtiles = TRUE, min_zoom = 0,
                         max_zoom = NULL) {
  need_pkg(c("sf", "arrow"), "to write GeoParquet")
  stopifnot(is_string(dir), is_string(name), is_string(layer), is.logical(pmtiles), length(pmtiles) == 1)
  if (is_string(x)) x <- sf::st_read(x, quiet = TRUE)
  stopifnot("`x` must be an sf object or the path of a vector file" = inherits(x, "sf"))
  if (is.na(sf::st_crs(x))) stop("`x` has no coordinate reference system.", call. = FALSE)
  tiler <- if (pmtiles) find_tiler() else NULL
  x     <- sf::st_transform(x, 4326)
  geom  <- attr(x, "sf_column")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  # geoparquet ----
  bb   <- as.numeric(sf::st_bbox(x))
  df   <- as.data.frame(sf::st_drop_geometry(x), stringsAsFactors = FALSE)
  if ("bbox" %in% names(df)) stop("`x` has a column named bbox, which GeoParquet reserves for the bounds of each row.", call. = FALSE)
  each <- do.call(rbind, lapply(sf::st_geometry(x), function(g) as.numeric(sf::st_bbox(g))))
  bbox_type <- arrow::struct(xmin = arrow::float64(), ymin = arrow::float64(), xmax = arrow::float64(), ymax = arrow::float64())
  cols <- c(
    as.list(df),
    list(bbox = arrow::Array$create(data.frame(xmin = each[, 1], ymin = each[, 2], xmax = each[, 3], ymax = each[, 4]), type = bbox_type)),
    stats::setNames(list(arrow::Array$create(unclass(sf::st_as_binary(sf::st_geometry(x))), type = arrow::binary())), geom))
  tbl  <- do.call(arrow::Table$create, cols)
  geo  <- list(version = "1.1.0", primary_column = geom, columns = stats::setNames(list(list(
    encoding       = "WKB",
    geometry_types = as.list(unique(geometry_type_names(x))),
    bbox           = bb,
    covering       = BBOX_COVERING)), geom))
  tbl  <- tbl$ReplaceSchemaMetadata(c(tbl$metadata, list(geo = as.character(jsonlite::toJSON(geo, auto_unbox = TRUE, digits = NA)))))
  path_pq <- file.path(dir, paste0(name, ".parquet"))
  arrow::write_parquet(tbl, path_pq)

  # pmtiles ----
  path_pm <- NULL
  if (pmtiles) {
    path_pm <- file.path(dir, paste0(name, ".pmtiles"))
    write_pmtiles(x, path_pm, layer, tiler, min_zoom, max_zoom)
  }

  asset <- sdm_asset(path_pq, roles = "data", title = "Polygons (GeoParquet, EPSG:4326)", type = MEDIA_TYPES[["parquet"]])
  path  <- attr(asset, "sdm_path")
  asset <- c(asset, list(
    `proj:code`              = "EPSG:4326",
    `table:primary_geometry` = geom,
    `table:row_count`        = nrow(x),
    `table:columns`          = table_columns(path_pq)))
  attr(asset, "sdm_path") <- path
  list(
    parquet = list(path = path_pq, bytes = file.size(path_pq)),
    pmtiles = if (!is.null(path_pm)) list(path = path_pm, bytes = file.size(path_pm)),
    bbox    = bb,
    layer   = layer,
    tiler   = tiler,
    asset   = asset,
    link    = if (!is.null(path_pm)) sdm_link("pmtiles", path_pm, MEDIA_TYPES[["pmtiles"]], "Polygons as vector tiles, for display",
                                              `pmtiles:layers` = list(layer)))
}

# geoparquet names of the geometry types present
geometry_type_names <- function(x) {
  t   <- as.character(sf::st_geometry_type(x))
  map <- c(POINT = "Point", LINESTRING = "LineString", POLYGON = "Polygon", MULTIPOINT = "MultiPoint",
           MULTILINESTRING = "MultiLineString", MULTIPOLYGON = "MultiPolygon", GEOMETRYCOLLECTION = "GeometryCollection")
  unname(ifelse(t %in% names(map), map[t], t))
}

# which program can write pmtiles here: "tippecanoe", "freestiler", or a clear error
find_tiler <- function() {
  if (nzchar(Sys.which("tippecanoe"))) return("tippecanoe")
  if (requireNamespace("freestiler", quietly = TRUE)) return("freestiler")
  cli::cli_abort(c(
    "No tiler found to write PMTiles.",
    "i" = "Install {.strong tippecanoe} (2.17 or later) and put it on the PATH, e.g. {.code brew install tippecanoe}; see {.url https://github.com/felt/tippecanoe}.",
    "i" = "Or install the R package {.pkg freestiler}: {.code install.packages(\"freestiler\")}.",
    "i" = "Or call {.code sdm_polygons(..., pmtiles = FALSE)} to write GeoParquet only."),
    class = "sdm_missing_tool", call = NULL)
}

write_pmtiles <- function(x, path, layer, tiler, min_zoom = 0, max_zoom = NULL) {
  if (file.exists(path)) unlink(path)
  if (tiler == "freestiler") {
    # freestiler writes its scratch files to TMPDIR, which is not always writable: point it at
    # the session's temporary folder for the call
    old_tmp <- Sys.getenv("TMPDIR", unset = NA)
    Sys.setenv(TMPDIR = tempdir())
    on.exit(if (is.na(old_tmp)) Sys.unsetenv("TMPDIR") else Sys.setenv(TMPDIR = old_tmp), add = TRUE)
    args <- list(x, path, layer_name = layer, min_zoom = as.integer(min_zoom), overwrite = TRUE, quiet = TRUE)
    if (!is.null(max_zoom)) args$max_zoom <- as.integer(max_zoom)
    do.call(freestiler::freestile, args)
  } else {
    geojson <- tempfile(fileext = ".geojson")
    on.exit(unlink(geojson), add = TRUE)
    sf::st_write(x, geojson, driver = "GeoJSON", quiet = TRUE, delete_dsn = TRUE)
    args <- c("-o", shQuote(path), "-l", shQuote(layer), "--force", "--quiet",
              paste0("--minimum-zoom=", as.integer(min_zoom)),
              if (is.null(max_zoom)) "-zg" else paste0("--maximum-zoom=", as.integer(max_zoom)),
              "--drop-densest-as-needed", "--extend-zooms-if-still-dropping", shQuote(geojson))
    status <- system2(Sys.which("tippecanoe"), args, stdout = FALSE, stderr = FALSE)
    if (!identical(status, 0L)) stop("tippecanoe failed with status ", status, ".", call. = FALSE)
  }
  if (!file.exists(path)) stop("the tiler wrote no file at ", path, call. = FALSE)
  invisible(path)
}

# keyed table ----

#' Write values keyed to existing geometry as plain Parquet
#'
#' The representation of the extension for cells or places whose geometry already exists
#' elsewhere: an H3 cell, whose shape follows from its identifier, or a place in a gazetteer.
#' The table has no geometry column; `sdm:spatial_key` names the identifier column and says
#' where the geometry comes from.
#'
#' The extension has no field that names the column holding the value, so describe the columns
#' with `descriptions`, which are written to `table:columns`.
#'
#' @param df data frame with the identifier column and one or more value columns; an `sf`
#'   object is refused, because a keyed table has no geometry
#' @param key name of the identifier column
#' @param scheme identifier scheme: `"h3"`, `"s2"` (give `resolution`), `"places"`, `"grid"`
#'   (give `href`), or another (open vocabulary)
#' @param resolution resolution of the identifiers of a discrete global grid
#' @param href where the geometries live, when they cannot be computed from the identifier
#' @param path Parquet file to write
#' @param descriptions named character vector or list: a description for each column
#' @return list with `path`, `bytes`, `spatial_key` (the `sdm:spatial_key` object) and `asset`
#'   (the `data` asset with `sdm:spatial_key`, `table:columns`, `table:row_count`, size and
#'   checksum)
#' @examplesIf requireNamespace("arrow", quietly = TRUE)
#' df  <- data.frame(h3 = c("85283473fffffff", "85283477fffffff"), value = c(0.12, 0.31))
#' out <- sdm_keyed_table(df, key = "h3", scheme = "h3", resolution = 5,
#'   descriptions = c(h3 = "H3 cell index", value = "mean density (animals_km2)"))
#' str(out$spatial_key)
#' @export
#' @concept convert
sdm_keyed_table <- function(df, key, scheme, resolution = NULL, href = NULL,
                            path = tempfile(fileext = ".parquet"), descriptions = NULL) {
  need_pkg("arrow", "to write Parquet")
  stopifnot(is.data.frame(df), is_string(key), is_string(scheme), is_string(path))
  if (inherits(df, "sf") || any(vapply(df, inherits, logical(1), "sfc"))) {
    stop("a keyed table has no geometry column: drop it (sf::st_drop_geometry()), or use sdm_polygons().", call. = FALSE)
  }
  if (!key %in% names(df)) stop("`key` is not a column of `df`: ", key, call. = FALSE)
  if (anyNA(df[[key]])) stop("the key column `", key, "` has missing values.", call. = FALSE)
  if (anyDuplicated(names(df))) stop("`df` has duplicated column names.", call. = FALSE)
  spatial_key <- sdm_spatial_key(key, scheme, resolution, href)
  if (scheme %in% c("h3", "s2") && is.null(resolution)) {
    cli::cli_warn("Scheme {.val {scheme}} is a discrete global grid: give its {.arg resolution}.")
  }
  if (scheme %in% c("places", "grid") && is.null(href)) {
    cli::cli_warn("Scheme {.val {scheme}} needs an {.arg href} to where the geometries live.")
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(as.data.frame(df, stringsAsFactors = FALSE), path)
  asset <- sdm_asset(path, roles = "data", type = MEDIA_TYPES[["parquet"]], spatial_key = spatial_key)
  local <- attr(asset, "sdm_path")
  asset <- c(asset, list(`table:row_count` = nrow(df), `table:columns` = table_columns(path, descriptions)))
  attr(asset, "sdm_path") <- local
  list(path = path, bytes = file.size(path), spatial_key = spatial_key, asset = asset)
}
