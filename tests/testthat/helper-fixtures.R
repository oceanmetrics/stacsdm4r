# small synthetic fixtures shared by the tests ----

options(stacsdm4r.backoff = 0, stacsdm4r.remote_gdal = FALSE)

fx_props <- function(...) {
  sdm_props("probability", "gam", "Example Marine Institute", "static", taxon = "Gadus morhua", ...)
}

fx_item <- function(id = "example-gadus_morhua", bbox = c(-71, 40, -65, 45), props = fx_props(),
                    assets = list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
                    datetime = "2019-01-01", ...) {
  sdm_item(id, props, assets, bbox = bbox, datetime = datetime, ...)
}

# a temporary folder that is removed with the test
fx_dir <- function(env = parent.frame()) {
  d <- tempfile("stacsdm4r_")
  dir.create(d)
  withr::defer(unlink(d, recursive = TRUE), envir = env)
  normalizePath(d)
}

fx_raster <- function(nrows = 40, ncols = 60, crs = "EPSG:4326") {
  set.seed(1)
  terra::rast(nrows = nrows, ncols = ncols, xmin = -71, xmax = -65, ymin = 40, ymax = 45, crs = crs,
              vals = stats::runif(nrows * ncols))
}

# a static catalog with one local cog, written to `dir`
fx_catalog <- function(dir) {
  cog  <- sdm_cog(fx_raster(), file.path(dir, "src", "gadus_morhua.tif"), web_mercator = FALSE)
  item <- sdm_item_from_raster(cog, fx_props(), id = "example-gadus_morhua", datetime = "2019-01-01", version = "1")
  coll <- sdm_collection("example", "Example surfaces", list(item))
  sdm_write_catalog(file.path(dir, "catalog"), coll, list(item))
  file.path(dir, "catalog")
}

# the bearer header is redacted in the request object; reveal it for assertions
auth_header <- function(req) {
  httr2::req_get_headers(req, redacted = "reveal")$Authorization
}
