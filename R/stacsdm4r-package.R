#' stacsdm4r: species distribution models as STAC
#'
#' Tools for the SDM extension of STAC (prefix `sdm:`), in five layers. The package is
#' experimental: its functions and arguments may change between versions.
#'
#' - **describe**: build the `sdm:` block from plain arguments ([sdm_props()], [sdm_taxon()],
#'   [sdm_predictor()], [sdm_evaluation()], [sdm_aggregation()], [sdm_area()], [sdm_review()])
#'   or from model metadata ([sdm_from_rmm()]); diagnostics from fitted models
#'   ([sdm_diagnostics_from()]).
#' - **convert**: a raster to a Cloud-Optimized GeoTIFF ([sdm_cog()]), polygons to GeoParquet and
#'   PMTiles ([sdm_polygons()]), values keyed to existing geometry to plain Parquet
#'   ([sdm_keyed_table()]).
#' - **assemble**: STAC Items, Collections and Catalogs with the structural extensions filled
#'   from the files ([sdm_item()], [sdm_item_from_raster()], [sdm_collection()], [sdm_catalog()],
#'   [sdm_write_catalog()]), a one-file item index ([sdm_item_index()]), and an area or an
#'   expert review added to an Item that exists ([sdm_add_area()], [sdm_add_review()]).
#' - **validate**: offline, against the bundled JSON Schemas of versions 1.0.0 and 1.1.0
#'   ([sdm_validate()]), with advice on recommended diagnostics and on ODMAP reporting
#'   ([sdm_odmap_check()], [sdm_odmap_draft()]).
#' - **publish**: to a folder, a STAC API or the hosted Ocean Metrics publish API
#'   ([sdm_publish()]).
#'
#' The schemas, the conformance fixtures and the ODMAP crosswalk are copied from the
#' specification repository by `data-raw/sync_spec.R`.
#'
#' @importFrom cli cli_abort cli_alert_danger cli_alert_info cli_alert_success cli_bullets cli_inform
#' @importFrom cli cli_text cli_warn
#' @importFrom curl form_file
#' @importFrom digest digest
#' @importFrom httr2 req_auth_bearer_token req_body_json req_body_multipart req_body_raw req_error
#' @importFrom httr2 req_headers req_method req_perform req_retry req_timeout req_user_agent request
#' @importFrom httr2 resp_body_json resp_body_raw resp_body_string resp_header resp_status
#' @importFrom jsonlite fromJSON toJSON write_json
#' @importFrom jsonvalidate json_validator
#' @importFrom methods slot
#' @importFrom tools file_path_sans_ext
#' @importFrom stats median na.omit predict sd setNames
#' @importFrom utils packageVersion read.csv write.csv
#' @keywords internal
"_PACKAGE"
