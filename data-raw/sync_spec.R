# copy the schemas, conformance fixtures, examples and odmap crosswalk of the stac-sdm
# specification into inst/extdata/spec, keeping the paths they have in the spec repo so that
# conformance/manifest.json (whose schema paths are relative to the repo root) works unchanged.
#
# usage, from the package root:
#   Rscript data-raw/sync_spec.R [path/to/stac-sdm]
# the default is a sibling checkout (../stac-sdm) or the env var STACSDM_SPEC_DIR.
# tests/testthat/test-sync.R fails when the vendored copy differs from that checkout.

args     <- commandArgs(trailingOnly = TRUE)
spec_dir <- if (length(args)) args[1] else Sys.getenv("STACSDM_SPEC_DIR", unset = "../stac-sdm")
dst_dir  <- file.path("inst", "extdata", "spec")
stopifnot(
  "run from the package root"              = file.exists("DESCRIPTION"),
  "spec checkout not found (see usage)"    = dir.exists(spec_dir),
  "not a stac-sdm checkout (no manifest)"  = file.exists(file.path(spec_dir, "conformance", "manifest.json")))

# the files of the spec that the package bundles ----
spec_files <- function(root) {
  c(
    file.path("json-schema", c("schema.json", "diagnostics.json", file.path("v1.0.0", "schema.json"))),
    file.path("conformance", c("manifest.json", "README.md")),
    file.path("conformance", list.files(file.path(root, "conformance"), "\\.json$", recursive = TRUE)),
    file.path("examples", list.files(file.path(root, "examples"), "\\.json$", recursive = TRUE)),
    file.path("docs", "odmap-crosswalk.csv")) |>
    unique() |>
    sort()
}

files <- spec_files(spec_dir)
unlink(dst_dir, recursive = TRUE)
for (f in files) {
  dir.create(dirname(file.path(dst_dir, f)), recursive = TRUE, showWarnings = FALSE)
  ok <- file.copy(file.path(spec_dir, f), file.path(dst_dir, f), overwrite = TRUE)
  if (!ok) stop("could not copy ", f)
}

# where the copy came from (not part of the comparison in test-sync.R) ----
git <- function(...) tryCatch(
  system2("git", c("-C", spec_dir, ...), stdout = TRUE, stderr = FALSE),
  error = function(e) NA_character_, warning = function(w) NA_character_)
source_info <- list(
  repository = "https://github.com/oceanmetrics/stac-sdm",
  branch     = git("rev-parse", "--abbrev-ref", "HEAD")[1],
  commit     = git("rev-parse", "HEAD")[1],
  dirty      = length(git("status", "--porcelain")) > 0,
  files      = length(files))
jsonlite::write_json(source_info, file.path(dst_dir, "SOURCE.json"), auto_unbox = TRUE, pretty = TRUE)
message("synced ", length(files), " files from ", normalizePath(spec_dir), " (", source_info$commit, ")")
