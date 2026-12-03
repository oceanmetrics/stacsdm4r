# Validate a STAC document or a diagnostics bundle against the SDM extension

Works offline with the JSON Schemas bundled from the specification. The
schema is chosen from the identifier the document lists in
`stac_extensions`: that of 1.1.0 or that of 1.0.0 (see
[`sdm_extension()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_extension.md)).
An Item or Collection that names neither is invalid at
`/stac_extensions` and is not checked against another version, whether
it names an unknown version of the extension (for example an unreleased
one, or the address
`https://oceanmetrics.io/stac-sdm/v1.0.0/schema.json`, which is a
download location of the 1.0.0 schema and not an identifier) or none at
all. A JSON object that is not a STAC document is treated as a
diagnostics bundle, which is also checked for the rule JSON Schema
cannot express (the arrays of one curve have equal length).

## Usage

``` r
sdm_validate(
  x,
  level = c("valid", "conformant"),
  schema = "auto",
  advice = TRUE,
  base_url = NULL,
  checksum = TRUE,
  max_bytes = 100 * 1024^2,
  rashid = c("auto", "never")
)
```

## Arguments

- x:

  a document as a list (e.g. from
  [`sdm_item()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_item.md)
  or
  [`sdm_read()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_read.md)),
  a JSON string (text that starts with an opening brace or bracket, also
  of class `json`), a path or a URL; or a directory holding a static
  catalog, of which every STAC document is validated

- level:

  `"valid"` (default) or `"conformant"`

- schema:

  `"auto"` (default) or a key of the bundled schemas, to judge the
  document by that schema whatever it names: `"sdm-1.1.0"`,
  `"sdm-1.0.0"`, `"diagnostics-1.1.0"`

- advice:

  whether to compute advice

- base_url:

  for `level = "conformant"`: the URL that the folder of the document
  (or the directory `x`) is served from, so that assets with relative
  hrefs are also probed over HTTP

- checksum:

  for `level = "conformant"`: whether to verify `file:checksum`, which
  reads every asset (remote ones up to `max_bytes`)

- max_bytes:

  largest remote asset to download for its checksum

- rashid:

  for a directory at `level = "conformant"`: `"auto"` (default) also
  runs `rashid` (0.5.1 or later) when it is on the `PATH`, `"never"`
  skips it

## Value

a list of class `sdm_validation` with `ok` (the verdict at the level
asked for: `TRUE`, `FALSE`, or `NA` when the extension does not apply),
`applicable` (`FALSE` for the third verdict, else `TRUE`), `level` (the
level reached: `"invalid"`, `"valid"`, `"conformant"` or
`"not_applicable"`), `kind`, `schema`, `errors` and `advice` (data
frames with `pointer`, `message`, `rule`, `hint`; for a directory also
`file`)

## Details

Three verdicts. Besides valid and invalid there is *not applicable*: a
Catalog, and an Item or a Collection that neither names the extension in
`stac_extensions` nor carries a field with the `sdm:` prefix anywhere,
is not a document of the extension. It is returned with
`applicable = FALSE`, `ok = NA`, level `"not_applicable"` and no errors,
so that a catalog that mixes SDM documents with others can be validated
as a whole. Test `applicable` (or `isTRUE(ok)` / `isFALSE(ok)`) before
using `ok` in an `if`. Fields with the `sdm:` prefix *without* an
identifier are a different case: that document is invalid at
`/stac_extensions`. With an explicit `schema` every document is judged
by that schema.

A JSON string or a file is validated as the text it is: it is parsed for
the checks, never written again from R, so what is judged is what is
published. A list from R is judged in the form
[`sdm_to_json()`](https://oceanmetrics.io/stacsdm4r/reference/sdm_to_json.md)
writes, which makes arrays of the keys STAC defines as arrays.

Two levels:

- `"valid"`: the document passes the schema (and the reader checks).

- `"conformant"`: it is valid, and every asset is where the document
  says: a local file exists, a remote one answers an HTTP range request;
  a Cloud-Optimized GeoTIFF, a Parquet file or a PMTiles archive has the
  layout its media type promises; `file:checksum` and `file:size` match
  the bytes. A directory holding a static catalog is checked file by
  file.

When Portolan's `rashid` validator is on the `PATH`, a directory at
level `"conformant"` is also checked by it (`rashid check --json`;
version 0.5.1 or later, an older one is reported and not used).
`rashid`'s own severity decides: a finding it calls an error is an error
here, a warning or an info is advice, and the rule id (`PTL-...`), JSON
pointer and fix hint are kept. Its structural, extension and data passes
run, and with `base_url` its live pass against that server (range
requests, CORS, link targets). Findings of its metadata pass, which
enforces Portolan's own profile (`AGENTS.md`, titles, thumbnails,
providers), are left out: only the rule families GEN, STR, EXT, DAT, ZAR
and LIV are kept.

Advice never changes the verdict. It lists recommended things that are
missing: diagnostics (response curves, variable importance, an
evaluation curve), the partition of each metric, checksums, a
reporting-standard record (ODMAP or RMMS) and how much of an ODMAP
protocol the document could fill.

## Examples

``` r
res <- sdm_validate(sdm_example("item-gam-diagnostics.json"))
res$ok
#> [1] TRUE
res$advice[, c("rule", "message")]
#>              rule
#> 1  odmap-coverage
#> 2 version-missing
#>                                                                                                                                                                  message
#> 1 fills 18 of the 21 ODMAP elements the extension maps directly; not found: Authorship: Study link; Software: Software; Performance statistics: Performance on test data
#> 2                                                                                                      no version: a harvested copy cannot be told from a newer original

bad <- sdm_read(sdm_example("item-am-static.json"))
bad$properties[["sdm:response_type"]] <- "vibes"
sdm_validate(bad)$errors
#>                         pointer
#> 1 /properties/sdm:response_type
#>                                                                                                       message
#> 1 must be one of: occurrence, range, suitability, probability, density, biomass, mixed, richness, uncertainty
#>          rule hint
#> 1 schema:enum <NA>
```
