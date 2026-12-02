# hosted api: configuration ----

# base url of the hosted publish api
PUBLISH_API <- "https://publish.oceanmetrics.io/v1"

# quota of the free tier, used when the api does not report one
FREE_QUOTA_BYTES <- 10 * 1024^2

# what the hosted api stores, by the media type an asset declares (parameters ignored); anything
# else (.rds, text/html, application/octet-stream, ...) is refused by the server with 422
HOSTED_TYPES <- c(
  "image/tiff", "application/vnd.apache.parquet", "application/x-parquet", "application/parquet",
  "application/vnd.pmtiles", "image/png", "application/pdf", "image/svg+xml", "application/json",
  "application/geo+json", "text/csv")

# kinds the server reads whole, and the most it reads of one; the largest item and collection
# documents it accepts
HOSTED_TEXT_TYPES     <- c("image/svg+xml", "application/json", "application/geo+json", "text/csv")
HOSTED_TEXT_MAX_BYTES <- 8 * 1024^2
HOSTED_ITEM_MAX_BYTES <- 1024^2
HOSTED_COLLECTION_MAX_BYTES <- 256 * 1024
HOSTED_MAX_ASSETS     <- 50
# what the stored item is larger by than the one that is sent: the server gives every stored
# asset its absolute url, file:size and file:checksum, and the item its links and review
# fields (0.7 to 1.3 kB an item in the server's end-to-end run). added to the estimate of each
# item before the quota is checked; the server's own `bytes` is the figure that counts.
HOSTED_ITEM_ALLOWANCE_BYTES <- 2048

# the path segments of the hosted api, by the server's own rules: <user> and <collection> are
# lower-case slugs without `--`, <item> is the item id, and none is `v<digits>` alone (a folder
# of that name is cached for a year, so its files could not be replaced or taken down)
check_hosted_names <- function(user = NULL, collection = NULL, item = NULL) {
  problems <- character()
  slug <- function(x, what) {
    if (is.null(x)) return()
    ok <- is_string(x) && grepl("^[a-z0-9]([a-z0-9_.-]{0,62}[a-z0-9])?$", x) && !grepl("..", x, fixed = TRUE) && !grepl("--", x, fixed = TRUE)
    if (!ok) problems <<- c(problems, sprintf("%s '%s': use lower-case letters, digits and _ . - (at most 64, starting and ending with a letter or digit, no `--` and no `..`)", what, x))
  }
  slug(user, "user")
  slug(collection, "collection")
  if (!is.null(item)) {
    ok <- is_string(item) && grepl("^[A-Za-z0-9][A-Za-z0-9_.-]{0,159}$", item) && !grepl("..", item, fixed = TRUE)
    if (!ok) problems <- c(problems, sprintf("item '%s': use letters, digits and _ . - (at most 160, starting with a letter or digit, no `..`)", item))
  }
  for (what in c("user", "collection", "item")) {
    x <- get(what)
    if (is_string(x) && grepl("^v[0-9]+$", x, ignore.case = TRUE)) {
      problems <- c(problems, sprintf("%s '%s': a name that is only `v` and digits is reserved for versioned folders; add to it (v2-gam, cod-v2)", what, x))
    }
  }
  if (length(problems)) {
    cli::cli_abort(c("The hosted API does not accept these names:", stats::setNames(problems, rep("x", length(problems))),
                     "i" = "Rename before publishing: sdm_slug() makes a safe name."),
                   class = "sdm_bad_name", call = NULL)
  }
  invisible(TRUE)
}

# the assets of an item that would be uploaded, checked against what the server stores
check_hosted_assets <- function(it, files) {
  problems <- character()
  keys <- names(it$doc$assets)
  if (length(keys) > HOSTED_MAX_ASSETS) problems <- c(problems, sprintf("%d assets: at most %d an Item", length(keys), HOSTED_MAX_ASSETS))
  bad_key <- keys[!grepl("^[A-Za-z0-9][A-Za-z0-9_.:-]{0,63}$", keys)]
  if (length(bad_key)) problems <- c(problems, sprintf("asset key '%s': use letters, digits and _ . : - (at most 64)", bad_key))
  for (k in names(files)) {
    type <- it$doc$assets[[k]]$type
    base <- if (is_string(type)) tolower(trimws(strsplit(type, ";", fixed = TRUE)[[1]][1])) else NA_character_
    if (is.na(base) || !base %in% HOSTED_TYPES) {
      problems <- c(problems, sprintf("asset '%s' (%s, type %s): not a kind of file the hosted API stores", k, basename(files[[k]]),
                                      if (is.na(base)) "missing" else base))
    } else if (base %in% HOSTED_TEXT_TYPES && file.size(files[[k]]) > HOSTED_TEXT_MAX_BYTES) {
      problems <- c(problems, sprintf("asset '%s' (%s): a %s file may hold %s at most", k, basename(files[[k]]), base, fmt_bytes(HOSTED_TEXT_MAX_BYTES)))
    }
  }
  if (file.size(it$path) > HOSTED_ITEM_MAX_BYTES) problems <- c(problems, sprintf("the Item document is larger than %s", fmt_bytes(HOSTED_ITEM_MAX_BYTES)))
  if (length(problems)) {
    cli::cli_abort(c(
      "Item {.val {it$id}} cannot be published to the hosted API:", stats::setNames(problems, rep("x", length(problems))),
      "i" = "It stores COG/TIFF, Parquet, PMTiles, PNG, SVG, PDF, JSON and CSV. Keep any other file elsewhere and give the asset its {.code https://} href: such an asset is not uploaded and costs no quota.",
      "i" = "Nothing was uploaded."),
      class = "sdm_asset_not_hosted", call = NULL)
  }
  invisible(TRUE)
}

# api base url: the argument, then the env var STACSDM_API, then the default
resolve_api <- function(api = NULL) {
  if (is.null(api) || !nzchar(api)) api <- Sys.getenv("STACSDM_API", unset = PUBLISH_API)
  if (!nzchar(api)) api <- PUBLISH_API
  sub("/+$", "", api)
}

# bearer token: the argument, then the env var STACSDM_TOKEN. it lives only in memory: it is
# never written to disk, never printed and never put in a condition message.
resolve_token <- function(token = NULL, required = TRUE) {
  if (is.null(token) || !nzchar(trimws(token))) token <- Sys.getenv("STACSDM_TOKEN", unset = "")
  token <- trimws(token)
  if (required && !nzchar(token)) {
    cli::cli_abort(c(
      "No publish token.",
      "i" = "Pass {.arg token}, or set the environment variable {.envvar STACSDM_TOKEN}."),
      class = c("sdm_api_missing_token", "sdm_api_error"), call = NULL)
  }
  token
}

# one request builder: user agent, bearer token (redacted by httr2 when printed), retries on
# transient statuses, and no automatic error so that the json error body can be read
api_request <- function(url, token = "", retries = 3) {
  req <- httr2::request(url) |>
    httr2::req_user_agent(user_agent()) |>
    httr2::req_retry(
      max_tries    = retries,
      backoff      = function(i) getOption("stacsdm4r.backoff", 2^i),
      is_transient = function(resp) httr2::resp_status(resp) %in% c(408, 429, 500, 502, 503, 504)) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (nzchar(token)) req <- httr2::req_auth_bearer_token(req, token)
  req
}

# perform a request; a transport failure becomes an sdm_api_error without the request in it
api_perform <- function(req, what) {
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  if (inherits(resp, "error")) {
    cli::cli_abort("{what}: the server could not be reached ({class(resp)[1]}).",
                   class = c("sdm_api_unreachable", "sdm_api_error"), call = NULL)
  }
  resp
}

# the server takes one publish or removal per account at a time: a second one is answered 409
# `publish_in_progress`. such a request is sent again after a wait, `tries` times in all; the
# wait is the server's Retry-After when it gives one, else the backoff of the other retries.
# the last response is returned whatever it is, for api_check() to judge.
api_perform_busy <- function(req, what, tries = 3) {
  stopifnot(is.numeric(tries), length(tries) == 1, !is.na(tries), tries >= 1)
  for (i in seq_len(tries)) {
    resp <- api_perform(req, what)
    if (!is_busy(resp) || i == tries) break
    wait <- retry_after(resp) %||% getOption("stacsdm4r.backoff", 2^i)
    cli::cli_alert_info("{what}: another publish of this account is in progress; trying again in {round(wait, 1)} s ({i} of {tries} tries used).")
    api_wait(wait)
  }
  resp
}

is_busy <- function(resp) {
  httr2::resp_status(resp) == 409 && identical(api_body(resp)$error, "publish_in_progress")
}

# seconds a Retry-After header asks for (a number of seconds or an http date), at most
# RETRY_AFTER_MAX; NULL when there is none or it cannot be read
RETRY_AFTER_MAX <- 120
retry_after <- function(resp) {
  value <- httr2::resp_header(resp, "Retry-After")
  if (is.null(value) || !nzchar(value)) return(NULL)
  secs <- suppressWarnings(as.numeric(value))
  if (is.na(secs)) {
    when <- suppressWarnings(as.POSIXct(strptime(value, "%a, %d %b %Y %H:%M:%S", tz = "GMT")))
    secs <- if (is.na(when)) NA_real_ else as.numeric(difftime(when, Sys.time(), units = "secs"))
  }
  if (is.na(secs)) NULL else min(max(secs, 0), RETRY_AFTER_MAX)
}

# wait between tries (a function of its own so that a test can see the waits)
api_wait <- function(seconds) Sys.sleep(seconds)

api_body <- function(resp) {
  tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) list())
}

# the problems of a 422 `invalid_item` as a data frame (pointer, message): from `details[]`
# (objects) when present, else by splitting the lines of `errors[]`, "<json pointer>: <message>"
api_findings <- function(body) {
  rows <- list()
  if (is.list(body$details) && length(body$details)) {
    rows <- lapply(body$details, function(d) {
      if (is.list(d)) list(d$pointer %||% "", d$message %||% "") else list("", as.character(d))
    })
  } else if (length(body$errors)) {
    rows <- lapply(body$errors, function(e) {
      if (is.list(e)) return(list(e$pointer %||% "", e$message %||% ""))
      e  <- as.character(e)
      at <- regexpr(": ", e, fixed = TRUE)
      if (at > 0 && (at == 1 || startsWith(e, "/"))) list(substr(e, 1, at - 1), substring(e, at + 2)) else list("", e)
    })
  }
  data.frame(pointer = vapply(rows, function(r) as.character(r[[1]]), character(1)),
             message = vapply(rows, function(r) as.character(r[[2]]), character(1)), stringsAsFactors = FALSE)
}

# stop on an error status with the api's own `{error, message, ...}` body in the condition:
# class sdm_api_<error code>, and the fields status, error, response (the parsed body) and, for
# invalid_item, errors (data frame pointer, message). unknown fields of the body are ignored.
api_check <- function(resp, what, tries = NULL) {
  status <- httr2::resp_status(resp)
  if (status < 300) return(invisible(resp))
  body <- api_body(resp)
  code <- if (is_string(body$error)) body$error else paste0("http_", status)
  mb   <- function(b) if (is.null(b)) "?" else fmt_bytes(as.numeric(b))
  findings <- if (identical(code, "invalid_item")) api_findings(body)
  detail <- switch(code,
    quota_exceeded = c(
      "x" = sprintf("Quota exceeded: %s used of %s.", mb(body$used_bytes), mb(body$quota_bytes)),
      if (is_string(body$upgrade_url)) c("i" = sprintf("More room: %s", body$upgrade_url))),
    too_large      = c("x" = sprintf("The upload is larger than the server accepts for one Item%s.",
                                     if (!is.null(body$max_item_bytes)) paste0(" (", mb(body$max_item_bytes), ")") else "")),
    # the server's message is the headline; each problem is listed once, pointer first
    invalid_item   = c(
      if (!is_string(body$message)) c("x" = "The server rejected the Item as invalid."),
      stats::setNames(trimws(paste0(findings$pointer, ifelse(nzchar(findings$pointer), ": ", ""), findings$message)), rep("*", nrow(findings)))),
    publish_in_progress = c(
      "x" = sprintf("Another publish or removal of this account was still in progress%s.",
                    if (is.null(tries)) "" else sprintf(" after %d %s", as.integer(tries), if (tries == 1) "try" else "tries")),
      "i" = "The server takes one at a time for an account: wait for the other to finish and call again, or raise `tries`."),
    missing_token  = ,
    invalid_token  = c("x" = "The token was not accepted.", "i" = "Check the environment variable STACSDM_TOKEN."),
    character())
  # a headline that says the problems are "listed in errors" is followed by that list here
  headline <- if (is_string(body$message)) sub(",? listed in errors\\.?$", "", body$message)
  if (identical(code, "invalid_item") && !is.null(headline) && nrow(findings)) {
    # an older server put the problems into the message as well: keep the first line only
    headline <- strsplit(headline, "\n", fixed = TRUE)[[1]][1]
  }
  cli::cli_abort(
    c("{what}: HTTP {status} ({code}){if (!is.null(headline)) paste0(': ', headline) else ''}", detail),
    class = c(paste0("sdm_api_", code), "sdm_api_error"), status = status, error = code, response = body,
    errors = findings, call = NULL)
}

# hosted api: calls ----

#' The account behind a publish token
#'
#' `GET /me` of the hosted Ocean Metrics publish API.
#'
#' @param token bearer token; default the environment variable `STACSDM_TOKEN`. The token is
#'   never written to disk or printed.
#' @param api base URL of the API; default the environment variable `STACSDM_API`, then
#'   `https://publish.oceanmetrics.io/v1`
#' @return list with `user`, `name`, `tier`, `quota_bytes`, `used_bytes` (the stored Items and
#'   their files, Item documents included), `items`, `max_item_bytes` (the most one Item may
#'   hold, document and files together), `unlimited` (when `TRUE` the account has no quota and
#'   `quota_bytes` is only a very large number), and any further fields the server adds
#' @examples
#' \dontrun{
#' me <- sdm_me()
#' me$quota_bytes - me$used_bytes
#' }
#' @export
#' @concept publish
sdm_me <- function(token = NULL, api = NULL) {
  token <- resolve_token(token)
  resp  <- api_perform(api_request(paste0(resolve_api(api), "/me"), token), "Token check")
  api_check(resp, "Token check")
  api_body(resp)
}

#' Check an upload against the quota
#'
#' The check [sdm_publish()] makes before it uploads anything to the hosted API, so that an
#' upload that cannot fit is refused at once and with a clear message.
#'
#' @param bytes size of the upload in bytes: for each Item its document and the files it brings
#'   (the server counts both; an asset that stays at its own `https://` address counts nothing)
#' @param used bytes already stored for the account (`used_bytes` of [sdm_me()])
#' @param quota quota of the account in bytes (`quota_bytes` of [sdm_me()]); the free tier has
#'   10 MiB. `Inf` for an account without a quota (`unlimited` of [sdm_me()]).
#' @param max_item largest single Item the server accepts (`max_item_bytes`), with
#'   `largest_item` the largest one about to be sent
#' @param largest_item see `max_item`
#' @return list with `ok`, `bytes`, `used`, `quota`, `remaining` (after the upload) and `message`
#' @examples
#' sdm_check_quota(4 * 1024^2, used = 3 * 1024^2)$message
#' sdm_check_quota(8 * 1024^2, used = 3 * 1024^2)$ok
#' @export
#' @concept publish
sdm_check_quota <- function(bytes, used = 0, quota = FREE_QUOTA_BYTES, max_item = NULL, largest_item = bytes) {
  stopifnot(is.numeric(bytes), length(bytes) == 1, bytes >= 0, is.numeric(used), length(used) == 1, used >= 0,
            is.numeric(quota), length(quota) == 1, quota >= 0)
  remaining <- quota - used - bytes
  ok        <- remaining >= 0
  msg <- if (is.infinite(quota)) {
    sprintf("Upload of %s: the account has no quota (%s used).", fmt_bytes(bytes), fmt_bytes(used))
  } else if (ok) {
    sprintf("Upload of %s fits the quota (%s used of %s; %s left after).",
            fmt_bytes(bytes), fmt_bytes(used), fmt_bytes(quota), fmt_bytes(remaining))
  } else {
    sprintf("Upload of %s exceeds the quota (%s used of %s; over by %s).",
            fmt_bytes(bytes), fmt_bytes(used), fmt_bytes(quota), fmt_bytes(-remaining))
  }
  if (ok && !is.null(max_item) && largest_item > max_item) {
    ok  <- FALSE
    msg <- sprintf("An Item of %s is larger than the %s the server accepts for one Item.",
                   fmt_bytes(largest_item), fmt_bytes(max_item))
  }
  list(ok = ok, bytes = bytes, used = used, quota = quota, remaining = remaining, message = msg)
}

#' The plans of the hosted API
#'
#' `GET /plans` of the hosted API: the plans and the room each gives. Needs no token.
#'
#' @inheritParams sdm_me
#' @return list with `billing`, `upgrade_url` and `plans`, a data frame with `plan`,
#'   `quota_bytes` (`Inf` for an unlimited plan), `unlimited` and `for_sale`
#' @examples
#' \dontrun{
#' sdm_plans()$plans
#' }
#' @export
#' @concept publish
sdm_plans <- function(api = NULL) {
  resp <- api_perform(api_request(paste0(resolve_api(api), "/plans")), "Plans")
  api_check(resp, "Plans")
  body  <- api_body(resp)
  plans <- body$plans %||% list()
  unlimited <- vapply(plans, function(p) isTRUE(p$unlimited), logical(1))
  body$plans <- data.frame(
    plan        = vapply(plans, function(p) as.character(p$plan %||% NA), character(1)),
    quota_bytes = ifelse(unlimited, Inf, vapply(plans, function(p) as.numeric(p$quota_bytes %||% NA), numeric(1))),
    unlimited   = unlimited,
    for_sale    = vapply(plans, function(p) isTRUE(p$for_sale), logical(1)),
    stringsAsFactors = FALSE)
  body
}

#' Replace the publish token
#'
#' `POST /token/rotate` of the hosted API: the server issues a new token **once** and the old
#' one stops working. The new token is returned invisibly and is not printed; keep it at once
#' (for example in `.Renviron` or a keyring), because it cannot be read again.
#'
#' @inheritParams sdm_me
#' @param set_env whether to put the new token in the environment variable `STACSDM_TOKEN` of
#'   this session (in memory only), so the session keeps working
#' @return the new token, invisibly
#' @examples
#' \dontrun{
#' new_token <- sdm_token_rotate()
#' }
#' @export
#' @concept publish
sdm_token_rotate <- function(token = NULL, api = NULL, set_env = TRUE) {
  stopifnot(is.logical(set_env), length(set_env) == 1)
  token <- resolve_token(token)
  resp  <- api_perform(api_request(paste0(resolve_api(api), "/token/rotate"), token, retries = 1) |> httr2::req_method("POST"), "Token rotation")
  api_check(resp, "Token rotation")
  new <- api_body(resp)$token
  if (!is_string(new)) cli::cli_abort("Token rotation: the server returned no token.", class = "sdm_api_error", call = NULL)
  if (set_env) Sys.setenv(STACSDM_TOKEN = new)
  cli::cli_alert_info("The token was replaced and the old one no longer works. The new one is returned invisibly{if (set_env) ' and set as STACSDM_TOKEN for this session'}: store it now.")
  invisible(new)
}

#' Submit a published Item for review
#'
#' `POST /review/<user>/<collection>/<item>` of the hosted API.
#'
#' @param user,collection,item the account, Collection id and Item id. The server takes
#'   `user` and `collection` as lower-case slugs (letters, digits, `_ . -`, no `--`) and none of
#'   the three may be `v` and digits alone; other names are refused before anything is sent.
#' @param note optional note to the reviewer
#' @inheritParams sdm_me
#' @return the response body as a list, invisibly
#' @examples
#' \dontrun{
#' sdm_submit_review("example", "ranges", "example-gadus_morhua", note = "First version.")
#' }
#' @export
#' @concept publish
sdm_submit_review <- function(user, collection, item, note = NULL, token = NULL, api = NULL) {
  stopifnot(is_string(user), is_string(collection), is_string(item))
  check_hosted_names(user, collection, item)
  token <- resolve_token(token)
  url   <- sprintf("%s/review/%s/%s/%s", resolve_api(api), user, collection, item)
  req   <- api_request(url, token) |>
    httr2::req_method("POST") |>
    httr2::req_body_json(compact(list(note = note)), auto_unbox = TRUE)
  resp  <- api_perform(req, "Review submission")
  api_check(resp, "Review submission")
  invisible(api_body(resp))
}

#' Remove a published Item
#'
#' `DELETE /collections/<user>/<collection>/items/<item>` of the hosted API.
#'
#' @inheritParams sdm_submit_review
#' @inheritParams sdm_publish
#' @return the response body as a list, invisibly
#' @examples
#' \dontrun{
#' sdm_unpublish("example", "ranges", "example-gadus_morhua")
#' }
#' @export
#' @concept publish
sdm_unpublish <- function(user, collection, item, token = NULL, api = NULL, tries = 3) {
  stopifnot(is_string(user), is_string(collection), is_string(item), is_count(tries))
  check_hosted_names(user, collection, item)
  token <- resolve_token(token)
  url   <- sprintf("%s/collections/%s/%s/items/%s", resolve_api(api), user, collection, item)
  resp  <- api_perform_busy(api_request(url, token) |> httr2::req_method("DELETE"), "Removal", tries)
  api_check(resp, "Removal", tries)
  invisible(api_body(resp))
}

#' Ask the community harvester to read a node now
#'
#' `POST /harvest/<node>` of the hosted API. The harvester polls every registered node on its
#' own schedule; this asks for a read right after a publication.
#'
#' @param node id of the node in the registry
#' @inheritParams sdm_me
#' @return `TRUE` invisibly when the request was accepted
#' @examples
#' \dontrun{
#' sdm_ping_harvester("example-node")
#' }
#' @export
#' @concept publish
sdm_ping_harvester <- function(node, token = NULL, api = NULL) {
  stopifnot(is_string(node), grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", node))
  url  <- sprintf("%s/harvest/%s", resolve_api(api), node)
  resp <- api_perform(api_request(url, resolve_token(token, required = FALSE)) |> httr2::req_method("POST"), "Harvest request")
  api_check(resp, "Harvest request")
  invisible(TRUE)
}

# what is in a static catalog folder ----

# collections of a static catalog and their items: list(id, path, doc, items = list(list(id, path, doc)))
catalog_tree <- function(dir, collection = NULL) {
  files <- stac_files(dir)
  docs  <- lapply(files, function(f) jsonlite::fromJSON(f, simplifyVector = FALSE))
  type  <- vapply(docs, function(d) d$type, character(1))
  colls <- lapply(which(type == "Collection"), function(i) list(id = docs[[i]]$id, path = files[i], doc = docs[[i]]))
  if (!is.null(collection)) {
    colls <- Filter(function(cl) cl$id %in% collection, colls)
    if (!length(colls)) cli::cli_abort("No Collection {.val {collection}} under {.path {dir}}.", call = NULL)
  }
  items <- lapply(which(type == "Feature"), function(i) list(id = docs[[i]]$id, path = files[i], doc = docs[[i]], collection = docs[[i]]$collection))
  lapply(colls, function(cl) {
    under    <- vapply(items, function(it) startsWith(it$path, paste0(dirname(cl$path), "/")), logical(1))
    cl$items <- items[under & vapply(items, function(it) is.null(it$collection) || identical(it$collection, cl$id), logical(1))]
    cl
  })
}

# local files behind the assets of an item: named by asset key; relative hrefs are resolved
# against the item file, remote hrefs are left out
item_files <- function(it) {
  out <- character()
  for (k in names(it$doc$assets)) {
    href <- it$doc$assets[[k]]$href
    if (!is_string(href) || grepl("^[A-Za-z][A-Za-z0-9+.-]*://", href)) next
    path <- resolve_href(href, it$path)
    if (!file.exists(path)) stop(sprintf("asset '%s' of Item '%s': file not found: %s", k, it$id, href), call. = FALSE)
    out[[k]] <- path
  }
  out
}

# the files of an item to send and to count: each file once. assets that share an href are
# one file (a table listed once per value column), kept under the first of their keys in
# document order; the server stores it once and gives every sharing asset its address.
item_uploads <- function(it, files = item_files(it)) {
  hrefs <- vapply(names(files), function(k) it$doc$assets[[k]]$href, character(1))
  files[!duplicated(hrefs)]
}

# publish ----

#' Publish a static catalog
#'
#' One function for three kinds of target:
#'
#' - **a folder** (`target` is a path, or an `s3://` address): the catalog is copied there as
#'   static files. With `base_url` (the address the folder is served from) every document gets
#'   an absolute `self` link and its asset hrefs are made absolute, so a harvested copy still
#'   finds the files; the item index is rewritten to match. An `s3://` target is staged in a
#'   temporary folder and synchronised with the `aws` program.
#' - **a STAC API** (`target` is its `https://` address): Collections and Items are created or
#'   updated through the transaction extension. An API stores metadata, not files: publish the
#'   files to a folder first and give its address as `base_url`.
#' - **the hosted Ocean Metrics publish API** (`target = "hosted"`): each Item is sent in one
#'   request with the descriptive fields of its Collection and its asset files. Before anything
#'   is uploaded the names, the kinds of file and the quota of the account are checked: the
#'   server stores COG/TIFF, Parquet, PMTiles, PNG, SVG, PDF, JSON and CSV (not `.rds` or other
#'   files), counts the Item document and its files against the quota, and takes Collection ids
#'   that are lower-case slugs. An asset with an `https://` href stays where it is: it is not
#'   uploaded and costs no quota.
#'
#' Whatever the target, the catalog is validated first and nothing is sent when it has errors.
#'
#' @param dir folder holding the static catalog, as [sdm_write_catalog()] writes it
#' @param target `"hosted"`, the address of a STAC API, a folder, or an `s3://` address
#' @param base_url address the files are (or will be) served from
#' @param collection ids of the Collections to publish; default all
#' @param token bearer token. For `"hosted"` the default is the environment variable
#'   `STACSDM_TOKEN`; for a STAC API a token is only sent when given here. Never printed.
#' @param api base URL of the hosted API; see [sdm_me()]
#' @param review for `"hosted"`: also submit every Item for review ([sdm_submit_review()]);
#'   `note` goes with it
#' @param note see `review`
#' @param harvest for `"hosted"`: id of a registered node to ping afterwards
#'   ([sdm_ping_harvester()])
#' @param validate whether to validate the catalog first
#' @param dry_run do everything except writing to the target: returns what would be sent. For
#'   `"hosted"` the sizes are then the client's estimate: each Item document and its files (a
#'   shared file once). The server stores a little more than is sent, because it adds the
#'   address, size and checksum of every stored file and the links of the Item, so the quota
#'   check before an upload adds 2 KiB an Item to the estimate. The server's figures are
#'   authoritative: after a publish, `items$bytes` and `quota` (`bytes`, `used`, `quota`) are
#'   those of its answers, and `quota$estimate` is `FALSE`.
#' @param tries for `"hosted"`: how many times a request is sent while another publish or removal
#'   of the same account is in progress. The server takes one at a time for an account and
#'   answers the others HTTP 409 `publish_in_progress`; the request is sent again after the
#'   wait the server names (`Retry-After`), or a growing one, and after `tries` attempts the
#'   call stops with an error of class `sdm_api_publish_in_progress`. Default 3.
#' @return list of class `sdm_published` with `target`, `kind` (`"static"`, `"api"` or
#'   `"hosted"`), `items` (data frame with `collection`, `id`, `bytes`, `href`; for `"hosted"`
#'   `bytes` is the size the server stored, as its answer gives it, and in a dry run the
#'   client's estimate), and for
#'   `"hosted"` the `user`, the `responses` of the server (a list named by Item id), with
#'   `review = TRUE` the answers to the review submissions in `review` (named the same way), and
#'   the `quota` check. When the quota check fails nothing is sent and the error, of class
#'   `sdm_quota_exceeded`, carries the check in `quota` and, when the server names one, the
#'   address for more room in `upgrade_url`.
#' @examples
#' item <- sdm_item("example-gadus_morhua",
#'   sdm_props("probability", "gam", "Example Marine Institute", taxon = "Gadus morhua"),
#'   list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif")),
#'   bbox = c(-71, 40, -65, 45), datetime = "2019-01-01")
#' src <- file.path(tempdir(), "catalog-src")
#' sdm_write_catalog(src, sdm_collection("example", "Example surfaces", list(item)), list(item),
#'   index = FALSE)
#' out <- sdm_publish(src, file.path(tempdir(), "catalog-www"), base_url = "https://example.org/stac")
#' out$items
#' @export
#' @concept publish
sdm_publish <- function(dir, target = "hosted", base_url = NULL, collection = NULL, token = NULL,
                        api = NULL, review = FALSE, note = NULL, harvest = NULL, validate = TRUE,
                        dry_run = FALSE, tries = 3) {
  stopifnot(is_string(dir), dir.exists(dir), is_string(target), is.null(base_url) || is_url(base_url),
            is.logical(review), length(review) == 1, is.logical(dry_run), length(dry_run) == 1,
            is_count(tries))
  if (validate) {
    v <- sdm_validate(dir, advice = FALSE)
    if (isFALSE(v$ok)) {
      cli::cli_abort(c(
        "The catalog is not valid; nothing was published.",
        stats::setNames(paste0(v$errors$file, " ", v$errors$pointer, ": ", v$errors$message), rep("x", nrow(v$errors)))),
        class = "sdm_invalid", call = NULL)
    }
  }
  if (identical(target, "hosted")) {
    publish_hosted(dir, collection, token, api, review, note, harvest, dry_run, tries)
  } else if (is_url(target)) {
    publish_api(dir, target, base_url, collection, token, dry_run)
  } else {
    publish_static(dir, target, base_url, dry_run)
  }
}

#' @export
print.sdm_published <- function(x, ...) {
  cli::cli_alert_success("{if (isTRUE(x$dry_run)) 'Dry run: would publish' else 'Published'} {nrow(x$items)} Item{?s} to {.val {x$target}} ({x$kind})")
  for (i in seq_len(nrow(x$items))) {
    cli::cli_bullets(c("*" = "{x$items$collection[i]} / {x$items$id[i]} ({fmt_bytes(x$items$bytes[i])}){if (!is.na(x$items$href[i])) paste0(': ', x$items$href[i]) else ''}"))
  }
  if (!is.null(x$quota)) cli::cli_text(x$quota$message)
  invisible(x)
}

published <- function(target, kind, items, ...) {
  structure(list(target = target, kind = kind, items = items, ...), class = "sdm_published")
}

# one row per item; bytes are those of its local asset files, plus the item document itself
# when `item_json` (the hosted api stores and counts both)
items_frame <- function(tree, href = function(cl, it) NA_character_, item_json = FALSE) {
  rows <- unlist(lapply(tree, function(cl) lapply(cl$items, function(it) {
    # a file that several assets share is counted once
    bytes <- sum(file.size(item_uploads(it))) + if (item_json) file.size(it$path) else 0
    data.frame(collection = cl$id, id = it$id, bytes = bytes, href = href(cl, it), stringsAsFactors = FALSE)
  })), recursive = FALSE)
  if (length(rows)) do.call(rbind, rows) else data.frame(collection = character(), id = character(), bytes = numeric(), href = character())
}

# target: a folder ----

# make the hrefs of one document absolute for the address it is served from
absolute_hrefs <- function(doc, url) {
  abs <- function(href) if (is_string(href) && !grepl("^[A-Za-z][A-Za-z0-9+.-]*://", href)) resolve_href(href, url) else href
  for (k in names(doc$assets)) doc$assets[[k]]$href <- abs(doc$assets[[k]]$href)
  structural <- c("root", "parent", "child", "item", "collection", "items")
  links <- Filter(function(l) !identical(l$rel, "self"), doc$links %||% list())
  links <- lapply(links, function(l) {
    if (!isTRUE(l$rel %in% structural)) l$href <- abs(l$href)
    l
  })
  type <- if (identical(doc$type, "Feature")) "application/geo+json" else "application/json"
  doc$links <- c(list(list(rel = "self", href = url, type = type)), links)
  doc
}

publish_static <- function(dir, target, base_url = NULL, dry_run = FALSE) {
  dir    <- normalizePath(dir)
  remote <- grepl("^s3://", target)
  dest   <- if (remote) tempfile("sdm_stage_") else target
  tree   <- catalog_tree(dir)
  base   <- if (!is.null(base_url)) sub("/+$", "", base_url)
  rel    <- function(path) substring(path, nchar(dir) + 2)
  items  <- items_frame(tree, function(cl, it) if (is.null(base)) rel(it$path) else paste0(base, "/", rel(it$path)))
  sync   <- if (remote) c("s3", "sync", shQuote(dest), shQuote(sub("/+$", "", target)), "--only-show-errors")
  if (dry_run) return(published(target, "static", items, dry_run = TRUE, command = if (remote) paste("aws", paste(sync, collapse = " "))))

  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  dest  <- normalizePath(dest)
  files <- list.files(dir, recursive = TRUE, all.files = FALSE)
  for (f in files) {
    dir.create(dirname(file.path(dest, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(dir, f), file.path(dest, f), overwrite = TRUE)
  }
  if (!is.null(base)) {
    for (f in stac_files(dest)) {
      doc <- jsonlite::fromJSON(f, simplifyVector = FALSE)
      sdm_write(absolute_hrefs(doc, paste0(base, "/", substring(f, nchar(dest) + 2))), f)
    }
    # the item index holds copies of the items: rewrite it from the rewritten items
    for (cl in catalog_tree(dest)) {
      idx <- file.path(dirname(cl$path), "items.parquet")
      if (!file.exists(idx) || !length(cl$items) || !requireNamespace("arrow", quietly = TRUE)) next
      sdm_item_index(lapply(cl$items, `[[`, "doc"), idx)
      doc <- cl$doc
      if (!is.null(doc$assets[["items"]])) {
        doc$assets[["items"]][["file:size"]]     <- file.size(idx)
        doc$assets[["items"]][["file:checksum"]] <- sdm_checksum(idx)
        sdm_write(doc, cl$path)
      }
    }
  }
  if (remote) {
    if (!nzchar(Sys.which("aws"))) {
      cli::cli_abort(c(
        "The {.strong aws} program is needed to publish to {.val {target}} and is not on the PATH.",
        "i" = "The staged catalog is in {.path {dest}}: synchronise it with any tool, or publish to a folder."),
        class = "sdm_missing_tool", call = NULL)
    }
    status <- system2(Sys.which("aws"), sync)
    if (!identical(status, 0L)) stop("aws s3 sync failed with status ", status, ".", call. = FALSE)
  }
  published(target, "static", items, dry_run = FALSE)
}

# target: a stac api (transaction extension) ----

publish_api <- function(dir, target, base_url = NULL, collection = NULL, token = NULL, dry_run = FALSE) {
  dir    <- normalizePath(dir)
  root   <- sub("/+$", "", target)
  token  <- if (is.null(token)) "" else trimws(token)
  tree   <- catalog_tree(dir, collection)
  base   <- if (!is.null(base_url)) sub("/+$", "", base_url)
  rel    <- function(path) substring(path, nchar(dir) + 2)
  # an api generates its own structural links and stores no files
  for_api <- function(doc, path) {
    if (!is.null(base)) doc <- absolute_hrefs(doc, paste0(base, "/", rel(path)))
    doc$links <- Filter(function(l) !isTRUE(l$rel %in% c("self", "root", "parent", "child", "item", "collection", "items")), doc$links %||% list())
    relative  <- names(doc$assets)[vapply(doc$assets, function(a) !grepl("^[A-Za-z][A-Za-z0-9+.-]*://", a$href %||% ""), logical(1))]
    if (length(relative)) {
      cli::cli_abort(c(
        "{.val {doc$id}}: asset{?s} {.val {relative}} {?has/have} a relative href.",
        "i" = "A STAC API stores metadata only: publish the files to a folder first and give its address as {.arg base_url}."),
        class = "sdm_relative_href", call = NULL)
    }
    doc
  }
  send <- function(method, url, doc) {
    req <- api_request(url, token) |>
      httr2::req_method(method) |>
      httr2::req_headers(`Content-Type` = "application/json") |>
      httr2::req_body_raw(sdm_to_json(doc, pretty = FALSE), type = "application/json")
    api_perform(req, sprintf("%s %s", method, doc$id))
  }
  prepared <- lapply(tree, function(cl) {
    cl$doc   <- for_api(cl$doc, cl$path)
    cl$items <- lapply(cl$items, function(it) {
      it$doc <- for_api(it$doc, it$path)
      it
    })
    cl
  })
  items <- items_frame(tree, function(cl, it) sprintf("%s/collections/%s/items/%s", root, cl$id, it$id))
  if (dry_run) return(published(target, "api", items, dry_run = TRUE))

  for (cl in prepared) {
    url_coll <- sprintf("%s/collections/%s", root, cl$id)
    exists   <- httr2::resp_status(api_perform(api_request(url_coll, token), "Collection lookup")) == 200
    resp     <- if (exists) send("PUT", url_coll, cl$doc) else send("POST", sprintf("%s/collections", root), cl$doc)
    api_check(resp, sprintf("Collection %s", cl$id))
    for (it in cl$items) {
      resp <- send("POST", paste0(url_coll, "/items"), it$doc)
      if (httr2::resp_status(resp) == 409) resp <- send("PUT", sprintf("%s/items/%s", url_coll, it$id), it$doc)
      api_check(resp, sprintf("Item %s", it$id))
    }
  }
  published(target, "api", items, dry_run = FALSE)
}

# target: the hosted publish api ----

publish_hosted <- function(dir, collection = NULL, token = NULL, api = NULL, review = FALSE,
                           note = NULL, harvest = NULL, dry_run = FALSE, tries = 3) {
  dir   <- normalizePath(dir)
  api   <- resolve_api(api)
  tree  <- catalog_tree(dir, collection)
  items <- items_frame(tree, item_json = TRUE)
  if (!nrow(items)) cli::cli_abort("No Item to publish under {.path {dir}}.", call = NULL)
  # everything that can be checked here is checked before the first request
  for (cl in tree) {
    for (it in cl$items) {
      check_hosted_names(collection = cl$id, item = it$id)
      check_hosted_assets(it, item_files(it))
    }
  }

  me <- NULL
  if (!dry_run) {
    token <- resolve_token(token)
    me    <- sdm_me(token, api)
    check_hosted_names(user = me$user)
  }
  # `unlimited` is authoritative: quota_bytes of such an account is only a very large number
  # the estimate of each item (its document and its files) plus what the server adds to the
  # document it stores
  quota <- sdm_check_quota(
    bytes        = sum(items$bytes + HOSTED_ITEM_ALLOWANCE_BYTES),
    used         = as.numeric(me$used_bytes %||% 0),
    quota        = if (isTRUE(me$unlimited)) Inf else as.numeric(me$quota_bytes %||% FREE_QUOTA_BYTES),
    max_item     = if (!is.null(me$max_item_bytes)) as.numeric(me$max_item_bytes),
    largest_item = max(items$bytes) + HOSTED_ITEM_ALLOWANCE_BYTES)
  quota$estimate <- TRUE
  if (!quota$ok && isTRUE(getOption("stacsdm4r.quota_check", TRUE))) {
    # where more room is to be had: as the account says, else as the plans say
    upgrade_url <- if (is_string(me$upgrade_url)) me$upgrade_url else if (!dry_run) {
      tryCatch(sdm_plans(api)$upgrade_url, error = function(e) NULL)
    }
    if (!is_string(upgrade_url)) upgrade_url <- NULL
    cli::cli_abort(c(
      quota$message, "i" = "Nothing was uploaded.",
      if (!is.null(upgrade_url)) c("i" = "More room: {.url {upgrade_url}}"),
      "i" = "An Item that replaces a published one is counted in full here, although the server first releases the bytes it replaces: set {.code options(stacsdm4r.quota_check = FALSE)} to leave the check to the server."),
      class = c("sdm_quota_exceeded", "sdm_api_error"), quota = quota, upgrade_url = upgrade_url, call = NULL)
  }
  if (dry_run) return(published("hosted", "hosted", items, dry_run = TRUE, quota = quota))

  user      <- me$user
  responses <- list()
  reviews   <- list()
  # the server takes the descriptive fields of a collection only up to a size: a larger
  # document is not sent, and said once
  for (cl in tree) {
    if (file.size(cl$path) > HOSTED_COLLECTION_MAX_BYTES) {
      cli::cli_warn(c(
        "The Collection document of {.val {cl$id}} is {fmt_bytes(file.size(cl$path))}; the hosted API takes {fmt_bytes(HOSTED_COLLECTION_MAX_BYTES)} at most, so it is not sent.",
        "i" = "The Items are published; the Collection keeps the title, description and other fields the server already has, or gets defaults.",
        "i" = "Shorten the Collection (long summaries or many links to Items are the usual cause) and publish again to set its fields."),
        class = "sdm_collection_not_sent")
    }
  }
  for (cl in tree) {
    for (it in cl$items) {
      url   <- sprintf("%s/collections/%s/%s/items/%s", api, user, cl$id, it$id)
      files <- item_uploads(it)
      # the item first, then the descriptive fields of its collection, then one part per file:
      # a file that several assets share goes once, under the first of their keys (sprintf(),
      # not paste0(), names the parts: an item without a file of its own has none)
      parts <- c(
        list(item = curl::form_file(it$path, type = "application/geo+json")),
        if (file.size(cl$path) <= HOSTED_COLLECTION_MAX_BYTES) list(collection = curl::form_file(cl$path, type = "application/json")),
        stats::setNames(lapply(names(files), function(k) {
          curl::form_file(files[[k]], type = it$doc$assets[[k]]$type)
        }), sprintf("asset:%s", names(files))))
      req  <- do.call(httr2::req_body_multipart, c(list(api_request(url, token) |> httr2::req_method("PUT")), parts))
      resp <- api_perform_busy(req, sprintf("Upload of %s", it$id), tries)
      api_check(resp, sprintf("Upload of %s", it$id), tries)
      body <- api_body(resp)
      responses[[it$id]] <- body
      row <- items$collection == cl$id & items$id == it$id
      items$href[row] <- body$links$item %||% NA_character_
      # what the server stored, item document included: its figure, not the estimate
      if (is.numeric(body$bytes) && length(body$bytes) == 1) items$bytes[row] <- body$bytes
      if (review) reviews[[it$id]] <- sdm_submit_review(user, cl$id, it$id, note = note, token = token, api = api)
    }
  }
  if (!is.null(harvest)) sdm_ping_harvester(harvest, token = token, api = api)
  last <- responses[[length(responses)]]
  stored <- vapply(responses, function(b) if (is.numeric(b$bytes) && length(b$bytes) == 1) as.numeric(b$bytes) else NA_real_, numeric(1))
  if (!anyNA(stored)) {
    quota$bytes    <- sum(stored)
    quota$estimate <- FALSE
  }
  if (!is.null(last$used_bytes)) {
    unlimited       <- isTRUE(last$unlimited) || isTRUE(me$unlimited)
    quota$used      <- as.numeric(last$used_bytes)
    quota$quota     <- if (unlimited) Inf else as.numeric(last$quota_bytes %||% quota$quota)
    quota$remaining <- quota$quota - quota$used
    quota$message   <- if (unlimited) sprintf("%s used; the account has no quota.", fmt_bytes(quota$used)) else sprintf("%s used of %s.", fmt_bytes(quota$used), fmt_bytes(quota$quota))
  }
  published("hosted", "hosted", items, dry_run = FALSE, user = user, responses = responses,
            review = if (review) reviews, quota = quota)
}
