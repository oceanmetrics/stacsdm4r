# helpers ----

# a mocked server: `handler(req)` returns a response; every request is recorded in `log`
mock_api <- function(handler, env = parent.frame()) {
  log <- new.env()
  log$reqs <- list()
  httr2::local_mocked_responses(function(req) {
    log$reqs[[length(log$reqs) + 1]] <- req
    handler(req)
  }, env = env)
  log
}
json <- function(body, status = 200L) httr2::response_json(status_code = status, body = body)
calls <- function(log) vapply(log$reqs, function(r) paste(r$method %||% "GET", sub("^https://[^/]+", "", r$url)), character(1))
body_doc <- function(req) {
  b <- req$body$data
  if (is.list(b)) return(b)
  jsonlite::fromJSON(if (is.raw(b)) rawToChar(b) else as.character(b), simplifyVector = FALSE)
}
`%||%` <- function(x, y) if (is.null(x)) y else x

ME <- list(user = "example", name = "Example Marine Institute", tier = "free", quota_bytes = 10 * 1024^2,
           used_bytes = 1024^2, items = 3, max_item_bytes = 5 * 1024^2)
API   <- "https://publish.example.org/v1"
TOKEN <- "sdm_test_token_not_a_secret"

hosted_handler <- function(me = ME, put = NULL) {
  function(req) {
    path <- sub("^https://[^/]+/v1", "", req$url)
    if (path == "/me") return(json(me))
    if (path == "/plans") return(json(list(billing = "example", upgrade_url = "https://example.org/plans", plans = list())))
    if (startsWith(path, "/collections/")) {
      if (!is.null(put)) return(put(req))
      id <- basename(path)
      return(json(list(item_id = id, bytes = 2048, used_bytes = 1024^2 + 2048, quota_bytes = 10 * 1024^2,
                       links = list(item = paste0("https://stac.example.org", path), collection = "https://stac.example.org/c",
                                    atlas = "https://atlas.example.org/x", assets = list(data = "https://files.example.org/x.tif"))), 200L))
    }
    if (startsWith(path, "/review/")) return(json(list(status = "submitted", item_id = basename(path), review_status = "pending"), 202L))
    if (startsWith(path, "/harvest/")) return(json(list(status = "accepted"), 202L))
    json(list(error = "not_found", message = "no such route"), 404L)
  }
}

# a catalog of remote and local assets without a raster: one item in the collection `id`
fx_plain_catalog <- function(dir, assets, id = "example", item_id = "example-gadus_morhua") {
  item <- fx_item(item_id, assets = assets)
  sdm_write_catalog(dir, sdm_collection(id, "Example surfaces", list(item)), list(item), index = FALSE)
  dir
}
fx_file <- function(dir, name, content = "x") {
  f <- file.path(dir, name)
  writeBin(if (is.raw(content)) content else charToRaw(content), f)
  f
}

# configuration ----
test_that("the api address comes from the argument, then the environment, then the default", {
  withr::local_envvar(STACSDM_API = NA)
  expect_equal(stacsdm4r:::resolve_api(), "https://publish.oceanmetrics.io/v1")
  expect_equal(stacsdm4r:::resolve_api("https://publish.example.org/v1/"), API)
  withr::local_envvar(STACSDM_API = "https://staging.example.org/v1")
  expect_equal(stacsdm4r:::resolve_api(), "https://staging.example.org/v1")
  expect_equal(stacsdm4r:::resolve_api(API), API)
})

test_that("the token comes from the argument, then the environment; a missing one is a classed error", {
  withr::local_envvar(STACSDM_TOKEN = NA)
  expect_error(sdm_me(api = API), class = "sdm_api_missing_token")
  expect_equal(stacsdm4r:::resolve_token(" abc "), "abc")
  withr::local_envvar(STACSDM_TOKEN = "from-env")
  expect_equal(stacsdm4r:::resolve_token(), "from-env")
  expect_equal(stacsdm4r:::resolve_token("given"), "given")
})

test_that("requests carry the bearer token and a user agent, and retry transient failures", {
  req <- stacsdm4r:::api_request(paste0(API, "/me"), TOKEN)
  expect_equal(auth_header(req), paste("Bearer", TOKEN))
  expect_match(req$options$useragent, "^stacsdm4r/")
  expect_equal(req$policies$retry_max_tries, 3)
  expect_true(req$policies$retry_is_transient(httr2::response(503L)))
  expect_false(req$policies$retry_is_transient(httr2::response(402L)))
  # printing the request does not show the token
  expect_false(any(grepl(TOKEN, capture.output(print(req)), fixed = TRUE)))
  expect_null(auth_header(stacsdm4r:::api_request(paste0(API, "/me"))))
})

# quota ----
test_that("the quota check: fits, exceeds, and the largest single Item", {
  mb <- 1024^2
  ok <- sdm_check_quota(4 * mb, used = 3 * mb)
  expect_true(ok$ok)
  expect_equal(ok$remaining, 3 * mb)
  expect_match(ok$message, "fits the quota")
  over <- sdm_check_quota(8 * mb, used = 3 * mb)
  expect_false(over$ok)
  expect_match(over$message, "exceeds the quota (3 MiB used of 10 MiB; over by 1 MiB)", fixed = TRUE)
  expect_true(sdm_check_quota(10 * mb)$ok)
  expect_false(sdm_check_quota(10 * mb + 1)$ok)
  big <- sdm_check_quota(6 * mb, quota = 100 * mb, max_item = 5 * mb, largest_item = 6 * mb)
  expect_false(big$ok)
  expect_match(big$message, "larger than the 5 MiB", fixed = TRUE)
  unl <- sdm_check_quota(500 * mb, used = 900 * mb, quota = Inf)
  expect_true(unl$ok)
  expect_match(unl$message, "no quota")
  expect_error(sdm_check_quota(-1))
})

# hosted api: single calls ----
test_that("sdm_me returns the account and sends the token as a bearer header", {
  withr::local_envvar(STACSDM_TOKEN = TOKEN)
  log <- mock_api(hosted_handler())
  me  <- sdm_me(api = API)
  expect_equal(me$user, "example")
  expect_equal(me$quota_bytes, 10 * 1024^2)
  expect_equal(calls(log), "GET /v1/me")
  expect_equal(auth_header(log$reqs[[1]]), paste("Bearer", TOKEN))
})

test_that("error bodies of the api become classed conditions that never show the token", {
  errors <- list(
    list(401L, list(error = "invalid_token", message = "token not recognised"), "sdm_api_invalid_token", "token was not accepted"),
    list(401L, list(error = "missing_token", message = "no token"), "sdm_api_missing_token", "HTTP 401"),
    list(402L, list(error = "quota_exceeded", message = "over quota", quota_bytes = 10 * 1024^2, used_bytes = 9.5 * 1024^2,
                    upgrade_url = "https://example.org/upgrade"), "sdm_api_quota_exceeded", "9.5 MiB used of 10 MiB"),
    list(413L, list(error = "too_large", message = "item too large", max_item_bytes = 90 * 1024^2), "sdm_api_too_large", "larger than the server accepts for one Item (90 MiB)"),
    list(403L, list(error = "not_owner", message = "the token belongs to another account"), "sdm_api_not_owner", "another account"),
    list(422L, list(error = "invalid_item", message = "invalid", errors = list("/properties/sdm:method: is required"),
                    details = list(list(pointer = "/properties/sdm:method", message = "is required", keyword = "required"))),
         "sdm_api_invalid_item", "/properties/sdm:method: is required"),
    list(500L, list(), "sdm_api_http_500", "HTTP 500"))
  for (e in errors) {
    mock_api(function(req) json(e[[2]], e[[1]]))
    cond <- tryCatch(sdm_me(TOKEN, API), error = function(c) c)
    expect_s3_class(cond, e[[3]])
    expect_s3_class(cond, "sdm_api_error")
    expect_equal(cond$status, e[[1]])
    expect_match(paste(conditionMessage(cond), collapse = " "), e[[4]], fixed = TRUE)
    expect_false(grepl(TOKEN, paste(conditionMessage(cond), collapse = " "), fixed = TRUE))
  }
  mock_api(function(req) json(errors[[3]][[2]], 402L))
  cond <- tryCatch(sdm_me(TOKEN, API), error = function(c) c)
  expect_equal(cond$response$upgrade_url, "https://example.org/upgrade")
  expect_match(conditionMessage(cond), "https://example.org/upgrade", fixed = TRUE)
})

test_that("an unreachable server is a classed error without the token", {
  mock_api(function(req) stop("could not resolve host; Authorization: Bearer ", TOKEN))
  cond <- tryCatch(sdm_me(TOKEN, API), error = function(c) c)
  expect_s3_class(cond, "sdm_api_unreachable")
  expect_false(grepl(TOKEN, conditionMessage(cond), fixed = TRUE))
})

test_that("review, removal and harvest ping use their routes and methods", {
  log <- mock_api(hosted_handler())
  sdm_submit_review("example", "my_ranges", "example-gadus_morhua", note = "First version.", token = TOKEN, api = API)
  sdm_submit_review("example", "ranges", "example-gadus_morhua", token = TOKEN, api = API)
  sdm_unpublish("example", "ranges", "example-gadus_morhua", token = TOKEN, api = API)
  withr::local_envvar(STACSDM_TOKEN = NA)
  expect_true(sdm_ping_harvester("example-node", api = API))
  expect_equal(calls(log), c(
    "POST /v1/review/example/my_ranges/example-gadus_morhua",
    "POST /v1/review/example/ranges/example-gadus_morhua",
    "DELETE /v1/collections/example/ranges/items/example-gadus_morhua",
    "POST /v1/harvest/example-node"))
  expect_equal(body_doc(log$reqs[[1]]), list(note = "First version."))
  expect_null(auth_header(log$reqs[[4]]))
  mock_api(function(req) json(list(error = "not_found", message = "unknown node"), 404L))
  expect_error(sdm_ping_harvester("nope", api = API), class = "sdm_api_not_found")
})

# target: hosted ----
test_that("hosted: /me, then one multipart PUT per Item with the item and its asset files", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  withr::local_envvar(STACSDM_TOKEN = TOKEN)
  log <- mock_api(hosted_handler())
  out <- sdm_publish(cat_dir, "hosted", api = API)
  expect_equal(calls(log), c("GET /v1/me", "PUT /v1/collections/example/example/items/example-gadus_morhua"))
  put <- log$reqs[[2]]
  expect_equal(auth_header(put), paste("Bearer", TOKEN))
  expect_equal(put$body$type, "multipart")
  # the item first, then the collection, then one part per file
  expect_named(put$body$data, c("item", "collection", "asset:data"))
  expect_equal(put$body$data$collection$type, "application/json")
  expect_equal(basename(put$body$data$collection$path), "collection.json")
  expect_equal(put$body$data$item$type, "application/geo+json")
  expect_equal(basename(put$body$data$item$path), "example-gadus_morhua.json")
  expect_equal(put$body$data[["asset:data"]]$type, "image/tiff; application=geotiff; profile=cloud-optimized")
  expect_equal(basename(put$body$data[["asset:data"]]$path), "gadus_morhua.tif")
  expect_s3_class(out, "sdm_published")
  expect_equal(out$kind, "hosted")
  expect_equal(out$user, "example")
  expect_equal(out$items$id, "example-gadus_morhua")
  # the size reported is the one the server stored, from its answer, and so is the use of the quota
  expect_equal(out$items$bytes, 2048)
  expect_equal(out$quota$bytes, 2048)
  expect_false(out$quota$estimate)
  expect_equal(out$quota$quota, 10 * 1024^2)
  # before a publish there is only the estimate: the item document and its files, and for the
  # quota check 2 KiB more an item, which is about what the server adds to the document it stores
  sent <- sum(file.size(file.path(cat_dir, "example/items", c("gadus_morhua.tif", "example-gadus_morhua.json"))))
  dry  <- sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE)
  expect_equal(dry$items$bytes, sent)
  expect_equal(dry$quota$bytes, sent + 2048)
  expect_true(dry$quota$estimate)
  expect_equal(out$items$href, "https://stac.example.org/collections/example/example/items/example-gadus_morhua")
  expect_equal(out$responses[["example-gadus_morhua"]]$links$assets$data, "https://files.example.org/x.tif")
  expect_equal(out$quota$used, 1024^2 + 2048)
  # nothing that is returned or printed holds the token
  shown <- c(cli::cli_fmt(print(out)), capture.output(str(out)))
  expect_false(any(grepl(TOKEN, shown, fixed = TRUE)))
  expect_true(any(grepl("Published 1 Item", shown, fixed = TRUE)))
  # what is printed is the server's: 2 KiB stored, and its used and quota figures
  expect_true(any(grepl("example-gadus_morhua (2 KiB)", shown, fixed = TRUE)))
  expect_true(any(grepl("1 MiB used of 10 MiB", shown, fixed = TRUE)))
})

test_that("hosted: the pre-check allows for what the server adds to the stored Item", {
  dir <- fx_dir()
  src <- file.path(dir, "src")
  dir.create(src)
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(data = sdm_asset(fx_file(src, "t.csv", strrep("a", 1000)))))
  sent <- 1000 + file.size(file.path(cat_dir, "example/items/example-gadus_morhua.json"))
  expect_equal(stacsdm4r:::HOSTED_ITEM_ALLOWANCE_BYTES, 2048)
  # room for exactly what is sent is not room for what is stored: refused before any upload
  exact <- utils::modifyList(ME, list(quota_bytes = sent, used_bytes = 0, max_item_bytes = sent))
  log   <- mock_api(hosted_handler(me = exact))
  cond  <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_quota_exceeded")
  expect_equal(cond$quota$bytes, sent + 2048)
  expect_false(any(grepl("^PUT ", calls(log))))
  # with the allowance it goes, and the figure reported is the server's
  roomy <- utils::modifyList(ME, list(quota_bytes = sent + 2048, used_bytes = 0, max_item_bytes = sent + 2048))
  log   <- mock_api(hosted_handler(me = roomy, put = function(req) json(list(item_id = "example-gadus_morhua", bytes = sent + 913, used_bytes = sent + 913,
                                                                         quota_bytes = sent + 2048, links = list(item = "https://stac.example.org/i.json")))))
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_equal(out$items$bytes, sent + 913)
  expect_equal(out$quota$used, sent + 913)
  # an answer without `bytes` leaves the estimate, marked as one
  mock_api(hosted_handler(me = roomy, put = function(req) json(list(item_id = "example-gadus_morhua", links = list(item = "https://stac.example.org/i.json")))))
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_equal(out$items$bytes, sent)
  expect_true(out$quota$estimate)
})

test_that("sizes are printed in binary units and labelled as the server labels its plans", {
  f <- stacsdm4r:::fmt_bytes
  expect_equal(f(10 * 1024^2), "10 MiB")
  expect_equal(f(1024^3), "1 GiB")
  expect_equal(f(10 * 1024^3), "10 GiB")
  expect_equal(f(90 * 1024^2), "90 MiB")
  expect_equal(f(9.5 * 1024^2), "9.5 MiB")
  expect_equal(f(10.5 * 1000^2), "10 MiB")
  expect_equal(f(1536), "1.5 KiB")
  expect_equal(f(2048), "2 KiB")
  expect_equal(f(512), "512 B")
  expect_equal(f(Inf), "unlimited")
  expect_match(sdm_check_quota(1024^2)$message, "of 10 MiB", fixed = TRUE)
})

test_that("hosted: an Item whose assets are all at their own address is published without a file part", {
  dir <- fx_dir()
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(data = sdm_asset("https://example.org/sdm/p.tif")))
  log <- mock_api(hosted_handler())
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_s3_class(out, "sdm_published")
  expect_named(log$reqs[[2]]$body$data, c("item", "collection"))
})

test_that("hosted: a Collection document over 256 KiB is not sent, and said", {
  dir <- fx_dir()
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(data = sdm_asset("https://example.org/sdm/p.tif")))
  log <- mock_api(hosted_handler())
  expect_no_warning(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API))
  expect_named(log$reqs[[2]]$body$data, c("item", "collection"))
  # the same collection with a very long description
  path <- file.path(cat_dir, "example/collection.json")
  coll <- sdm_read(path)
  coll$description <- strrep("A long description. ", 14000)
  sdm_write(coll, path)
  expect_gt(file.size(path), 256 * 1024)
  log <- mock_api(hosted_handler())
  expect_warning(out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API),
                 "the hosted API takes 256 KiB at most, so it is not sent", class = "sdm_collection_not_sent")
  expect_named(log$reqs[[2]]$body$data, "item")
  expect_equal(out$items$id, "example-gadus_morhua")
  # a dry run sends nothing and warns of nothing
  expect_no_warning(sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE))
})

test_that("hosted: a 422 prints the server's headline once and each problem once", {
  dir <- fx_dir()
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(data = sdm_asset("https://example.org/sdm/p.tif")))
  enum <- "must be one of: occurrence, range, suitability, probability, density, biomass, richness"
  body <- list(error = "invalid_item", message = "the Item is not valid: 2 problems, listed in errors",
               errors  = list(paste0("/properties/sdm:response_type: ", enum), "/id: must equal the item of the path"),
               details = list(list(pointer = "/properties/sdm:response_type", message = enum, keyword = "enum"),
                              list(pointer = "/id", message = "must equal the item of the path", keyword = "publish")))
  mock_api(hosted_handler(put = function(req) json(body, 422L)))
  cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_api_invalid_item")
  msg   <- paste(conditionMessage(cond), collapse = "\n")
  count <- function(x) lengths(regmatches(msg, gregexpr(x, msg, fixed = TRUE)))
  expect_match(msg, "Upload of example-gadus_morhua: HTTP 422 (invalid_item): the Item is not valid: 2 problems", fixed = TRUE)
  expect_equal(count("the Item is not valid"), 1)
  expect_equal(count("/properties/sdm:response_type"), 1)
  expect_equal(count("/id: must equal the item of the path"), 1)
  expect_equal(count("must be one of: occurrence"), 1)
  expect_equal(count("listed in errors"), 0)
  expect_equal(count("rejected the Item"), 0)
  expect_equal(cond$errors$pointer, c("/properties/sdm:response_type", "/id"))
  expect_equal(cond$response$message, body$message)
  # a server that sends no headline gets one from the client
  mock_api(hosted_handler(put = function(req) json(body[c("error", "errors")], 422L)))
  msg <- conditionMessage(tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c))
  expect_match(msg, "The server rejected the Item as invalid", fixed = TRUE)
  expect_equal(lengths(regmatches(msg, gregexpr("/id: must equal", msg, fixed = TRUE))), 1)
})

test_that("hosted: review and harvest follow the upload", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  log <- mock_api(hosted_handler())
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API, review = TRUE, note = "please check", harvest = "example-node")
  expect_equal(calls(log)[3:4], c("POST /v1/review/example/example/example-gadus_morhua", "POST /v1/harvest/example-node"))
  expect_equal(body_doc(log$reqs[[3]])$note, "please check")
  # the answer to the review submission comes back, named by item id like the responses
  expect_named(out$review, "example-gadus_morhua")
  expect_equal(out$review[["example-gadus_morhua"]], list(status = "submitted", item_id = "example-gadus_morhua", review_status = "pending"))
  # without review there is none
  expect_null(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)$review)
})

test_that("hosted: the client-side quota check stops before anything is uploaded", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  full <- utils::modifyList(ME, list(used_bytes = 10 * 1024^2 - 10))
  log  <- mock_api(hosted_handler(me = full))
  cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_quota_exceeded")
  expect_match(conditionMessage(cond), "exceeds the quota")
  expect_match(conditionMessage(cond), "Nothing was uploaded")
  expect_false(cond$quota$ok)
  # the address for more room is a field of the condition: /me does not name it here, /plans does
  expect_equal(cond$upgrade_url, "https://example.org/plans")
  expect_match(conditionMessage(cond), "More room: <https://example.org/plans>", fixed = TRUE)
  expect_equal(calls(log), c("GET /v1/me", "GET /v1/plans"))
  # the largest single item the server accepts
  small <- utils::modifyList(ME, list(max_item_bytes = 100))
  log2  <- mock_api(hosted_handler(me = small))
  expect_error(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), "larger than the 100 B", fixed = TRUE, class = "sdm_quota_exceeded")
  expect_equal(calls(log2), c("GET /v1/me", "GET /v1/plans"))
})

test_that("hosted: the quota error takes upgrade_url from /me when it is there, and does without one", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  full <- utils::modifyList(ME, list(used_bytes = 10 * 1024^2 - 10, upgrade_url = "https://example.org/account/upgrade"))
  log  <- mock_api(hosted_handler(me = full))
  cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_quota_exceeded")
  expect_equal(cond$upgrade_url, "https://example.org/account/upgrade")
  expect_equal(calls(log), "GET /v1/me")
  # neither /me nor /plans names one (here /plans is not served at all): the error is the same, without it
  bare <- hosted_handler(me = utils::modifyList(ME, list(used_bytes = 10 * 1024^2 - 10)))
  log2 <- mock_api(function(req) if (grepl("/plans$", req$url)) json(list(error = "not_found", message = "no such route"), 404L) else bare(req))
  cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_quota_exceeded")
  expect_null(cond$upgrade_url)
  expect_false(grepl("More room", conditionMessage(cond), fixed = TRUE))
  expect_equal(calls(log2), c("GET /v1/me", "GET /v1/plans"))
})

# one publish at a time for an account ----
busy <- function(retry_after = NULL) {
  httr2::response_json(status_code = 409L, headers = if (!is.null(retry_after)) list(`Retry-After` = retry_after) else list(),
                       body = list(error = "publish_in_progress", message = "another publish for this account is in progress"))
}

test_that("hosted: 409 publish_in_progress is waited out and the upload sent again", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  waits <- numeric()
  local_mocked_bindings(api_wait = function(seconds) waits <<- c(waits, seconds))
  ok    <- hosted_handler()
  n_put <- 0
  # busy twice (the first time the server says how long to wait), then free
  log <- mock_api(hosted_handler(put = function(req) {
    n_put <<- n_put + 1
    if (n_put == 1) busy("7") else if (n_put == 2) busy() else ok(req)
  }))
  withr::local_options(stacsdm4r.backoff = 0.5)
  out <- suppressMessages(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API))
  expect_equal(out$kind, "hosted")
  expect_equal(n_put, 3)
  expect_equal(calls(log), c("GET /v1/me", rep("PUT /v1/collections/example/example/items/example-gadus_morhua", 3)))
  # Retry-After is honoured; without it the usual backoff applies
  expect_equal(waits, c(7, 0.5))
  expect_equal(out$items$href, "https://stac.example.org/collections/example/example/items/example-gadus_morhua")
})

test_that("hosted: after `tries` attempts a busy account is a classed error with a clear message", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  waits <- numeric()
  local_mocked_bindings(api_wait = function(seconds) waits <<- c(waits, seconds))
  log  <- mock_api(hosted_handler(put = function(req) busy("2")))
  cond <- tryCatch(suppressMessages(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)), error = function(c) c)
  expect_s3_class(cond, "sdm_api_publish_in_progress")
  expect_s3_class(cond, "sdm_api_error")
  expect_equal(cond$status, 409)
  expect_match(conditionMessage(cond), "HTTP 409 (publish_in_progress)", fixed = TRUE)
  expect_match(conditionMessage(cond), "still in progress after 3 tries", fixed = TRUE)
  # three tries by default, with a wait between them and none after the last
  expect_equal(sum(grepl("^PUT ", calls(log))), 3)
  expect_equal(waits, c(2, 2))
  # the number of tries is an argument
  waits <- numeric()
  log  <- mock_api(hosted_handler(put = function(req) busy()))
  expect_error(suppressMessages(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API, tries = 1)),
               "still in progress after 1 try", class = "sdm_api_publish_in_progress")
  expect_equal(sum(grepl("^PUT ", calls(log))), 1)
  expect_length(waits, 0)
  log  <- mock_api(hosted_handler(put = function(req) busy()))
  expect_error(suppressMessages(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API, tries = 5)), class = "sdm_api_publish_in_progress")
  expect_equal(sum(grepl("^PUT ", calls(log))), 5)
  expect_error(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API, tries = 0), "is_count(tries)", fixed = TRUE)
  # another 409 is not waited on
  log <- mock_api(hosted_handler(put = function(req) json(list(error = "conflict", message = "the item is locked"), 409L)))
  expect_error(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), class = "sdm_api_conflict")
  expect_equal(sum(grepl("^PUT ", calls(log))), 1)
})

test_that("a removal waits for a publish in progress too", {
  waits <- numeric()
  local_mocked_bindings(api_wait = function(seconds) waits <<- c(waits, seconds))
  n   <- 0
  log <- mock_api(function(req) {
    n <<- n + 1
    if (n == 1) busy("1") else json(list(removed = TRUE))
  })
  out <- suppressMessages(sdm_unpublish("example", "ranges", "example-gadus_morhua", token = TOKEN, api = API))
  expect_true(out$removed)
  expect_equal(calls(log), rep("DELETE /v1/collections/example/ranges/items/example-gadus_morhua", 2))
  expect_equal(waits, 1)
  mock_api(function(req) busy())
  expect_error(suppressMessages(sdm_unpublish("example", "ranges", "example-gadus_morhua", token = TOKEN, api = API, tries = 2)),
               "after 2 tries", class = "sdm_api_publish_in_progress")
})

test_that("Retry-After is read as seconds or as a date, and never asks for an unbounded wait", {
  ra <- function(value) stacsdm4r:::retry_after(busy(value))
  expect_null(ra(NULL))
  expect_equal(ra("3"), 3)
  expect_equal(ra("0"), 0)
  expect_equal(ra("100000"), 120)
  expect_null(ra("soon"))
  later <- format(Sys.time() + 30, "%a, %d %b %Y %H:%M:%S GMT", tz = "GMT")
  expect_true(abs(ra(later) - 30) < 3)
  expect_equal(ra("Mon, 01 Jan 2001 00:00:00 GMT"), 0)
})

test_that("hosted: 402 and 413 from the server are classed errors with the server's numbers", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  mock_api(hosted_handler(put = function(req) json(list(error = "quota_exceeded", message = "quota exceeded", quota_bytes = 10 * 1024^2,
                                                         used_bytes = 10 * 1024^2, upgrade_url = "https://example.org/upgrade"), 402L)))
  cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_api_quota_exceeded")
  expect_equal(cond$status, 402L)
  expect_equal(cond$response$used_bytes, 10 * 1024^2)
  expect_match(conditionMessage(cond), "Upload of example-gadus_morhua: HTTP 402", fixed = TRUE)
  mock_api(hosted_handler(put = function(req) json(list(error = "too_large", message = "item exceeds max_item_bytes"), 413L)))
  cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_api_too_large")
  expect_equal(cond$status, 413L)
  mock_api(hosted_handler(put = function(req) json(list(error = "invalid_item", message = "invalid", errors = list("/id: must equal the item of the path", ": the item part is not JSON")), 422L)))
  cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_api_invalid_item")
  # without details[] the lines of errors[] are split at the pointer
  expect_equal(cond$errors, data.frame(pointer = c("/id", ""), message = c("must equal the item of the path", "the item part is not JSON")))
  expect_match(conditionMessage(cond), "/id: must equal the item of the path", fixed = TRUE)
})

test_that("hosted: a dry run and an invalid catalog send nothing; no token is needed for a dry run", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  withr::local_envvar(STACSDM_TOKEN = NA)
  log <- mock_api(hosted_handler())
  out <- sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE)
  expect_true(out$dry_run)
  expect_true(out$quota$ok)
  expect_length(log$reqs, 0)
  expect_error(sdm_publish(cat_dir, "hosted", api = API), class = "sdm_api_missing_token")
  item_path <- file.path(cat_dir, "example/items/example-gadus_morhua.json")
  item <- sdm_read(item_path)
  item$properties[["sdm:response_type"]] <- "abundance"
  sdm_write(item, item_path)
  expect_error(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), "response_type", class = "sdm_invalid")
  expect_length(log$reqs, 0)
  expect_error(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API, collection = "absent", validate = FALSE), "No Collection")
})

test_that("422: details[] is preferred over errors[], and pointers with a colon survive the split", {
  f <- stacsdm4r:::api_findings
  both <- list(errors = list("/x: from errors"), details = list(list(pointer = "/properties/sdm:method", message = "from details", keyword = "required")))
  expect_equal(f(both), data.frame(pointer = "/properties/sdm:method", message = "from details"))
  expect_equal(f(list(errors = list("/properties/sdm:taxon/redlist_code: must be one of: LC, NT", "no pointer here: at all"))),
               data.frame(pointer = c("/properties/sdm:taxon/redlist_code", ""), message = c("must be one of: LC, NT", "no pointer here: at all")))
  expect_equal(nrow(f(list())), 0)
})

test_that("names are checked by the server's rules before anything is sent", {
  chk <- stacsdm4r:::check_hosted_names
  expect_true(chk("example", "my_ranges.v2", "Example-Gadus_morhua.1"))
  expect_true(chk("ab", "v2-gam", "cod-v2"))
  expect_error(chk(user = "Example"), "user 'Example'", class = "sdm_bad_name")
  expect_error(chk(collection = "my--ranges"), "no `--`", class = "sdm_bad_name")
  expect_error(chk(collection = "my ranges"), class = "sdm_bad_name")
  expect_error(chk(collection = "-ranges"), class = "sdm_bad_name")
  expect_error(chk(collection = "a..b"), class = "sdm_bad_name")
  expect_error(chk(item = "a/b"), "item 'a/b'", class = "sdm_bad_name")
  # the first character is a letter or digit, as the server's patterns have it
  for (first in c("_", ".", "-")) {
    expect_error(chk(item = paste0(first, "cod")), "starting with a letter or digit", class = "sdm_bad_name")
    expect_error(chk(collection = paste0(first, "ranges")), class = "sdm_bad_name")
    expect_error(chk(collection = paste0("ranges", first)), class = "sdm_bad_name")
  }
  expect_true(chk(item = "Cod_2019.v2-a"))
  expect_error(chk(item = strrep("a", 161)), class = "sdm_bad_name")
  expect_true(chk(item = strrep("a", 160)))
  # what sdm_slug() and sdm_item_id() make is always taken
  for (raw in c("_Gadus morhua_", "..hidden", "--a--b--", "A  /  B", ".a..b.", "Ranges (v2)")) {
    expect_true(chk(collection = sdm_slug(raw), item = sdm_item_id("example", raw)), info = raw)
  }
  for (v in c("v1", "V2", "v20261101")) {
    expect_error(chk(user = v), "reserved for versioned folders", class = "sdm_bad_name")
    expect_error(chk("example", v, "x"), "reserved for versioned folders", class = "sdm_bad_name")
    expect_error(chk("example", "ranges", v), "reserved for versioned folders", class = "sdm_bad_name")
  }
  log <- mock_api(hosted_handler())
  expect_error(sdm_submit_review("Example", "My Ranges", "x", token = TOKEN, api = API), class = "sdm_bad_name")
  expect_error(sdm_unpublish("example", "v1", "x", token = TOKEN, api = API), class = "sdm_bad_name")
  expect_length(log$reqs, 0)
})

test_that("hosted: a collection or item name the server refuses stops before any request", {
  dir <- fx_dir()
  log <- mock_api(hosted_handler())
  remote <- list(data = sdm_asset("https://example.org/sdm/gadus_morhua.tif"))
  expect_error(sdm_publish(fx_plain_catalog(file.path(dir, "a"), remote, id = "My_Ranges"), "hosted", token = TOKEN, api = API),
               "collection 'My_Ranges'", class = "sdm_bad_name")
  expect_error(sdm_publish(fx_plain_catalog(file.path(dir, "b"), remote, id = "v2"), "hosted", token = TOKEN, api = API),
               "reserved for versioned folders", class = "sdm_bad_name")
  expect_error(sdm_publish(fx_plain_catalog(file.path(dir, "c"), remote, item_id = "v1"), "hosted", token = TOKEN, api = API),
               "item 'v1'", class = "sdm_bad_name")
  expect_length(log$reqs, 0)
  # the account name comes from the server; one it could not serve is refused before the upload
  log2 <- mock_api(hosted_handler(me = utils::modifyList(ME, list(user = "v1"))))
  expect_error(sdm_publish(fx_plain_catalog(file.path(dir, "d"), remote), "hosted", token = TOKEN, api = API), class = "sdm_bad_name")
  expect_equal(calls(log2), "GET /v1/me")
})

test_that("hosted: an asset at its own https address is not uploaded and not counted", {
  dir <- fx_dir()
  src <- file.path(dir, "src")
  dir.create(src)
  csv <- fx_file(src, "odmap.csv", "section,subsection,element,Value\n")
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(
    data  = sdm_asset("https://example.org/sdm/gadus_morhua.tif"),
    model = sdm_asset("https://example.org/sdm/model.rds", roles = "model", type = "application/octet-stream"),
    report = sdm_asset(csv, roles = "report", report_standard = "odmap")))
  log <- mock_api(hosted_handler())
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_named(log$reqs[[2]]$body$data, c("item", "collection", "asset:report"))
  expect_equal(log$reqs[[2]]$body$data[["asset:report"]]$type, "text/csv")
  item_json <- file.path(cat_dir, "example/items/example-gadus_morhua.json")
  dry <- sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE)
  expect_equal(dry$items$bytes, file.size(csv) + file.size(item_json))
  expect_equal(dry$quota$bytes, file.size(csv) + file.size(item_json) + 2048)
})

test_that("hosted: a kind of file the server does not store is refused before any request", {
  dir <- fx_dir()
  src <- file.path(dir, "src")
  dir.create(src)
  log <- mock_api(hosted_handler())
  untyped <- sdm_asset(fx_file(src, "curve.png"), roles = "diagnostic", diagnostic = "roc")
  untyped$type <- NULL
  refused <- list(
    list(sdm_asset(fx_file(src, "model.rds"), roles = "model"), "model.rds, type application/octet-stream"),
    list(untyped, "type missing"),
    list(sdm_asset(fx_file(src, "model.bin"), roles = "model", type = "application/octet-stream"), "type application/octet-stream"),
    list(sdm_asset(fx_file(src, "notes.txt"), roles = "metadata", type = "text/plain"), "type text/plain"),
    list(sdm_asset(fx_file(src, "report.html"), roles = "report", type = "text/html; charset=utf-8"), "type text/html"))
  for (i in seq_along(refused)) {
    cat_dir <- fx_plain_catalog(file.path(dir, paste0("cat", i)), list(data = sdm_asset("https://example.org/sdm/p.tif"), extra = refused[[i]][[1]]))
    cond <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
    expect_s3_class(cond, "sdm_asset_not_hosted")
    expect_match(conditionMessage(cond), refused[[i]][[2]], fixed = TRUE)
    expect_match(conditionMessage(cond), "Nothing was uploaded", fixed = TRUE)
  }
  expect_length(log$reqs, 0)
  # every kind on the server's list passes, whatever the parameters of the media type
  allowed <- c("a.tif", "a.parquet", "a.pmtiles", "a.png", "a.svg", "a.pdf", "a.json", "a.csv")
  assets  <- lapply(stats::setNames(allowed, sub("a\\.", "", allowed)), function(f) sdm_asset(fx_file(src, f), roles = "metadata"))
  cat_dir <- fx_plain_catalog(file.path(dir, "ok"), c(list(data = sdm_asset("https://example.org/sdm/p.tif")), assets))
  expect_true(sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE)$dry_run)
  # a text kind is read whole by the server: 8 MiB at most
  big <- fx_file(src, "big.csv", raw(8 * 1024^2 + 1))
  cat_dir <- fx_plain_catalog(file.path(dir, "big"), list(data = sdm_asset("https://example.org/sdm/p.tif"), table = sdm_asset(big, roles = "metadata")))
  expect_error(sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE), "8 MiB at most", fixed = TRUE, class = "sdm_asset_not_hosted")
})

test_that("hosted: the pre-check counts the item document, so files that just fit alone are refused", {
  dir <- fx_dir()
  src <- file.path(dir, "src")
  dir.create(src)
  csv <- fx_file(src, "table.csv", raw(1000))
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(data = sdm_asset("https://example.org/sdm/p.tif"), table = sdm_asset(csv, roles = "metadata")))
  # room for the file alone, not for the file and the item document
  tight <- utils::modifyList(ME, list(quota_bytes = 2000, used_bytes = 900, max_item_bytes = 2000))
  log   <- mock_api(hosted_handler(me = tight))
  cond  <- tryCatch(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), error = function(c) c)
  expect_s3_class(cond, "sdm_quota_exceeded")
  expect_equal(cond$quota$bytes, 1000 + file.size(file.path(cat_dir, "example/items/example-gadus_morhua.json")) + 2048)
  expect_equal(calls(log), c("GET /v1/me", "GET /v1/plans"))
  # the check can be left to the server, which knows what a re-publish releases
  withr::local_options(stacsdm4r.quota_check = FALSE)
  log2 <- mock_api(hosted_handler(me = tight))
  sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_length(log2$reqs, 2)
})

test_that("hosted: `unlimited` is authoritative over quota_bytes, and unknown fields are ignored", {
  dir <- fx_dir()
  src <- file.path(dir, "src")
  dir.create(src)
  csv <- fx_file(src, "table.csv", raw(1000))
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(data = sdm_asset("https://example.org/sdm/p.tif"), table = sdm_asset(csv, roles = "metadata")))
  # an unlimited account that already stores more than any finite quota the client knows
  unlimited <- utils::modifyList(ME, list(quota_bytes = 9007199254740991, used_bytes = 50 * 1024^3, unlimited = TRUE, max_item_bytes = 90 * 1024^2,
                                          curator = FALSE, plan_status = "active", upgrade_url = "https://example.org/upgrade", something_new = list(1)))
  put <- function(req) json(list(item_id = "example-gadus_morhua", review_status = "draft", bytes = 2048, used_bytes = 50 * 1024^3 + 2048,
                                 quota_bytes = 9007199254740991, unlimited = TRUE, something_new = "x",
                                 links = list(item = "https://stac.example.org/i.json", assets = list(table = "https://files.example.org/t.csv"))))
  log <- mock_api(hosted_handler(me = unlimited, put = put))
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_length(log$reqs, 2)
  expect_true(is.infinite(out$quota$quota))
  expect_match(out$quota$message, "no quota")
  expect_equal(out$responses[[1]]$review_status, "draft")
  # a quota_bytes of that size without the flag is still a number the upload fits in
  no_flag <- utils::modifyList(unlimited, list(unlimited = NULL))
  mock_api(hosted_handler(me = no_flag, put = put))
  expect_s3_class(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), "sdm_published")
  # the per-item ceiling of /me applies to an unlimited account too
  capped <- utils::modifyList(unlimited, list(max_item_bytes = 500))
  log3 <- mock_api(hosted_handler(me = capped, put = put))
  expect_error(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), "larger than the 500 B", fixed = TRUE, class = "sdm_quota_exceeded")
  expect_equal(calls(log3), "GET /v1/me")
})

test_that("plans are listed without a token; rotating returns the new token without printing it", {
  withr::local_envvar(STACSDM_TOKEN = TOKEN)
  log <- mock_api(function(req) {
    if (grepl("/plans$", req$url)) {
      return(json(list(billing = "off", upgrade_url = "https://example.org/upgrade", plans = list(
        list(plan = "free", quota_bytes = 10485760, unlimited = FALSE, for_sale = FALSE),
        list(plan = "team", quota_bytes = 9007199254740991, unlimited = TRUE, for_sale = TRUE)))))
    }
    json(list(ok = TRUE, user = "example", token = "omp_new_token_not_a_secret"))
  })
  p <- sdm_plans(API)
  expect_equal(p$plans$plan, c("free", "team"))
  expect_equal(p$plans$quota_bytes, c(10485760, Inf))
  expect_null(auth_header(log$reqs[[1]]))
  shown <- capture.output(res <- withVisible(sdm_token_rotate(api = API)), type = "message")
  expect_false(res$visible)
  expect_equal(res$value, "omp_new_token_not_a_secret")
  expect_false(any(grepl("omp_new_token", shown, fixed = TRUE)))
  expect_equal(calls(log)[2], "POST /v1/token/rotate")
  expect_equal(auth_header(log$reqs[[2]]), paste("Bearer", TOKEN))
  expect_equal(Sys.getenv("STACSDM_TOKEN"), "omp_new_token_not_a_secret")
  withr::local_envvar(STACSDM_TOKEN = TOKEN)
  suppressMessages(sdm_token_rotate(api = API, set_env = FALSE))
  expect_equal(Sys.getenv("STACSDM_TOKEN"), TOKEN)
})

# target: a folder ----
test_that("static: without base_url the catalog is copied as it is", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  dir <- fx_dir()
  cat_dir <- fx_catalog(dir)
  dest <- file.path(dir, "www")
  out  <- sdm_publish(cat_dir, dest)
  expect_equal(out$kind, "static")
  expect_setequal(list.files(dest, recursive = TRUE), list.files(cat_dir, recursive = TRUE))
  for (f in list.files(cat_dir, recursive = TRUE)) {
    expect_equal(unname(tools::md5sum(file.path(dest, f))), unname(tools::md5sum(file.path(cat_dir, f))), info = f)
  }
  expect_equal(out$items$href, "example/items/example-gadus_morhua.json")
})

test_that("static: with base_url self links and asset hrefs are absolute and the index follows", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  dir <- fx_dir()
  cat_dir <- fx_catalog(dir)
  dest <- file.path(dir, "www")
  out  <- sdm_publish(cat_dir, dest, base_url = "https://example.org/stac/")
  expect_equal(out$items$href, "https://example.org/stac/example/items/example-gadus_morhua.json")
  item <- sdm_read(file.path(dest, "example/items/example-gadus_morhua.json"))
  expect_equal(item$assets$data$href, "https://example.org/stac/example/items/gadus_morhua.tif")
  self <- Filter(function(l) l$rel == "self", item$links)
  expect_length(self, 1)
  expect_equal(self[[1]]$href, "https://example.org/stac/example/items/example-gadus_morhua.json")
  # structural links stay relative, so the copy also works from disk
  expect_equal(Filter(function(l) l$rel == "root", item$links)[[1]]$href, "../../catalog.json")
  coll <- sdm_read(file.path(dest, "example/collection.json"))
  expect_equal(coll$assets$items$href, "https://example.org/stac/example/items.parquet")
  expect_equal(coll$assets$items[["file:checksum"]], sdm_checksum(file.path(dest, "example/items.parquet")))
  expect_equal(Filter(function(l) l$rel == "self", sdm_read(file.path(dest, "catalog.json"))$links)[[1]]$href, "https://example.org/stac/catalog.json")
  expect_equal(sdm_read_index(file.path(dest, "example/items.parquet"))[[1]]$assets$data$href, "https://example.org/stac/example/items/gadus_morhua.tif")
  # the source is untouched, the copy is valid, and publishing again does not stack self links
  expect_equal(sdm_read(file.path(cat_dir, "example/items/example-gadus_morhua.json"))$assets$data$href, "./gadus_morhua.tif")
  expect_true(sdm_validate(dest)$ok)
  sdm_publish(dest, file.path(dir, "www2"), base_url = "https://example.org/other")
  again <- sdm_read(file.path(dir, "www2/example/items/example-gadus_morhua.json"))
  expect_equal(sum(vapply(again$links, function(l) l$rel == "self", logical(1))), 1)
  expect_equal(Filter(function(l) l$rel == "self", again$links)[[1]]$href, "https://example.org/other/example/items/example-gadus_morhua.json")
})

test_that("static: a dry run writes nothing; an s3 target is staged and synchronised with aws", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  dir <- fx_dir()
  cat_dir <- fx_catalog(dir)
  out <- sdm_publish(cat_dir, file.path(dir, "www"), dry_run = TRUE)
  expect_true(out$dry_run)
  expect_false(dir.exists(file.path(dir, "www")))
  s3 <- sdm_publish(cat_dir, "s3://example-bucket/stac/", base_url = "https://example.org/stac", dry_run = TRUE)
  expect_match(s3$command, "^aws s3 sync .* 's3://example-bucket/stac' --only-show-errors$")
  expect_equal(s3$items$href, "https://example.org/stac/example/items/example-gadus_morhua.json")
})

# target: a stac api ----
api_handler <- function(existing_collection = FALSE, existing_item = FALSE) {
  function(req) {
    method <- req$method %||% "GET"
    path   <- sub("^https://[^/]+", "", req$url)
    if (method == "GET") return(if (existing_collection) json(list(id = "example")) else json(list(code = "NotFound"), 404L))
    if (method == "POST" && grepl("/items$", path) && existing_item) return(json(list(code = "Conflict"), 409L))
    json(list(ok = TRUE), if (method == "POST") 201L else 200L)
  }
}

test_that("stac api: a new Collection and Item are POSTed with absolute hrefs and no structural links", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  withr::local_envvar(STACSDM_TOKEN = TOKEN)
  log <- mock_api(api_handler())
  out <- sdm_publish(cat_dir, "https://stac.example.org/api/", base_url = "https://example.org/stac")
  expect_equal(calls(log), c("GET /api/collections/example", "POST /api/collections", "POST /api/collections/example/items"))
  expect_equal(out$kind, "api")
  expect_equal(out$items$href, "https://stac.example.org/api/collections/example/items/example-gadus_morhua")
  item <- body_doc(log$reqs[[3]])
  expect_equal(item$id, "example-gadus_morhua")
  expect_equal(item$assets$data$href, "https://example.org/stac/example/items/gadus_morhua.tif")
  expect_equal(item$collection, "example")
  expect_length(item$links, 0)
  expect_true(sdm_validate(item)$ok)
  coll <- body_doc(log$reqs[[2]])
  expect_equal(coll$assets$items$href, "https://example.org/stac/example/items.parquet")
  # the hosted token of the environment is not sent to another server
  expect_true(all(vapply(log$reqs, function(r) is.null(auth_header(r)), logical(1))))
})

test_that("stac api: an existing Collection is PUT, a conflicting Item is PUT, a given token is sent", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  log <- mock_api(api_handler(existing_collection = TRUE, existing_item = TRUE))
  sdm_publish(cat_dir, "https://stac.example.org/api", base_url = "https://example.org/stac", token = "api-token")
  expect_equal(calls(log), c("GET /api/collections/example", "PUT /api/collections/example",
                             "POST /api/collections/example/items", "PUT /api/collections/example/items/example-gadus_morhua"))
  expect_true(all(vapply(log$reqs, function(r) identical(auth_header(r), "Bearer api-token"), logical(1))))
})

test_that("stac api: relative asset hrefs are refused, errors are classed, a dry run sends nothing", {
  skip_if_not_installed("terra")
  skip_if_not_installed("arrow")
  cat_dir <- fx_catalog(fx_dir())
  log <- mock_api(api_handler())
  expect_error(sdm_publish(cat_dir, "https://stac.example.org/api"), "relative href", class = "sdm_relative_href")
  expect_length(log$reqs, 0)
  out <- sdm_publish(cat_dir, "https://stac.example.org/api", base_url = "https://example.org/stac", dry_run = TRUE)
  expect_true(out$dry_run)
  expect_length(log$reqs, 0)
  mock_api(function(req) if ((req$method %||% "GET") == "GET") json(list(), 404L) else json(list(code = "Forbidden", description = "no"), 403L))
  expect_error(sdm_publish(cat_dir, "https://stac.example.org/api", base_url = "https://example.org/stac"),
               "Collection example: HTTP 403", class = "sdm_api_http_403")
})

# over real http ----
# mocked responses skip httr2's retry loop and never build the multipart body, so this runs
# against a local web server that reports back what it received
test_that("over http: a transient failure is retried, and the multipart parts arrive in order", {
  skip_if_not_installed("webfakes")
  skip_on_cran()
  app <- webfakes::new_app()
  app$use(webfakes::mw_multipart())
  app$locals$me_calls <- 0
  app$get("/v1/me", function(req, res) {
    req$app$locals$me_calls <- req$app$locals$me_calls + 1
    if (req$app$locals$me_calls < 3) {
      return(res$set_status(503L)$send_json(list(error = "unavailable"), auto_unbox = TRUE))
    }
    res$send_json(list(user = "example", name = "Example", tier = "free", quota_bytes = 10485760, used_bytes = 0,
                       items = 0, max_item_bytes = 10485760, unlimited = FALSE,
                       calls = req$app$locals$me_calls, auth = req$get_header("Authorization")), auto_unbox = TRUE)
  })
  app$put("/v1/collections/:user/:collection/items/:item", function(req, res) {
    files <- req$files
    res$send_json(list(
      item_id = req$params$item, bytes = 1, used_bytes = 1, quota_bytes = 10485760,
      links   = list(item = "https://example.org/i.json"),
      seen    = list(path = req$path, content_type = req$get_header("Content-Type"), parts = I(names(files)),
                     filenames = I(vapply(files, function(f) f$filename, "")),
                     sizes = I(vapply(files, function(f) length(f$value), 1L)))), auto_unbox = TRUE)
  })
  web <- tryCatch(webfakes::local_app_process(app), error = function(e) NULL)
  skip_if(is.null(web), "no local web server here")
  api <- paste0(sub("/$", "", web$url()), "/v1")

  me <- sdm_me(TOKEN, api)
  expect_equal(me$calls, 3)
  expect_equal(me$auth, paste("Bearer", TOKEN))

  dir <- fx_dir()
  src <- file.path(dir, "src")
  dir.create(src)
  csv <- fx_file(src, "table.csv", "a,b\n1,2\n")
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(data = sdm_asset("https://example.org/sdm/p.tif"), table = sdm_asset(csv, roles = "metadata")))
  out  <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = api)
  seen <- out$responses[["example-gadus_morhua"]]$seen
  expect_equal(seen$path, "/v1/collections/example/example/items/example-gadus_morhua")
  expect_match(seen$content_type, "^multipart/form-data; boundary=")
  expect_equal(unlist(seen$parts), c("item", "collection", "asset:table"))
  expect_equal(unlist(seen$filenames), c("example-gadus_morhua.json", "collection.json", "table.csv"))
  expect_equal(unlist(seen$sizes)[3], 8)
})

# assets that share one file ----
# a table listed once per value column: three assets, one file
fx_shared_catalog <- function(dir, bytes = 600) {
  src <- file.path(dir, "src")
  dir.create(src)
  csv <- fx_file(src, "cells.csv", strrep("a", bytes))
  fx_plain_catalog(file.path(dir, "cat"), list(
    data    = sdm_asset(csv, value_column = "value"),
    data_lo = sdm_asset(csv, roles = "uncertainty", uncertainty_type = "ci_lower", uncertainty_level = 0.95, of = "data", value_column = "lo"),
    data_hi = sdm_asset(csv, roles = "uncertainty", uncertainty_type = "ci_upper", uncertainty_level = 0.95, of = "data", value_column = "hi"),
    remote  = sdm_asset("https://example.org/sdm/p.tif", roles = "predictor", predictor = "depth")))
}

test_that("hosted: a file that several assets share is sent once, under the first of their keys", {
  cat_dir <- fx_shared_catalog(fx_dir())
  item    <- file.path(cat_dir, "example/items/example-gadus_morhua.json")
  expect_length(unique(vapply(sdm_read(item)$assets[1:3], `[[`, "", "href")), 1)
  shared  <- "https://files.example.org/cells.csv"
  log <- mock_api(hosted_handler(put = function(req) json(list(
    item_id = "example-gadus_morhua", bytes = 1, used_bytes = 1024^2 + 1, quota_bytes = 10 * 1024^2,
    links = list(item = "https://stac.example.org/i.json", assets = list(data = shared, data_lo = shared, data_hi = shared))))))
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  put <- log$reqs[[2]]
  expect_named(put$body$data, c("item", "collection", "asset:data"))
  expect_equal(basename(put$body$data[["asset:data"]]$path), "cells.csv")
  # counted once in the estimate, with the item document
  dry <- sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE)
  expect_equal(dry$items$bytes, 600 + file.size(item))
  expect_equal(dry$quota$bytes, 600 + file.size(item) + 2048)
  # the answer names every sharing asset, with the one address
  expect_equal(unlist(out$responses[[1]]$links$assets), c(data = shared, data_lo = shared, data_hi = shared))
})

test_that("hosted: the quota and item-size checks count a shared file once", {
  cat_dir <- fx_shared_catalog(fx_dir(), bytes = 5000)
  once    <- 5000 + file.size(file.path(cat_dir, "example/items/example-gadus_morhua.json"))
  # room for the file once, not three times: the publish goes through
  fits <- utils::modifyList(ME, list(quota_bytes = once + 2048 + 100, used_bytes = 0, max_item_bytes = once + 2048 + 100))
  expect_lt(fits$quota_bytes, 3 * 5000)
  log <- mock_api(hosted_handler(me = fits))
  out <- sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_true(out$quota$ok %||% TRUE)
  expect_equal(sum(grepl("^PUT ", calls(log))), 1)
  expect_true(sdm_publish(cat_dir, "hosted", api = API, dry_run = TRUE)$items$bytes == once)
  # and it is refused when even one copy does not fit
  log <- mock_api(hosted_handler(me = utils::modifyList(fits, list(max_item_bytes = once + 2048 - 1))))
  expect_error(sdm_publish(cat_dir, "hosted", token = TOKEN, api = API), class = "sdm_quota_exceeded")
  expect_false(any(grepl("^PUT ", calls(log))))
})

test_that("hosted: two files are two parts even when their assets look alike", {
  dir <- fx_dir()
  src <- file.path(dir, "src")
  dir.create(src)
  cat_dir <- fx_plain_catalog(file.path(dir, "cat"), list(
    data = sdm_asset(fx_file(src, "a.csv", "a,b\n1,2\n")), se = sdm_asset(fx_file(src, "b.csv", "a,b\n1,2\n"), roles = "uncertainty", uncertainty_type = "se", of = "data")))
  log <- mock_api(hosted_handler())
  sdm_publish(cat_dir, "hosted", token = TOKEN, api = API)
  expect_named(log$reqs[[2]]$body$data, c("item", "collection", "asset:data", "asset:se"))
})

test_that("a folder and a STAC API get a shared file once", {
  dir     <- fx_dir()
  cat_dir <- fx_shared_catalog(dir)
  www     <- file.path(dir, "www")
  out     <- sdm_publish(cat_dir, www, base_url = "https://example.org/stac")
  expect_equal(list.files(file.path(www, "example/items")), c("cells.csv", "example-gadus_morhua.json"))
  expect_equal(out$items$bytes, 600)
  assets <- sdm_read(file.path(www, "example/items/example-gadus_morhua.json"))$assets
  expect_equal(unique(vapply(assets[1:3], `[[`, "", "href")), "https://example.org/stac/example/items/cells.csv")
  # a stac api stores no files: the Item is sent once, with the one address on each asset
  log <- mock_api(function(req) if (identical(req$method %||% "GET", "GET")) json(list(code = "NotFound"), 404L) else json(list(), 201L))
  api <- sdm_publish(cat_dir, "https://stac.example.org", base_url = "https://example.org/stac")
  expect_equal(api$items$bytes, 600)
  posted <- body_doc(log$reqs[[length(log$reqs)]])
  expect_equal(unique(vapply(posted$assets[1:3], `[[`, "", "href")), "https://example.org/stac/example/items/cells.csv")
})

test_that("item_uploads keeps the first key of each shared href, in document order", {
  it <- list(doc = list(assets = list(b = list(href = "./t.csv"), a = list(href = "./t.csv"), c = list(href = "./u.csv"), d = list(href = "./t.csv"))))
  files <- c(b = "/x/t.csv", a = "/x/t.csv", c = "/x/u.csv", d = "/x/t.csv")
  expect_equal(stacsdm4r:::item_uploads(it, files), c(b = "/x/t.csv", c = "/x/u.csv"))
  expect_equal(stacsdm4r:::item_uploads(it, files[0]), files[0])
})
