# Paging edge cases, mocked at make_api_request(). The 404 bodies are the
# ones the live v4 API returned on 2026-12-06.

vgi_404 <- function(body) {
  rlang::abort(sprintf("API request failed [404]: %s", body),
               class = "vgi_http_error", status = 404L, body = body)
}
body_no_games <- '{"message":"No Games Found","details":{"reason":"No games match the provided game identifiers"}}'
body_bad_ids <- '{"message":"Invalid Request","details":{"reason":"Requested game IDs are not valid VGI IDs"}}'

# Serve `pages` keyed by cursor ("start" for no cursor); a function entry is
# called (to raise). Records each request's query in `log$calls`.
mock_pages <- function(pages, log = new.env()) {
  log$calls <- list()
  testthat::local_mocked_bindings(
    make_api_request = function(endpoint, query_params = list(), ...) {
      log$calls[[length(log$calls) + 1]] <- c(list(endpoint = endpoint), query_params)
      key <- if (is.null(query_params$cursor)) "start" else as.character(query_params$cursor)
      page <- pages[[key]]
      if (is.function(page)) page() else page
    },
    .package = "videogameinsightsR",
    .env = parent.frame()
  )
  log
}

snapshot_rows <- function(ids, ccu) {
  data.frame(vgiId = ids, platform = "steam", externalId = as.character(ids),
             ccuMax = ccu, ccuAvg = ccu / 2, dau = ccu * 3, mau = ccu * 10,
             stringsAsFactors = FALSE)
}

test_that("by-date functions page the whole catalogue when no IDs are given", {
  log <- mock_pages(list(
    start = list(nextCursor = 2L, results = snapshot_rows(1:2, c(10, 500))),
    "2" = list(nextCursor = 4L, results = snapshot_rows(3:4, c(9000, 20))),
    "4" = list(nextCursor = NULL, results = snapshot_rows(5L, 700))
  ))
  ccu <- vgi_concurrent_players_by_date("2026-11-29", auth_token = "test")
  expect_equal(length(log$calls), 3)
  expect_equal(log$calls[[1]]$limit, 1000L)
  expect_equal(nrow(ccu), 5)
  # Ranks cover every page, not just the first.
  expect_equal(ccu$steam_app_id, c(3L, 5L, 2L, 4L, 1L))
  expect_equal(ccu$concurrent_rank, 1:5)

  log$calls <- list()
  # (ids below 1000 trip the stale-data warning)
  top2 <- suppressWarnings(
    vgi_active_players_by_date("2026-11-29", limit = 2, offset = 1, auth_token = "test")
  )
  expect_equal(length(log$calls), 3)
  expect_equal(top2$steam_app_id, c(5L, 2L))
  expect_equal(top2$active_rank, 2:3)
})

test_that("every by-date sibling follows the cursor without IDs", {
  fns <- list(vgi_concurrent_players_by_date, vgi_active_players_by_date, vgi_revenue_by_date,
              vgi_units_sold_by_date, vgi_reviews_by_date, vgi_followers_by_date,
              vgi_wishlists_by_date)
  for (fn in fns) {
    log <- mock_pages(list(
      start = list(nextCursor = 2L, results = snapshot_rows(1:2, c(10, 500))),
      "2" = list(nextCursor = NULL, results = snapshot_rows(3L, 9000))
    ))
    out <- suppressWarnings(fn("2026-11-29", auth_token = "test"))
    expect_equal(length(log$calls), 2)
    expect_setequal(out$steam_app_id, 1:3)
  }
})

test_that("by-date functions make one request when IDs are given", {
  log <- mock_pages(list(
    start = list(nextCursor = 2L, results = snapshot_rows(1:2, c(10, 500)))
  ))
  ccu <- vgi_concurrent_players_by_date("2026-11-29", steam_app_ids = 1:2, auth_token = "test")
  expect_equal(length(log$calls), 1)
  expect_equal(log$calls[[1]]$steamAppIds, "1,2")
  expect_equal(nrow(ccu), 2)
})

test_that("vgi_games_metadata treats the 404 past the last game as an empty final page", {
  meta_rows <- function(ids) data.frame(vgiId = ids, slug = paste0("g", ids), name = paste("Game", ids))
  log <- mock_pages(list(
    start = list(nextCursor = 2L, results = meta_rows(1:2)),
    "2" = list(nextCursor = 3L, results = meta_rows(3L)),
    "3" = function() vgi_404(body_bad_ids)
  ))
  past <- vgi_games_metadata(limit = 1000, cursor = 3, auth_token = "test")
  expect_s3_class(past, "tbl_df")
  expect_equal(nrow(past), 0)
  expect_true(all(c("vgi_id", "slug", "name", "steam_app_id") %in% names(past)))
  expect_null(attr(past, "next_cursor"))

  log$calls <- list()
  all_games <- vgi_games_metadata(limit = 2, all_pages = TRUE, auth_token = "test")
  expect_equal(all_games$vgi_id, 1:3)
  expect_null(attr(all_games, "next_cursor"))
  expect_equal(length(log$calls), 3)
})

test_that("a 404 for explicitly requested metadata IDs is still an error", {
  mock_pages(list(start = function() vgi_404(body_bad_ids), "5" = function() vgi_404(body_bad_ids)))
  expect_error(vgi_games_metadata(steam_app_ids = 999999999, auth_token = "test"),
               class = "vgi_http_error")
  expect_error(vgi_games_metadata(vgi_ids = 999999999, cursor = 5, auth_token = "test"),
               class = "vgi_http_error")
  expect_error(vgi_games_metadata(slugs = "nope", auth_token = "test"), class = "vgi_http_error")
  # No cursor and no IDs: not an end-of-catalogue signal either.
  expect_error(vgi_games_metadata(auth_token = "test"), class = "vgi_http_error")
})

test_that("player-insights pagers return an empty result on the no-games 404", {
  mock_pages(list(start = function() vgi_404(body_no_games), "7" = function() vgi_404(body_no_games)))
  pagers <- list(
    regions = vgi_all_games_regions, top_countries = vgi_all_games_top_countries,
    wishlist_countries = vgi_all_games_wishlist_countries, playtime = vgi_all_games_playtime
  )
  for (nm in names(pagers)) {
    by_ids <- pagers[[nm]](steam_app_ids = c(999999998, 999999999), auth_token = "test")
    by_cursor <- pagers[[nm]](limit = 1000, cursor = 7, auth_token = "test")
    for (out in list(by_ids, by_cursor)) {
      expect_s3_class(out, "tbl_df")
      expect_equal(nrow(out), 0, info = nm)
      expect_true(all(c("vgi_id", "platform", "steam_app_id") %in% names(out)), info = nm)
      expect_null(attr(out, "next_cursor"))
    }
  }
})

test_that("a no-games 404 mid-way through all_pages keeps the pages already fetched", {
  region_rows <- function(ids) {
    out <- data.frame(vgiId = ids, platform = "steam", externalId = as.character(ids))
    out$topRegions <- lapply(ids, function(i) data.frame(regionName = "Europe", percentage = 60))
    out
  }
  log <- mock_pages(list(
    start = list(nextCursor = 2L, results = region_rows(1:2)),
    "2" = function() vgi_404(body_no_games)
  ))
  out <- vgi_all_games_regions(limit = 2, all_pages = TRUE, auth_token = "test")
  expect_equal(sort(out$vgi_id), 1:2)
  expect_equal(out$europe, c(60, 60))
  expect_null(attr(out, "next_cursor"))
  expect_equal(length(log$calls), 2)
})

test_that("other errors are not mistaken for an empty page", {
  mock_pages(list(
    start = function() vgi_404('{"message":"Not Found"}'),
    "3" = function() vgi_404('{"message":"Not Found"}')
  ))
  expect_error(vgi_all_games_regions(auth_token = "test"), class = "vgi_http_error")
  expect_error(vgi_games_metadata(cursor = 3, auth_token = "test"), class = "vgi_http_error")
  expect_error(vgi_publishers_overview(cursor = 3, auth_token = "test"), class = "vgi_http_error")

  # Same bodies under another status are real errors too.
  testthat::local_mocked_bindings(
    make_api_request = function(...) {
      rlang::abort(body_no_games, class = "vgi_http_error", status = 500L)
    },
    .package = "videogameinsightsR"
  )
  expect_error(vgi_all_games_regions(cursor = 3, auth_token = "test"), class = "vgi_http_error")
})

test_that("single-game player-insights wrappers return their empty result for an unknown Steam ID", {
  mock_pages(list(start = function() vgi_404(body_no_games)))
  unknown <- 999999999

  expect_equal(nrow(vgi_top_countries(unknown, auth_token = "test")), 0)
  expect_named(vgi_top_countries(unknown, auth_token = "test"),
               c("country", "country_name", "percentage", "rank"))
  expect_equal(nrow(vgi_top_wishlist_countries(unknown, auth_token = "test")), 0)
  expect_equal(nrow(vgi_top_regions(unknown, auth_token = "test")), 0)

  regions <- vgi_insights_player_regions(unknown, auth_token = "test")
  expect_equal(regions$steam_app_id, 999999999L)
  expect_equal(nrow(regions$regions), 0)

  playtime <- vgi_insights_playtime(unknown, auth_token = "test")
  expect_equal(playtime$steam_app_id, 999999999L)
  expect_true(is.na(playtime$avg_playtime))
  expect_equal(nrow(playtime$playtime_ranges), 0)
})

test_that("single-game player-insights wrappers still raise other errors", {
  mock_pages(list(start = function() vgi_404(body_bad_ids)))
  expect_error(vgi_top_countries(730, auth_token = "test"), class = "vgi_http_error")
  testthat::local_mocked_bindings(
    make_api_request = function(...) {
      rlang::abort(body_no_games, class = "vgi_http_error", status = 500L)
    },
    .package = "videogameinsightsR"
  )
  expect_error(vgi_insights_playtime(730, auth_token = "test"), class = "vgi_http_error")
})

# Answer an ID-filtered request with one steam row per requested ID.
mock_by_ids <- function(respond, log = new.env()) {
  log$calls <- list()
  testthat::local_mocked_bindings(
    make_api_request = function(endpoint, query_params = list(), ...) {
      log$calls[[length(log$calls) + 1]] <- c(list(endpoint = endpoint), query_params)
      key <- intersect(c("steamAppIds", "vgiIds", "slugs"), names(query_params))
      respond(strsplit(query_params[[key]], ",", fixed = TRUE)[[1]])
    },
    .package = "videogameinsightsR",
    .env = parent.frame()
  )
  log
}

test_that("a long ID list is split across requests and ranked over the union", {
  ids <- 2000001:2000010
  log <- mock_by_ids(function(asked) {
    asked <- as.integer(asked)
    list(nextCursor = max(asked), results = snapshot_rows(asked, asked - 2000000))
  })
  withr::local_options(vgi.max_id_chars = 31)   # four 7-digit IDs per request

  ccu <- vgi_concurrent_players_by_date("2026-11-29", steam_app_ids = ids, auth_token = "test")
  expect_equal(length(log$calls), 3)
  asked <- unlist(lapply(log$calls, function(q) strsplit(q$steamAppIds, ",")[[1]]))
  expect_equal(as.integer(asked), ids)
  expect_true(all(vapply(log$calls, function(q) is.null(q$cursor), logical(1))))
  expect_equal(ccu$steam_app_id, rev(ids))
  expect_equal(ccu$concurrent_rank, 1:10)

  log$calls <- list()
  snap <- vgi_historical_data_by_date("2026-11-29", steam_app_ids = ids, auth_token = "test")
  expect_equal(length(log$calls), 3)
  expect_setequal(snap$steam_app_id, ids)
  expect_null(attr(snap, "next_cursor"))
})

test_that("a short ID list is still one request and keeps its cursor", {
  log <- mock_by_ids(function(asked) {
    asked <- as.integer(asked)
    list(nextCursor = max(asked), results = snapshot_rows(asked, asked))
  })
  snap <- vgi_historical_data_by_date("2026-11-29", steam_app_ids = 2000001:2000010, auth_token = "test")
  expect_equal(length(log$calls), 1)
  expect_equal(nrow(snap), 10)
  expect_equal(attr(snap, "next_cursor"), 2000010)
})

test_that("a split metadata list tolerates a chunk of unknown IDs but not a list of them", {
  known <- 2000001:2000004
  log <- mock_by_ids(function(asked) {
    hit <- intersect(as.integer(asked), known)
    if (length(hit) == 0) vgi_404(body_bad_ids)
    list(nextCursor = max(hit), results = data.frame(vgiId = hit, slug = paste0("g", hit), name = "Game"))
  })
  withr::local_options(vgi.max_id_chars = 31)

  mixed <- vgi_games_metadata(vgi_ids = c(known, 9000001:9000004), auth_token = "test")
  expect_equal(length(log$calls), 2)
  expect_equal(sort(mixed$vgi_id), known)

  expect_error(vgi_games_metadata(vgi_ids = 9000001:9000008, auth_token = "test"),
               class = "vgi_http_error")
})

test_that("company endpoints do not split their ID filters", {
  log <- mock_by_ids(function(asked) list(nextCursor = NULL, results = data.frame()))
  withr::local_options(vgi.max_id_chars = 31)
  vgi_publishers_overview(vgi_ids = 2000001:2000010, auth_token = "test")
  expect_equal(length(log$calls), 1)
})
