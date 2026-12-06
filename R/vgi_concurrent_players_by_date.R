#' Get Concurrent Players Data by Date
#'
#' Retrieve concurrent player counts for all games on a specific date,
#' providing a snapshot of active player engagement across the market.
#'
#' @param date Character string or Date. The date for which to retrieve data
#'   in "YYYY-MM-DD" format.
#' @param steam_app_ids Numeric vector. Optional Steam App IDs to filter results.
#'   If not provided, the whole catalogue is fetched by following the API
#'   cursor (1,000 games per request, a few hundred requests), so ranks cover
#'   every game with data on that date.
#' @param auth_token Character string. Your VGI API authentication token.
#'   Defaults to the VGI_AUTH_TOKEN environment variable.
#' @param headers List. Optional custom headers to include in the API request.
#'
#' @return A data frame with columns:
#' \describe{
#'   \item{steamAppId}{Integer. The Steam App ID}
#'   \item{date}{Character. The date of the data}
#'   \item{peakConcurrent}{Integer. Peak concurrent players on this date}
#'   \item{avgConcurrent}{Integer. Average concurrent players on this date}
#'   \item{concurrentRank}{Integer. Rank by peak concurrent players}
#' }
#'
#' @details
#' Concurrent player data is one of the most important engagement metrics:
#' \itemize{
#'   \item Real-time indicator of game health
#'   \item Direct measure of active player base
#'   \item Useful for identifying trending games
#'   \item Critical for multiplayer game analysis
#'   \item Key metric for seasonal event planning
#' }
#' 
#' Peak concurrent typically occurs during prime gaming hours,
#' while average provides a more stable engagement metric.
#'
#' @export
#' @examples
#' \dontrun{
#' # Get concurrent player data
#' ccu_data <- vgi_concurrent_players_by_date("2024-01-15")
#' 
#' # Top 20 games by concurrent players
#' top_ccu <- head(ccu_data, 20)
#' cat("Top 20 games by peak concurrent players:\n")
#' print(top_ccu[, c("steamAppId", "peakConcurrent", "avgConcurrent")])
#' 
#' # Calculate peak-to-average ratio (indicates play pattern)
#' ccu_data$peak_avg_ratio <- ccu_data$peakConcurrent / 
#'                           (ccu_data$avgConcurrent + 1)
#' 
#' # Games with spiky play patterns (high peak/avg ratio)
#' spiky_games <- ccu_data[ccu_data$peak_avg_ratio > 3 & 
#'                         ccu_data$peakConcurrent > 1000, ]
#' cat("Games with concentrated play times:", nrow(spiky_games), "\n")
#' 
#' # Compare weekend vs weekday
#' is_weekend <- weekdays(as.Date("2024-01-15")) %in% c("Saturday", "Sunday")
#' if (!is_weekend) {
#'   # Get previous weekend data
#'   last_saturday <- as.Date("2024-01-15") - 
#'                   ((as.numeric(format(as.Date("2024-01-15"), "%w")) + 1) %% 7)
#'   weekend_ccu <- vgi_concurrent_players_by_date(as.character(last_saturday))
#'   
#'   comparison <- merge(ccu_data, weekend_ccu,
#'                      by = "steamAppId",
#'                      suffixes = c("_weekday", "_weekend"))
#'   
#'   # Calculate weekend boost
#'   comparison$weekend_boost <- (comparison$peakConcurrent_weekend - 
#'                               comparison$peakConcurrent_weekday) / 
#'                              comparison$peakConcurrent_weekday * 100
#'   
#'   # Games with biggest weekend boost
#'   weekend_games <- comparison[comparison$weekend_boost > 50 & 
#'                              comparison$peakConcurrent_weekday > 500, ]
#'   cat("Games with >50% weekend boost:", nrow(weekend_games), "\n")
#' }
#' 
#' # Analyze player concentration
#' total_players <- sum(ccu_data$peakConcurrent)
#' top_10_players <- sum(head(ccu_data$peakConcurrent, 10))
#' concentration <- (top_10_players / total_players) * 100
#' 
#' cat(sprintf("Top 10 games account for %.1f%% of all concurrent players\n", 
#'             concentration))
#' 
#' # Distribution analysis
#' hist(log10(ccu_data$peakConcurrent + 1),
#'      breaks = 40,
#'      main = "Distribution of Peak Concurrent Players (log scale)",
#'      xlab = "Log10(Peak CCU + 1)",
#'      col = "orange")
#' 
#' # Find multiplayer vs single-player patterns
#' # (Multiplayer games typically have higher avg/peak ratios)
#' ccu_data$avg_peak_ratio <- ccu_data$avgConcurrent / 
#'                           (ccu_data$peakConcurrent + 1)
#' likely_multiplayer <- ccu_data[ccu_data$avg_peak_ratio > 0.6 & 
#'                               ccu_data$peakConcurrent > 1000, ]
#' cat("Likely multiplayer games (high avg/peak):", nrow(likely_multiplayer), "\n")
#' }
vgi_concurrent_players_by_date <- function(date,
                                          steam_app_ids = NULL,
                                          auth_token = Sys.getenv("VGI_AUTH_TOKEN"),
                                          headers = list()) {
  
  # Validate and format date
  formatted_date <- format_date(date)
  
  steam_app_ids <- if (is.null(steam_app_ids)) NULL else as.numeric(steam_app_ids)
  fetch_limit <- if (is.null(steam_app_ids)) 1000 else min(1000, max(50, length(steam_app_ids) * 5))

  result <- .vgi_historical_results(
    date = formatted_date,
    steam_app_ids = steam_app_ids,
    limit = fetch_limit,
    all_pages = is.null(steam_app_ids),
    auth_token = auth_token,
    headers = headers
  )

  if (!is.data.frame(result) || nrow(result) == 0) {
    return(.vgi_clean_names(tibble::tibble(
      steamAppId = integer(),
      date = character(),
      peakConcurrent = integer(),
      avgConcurrent = integer(),
      concurrentRank = integer(),

    )))
  }

  if ("platform" %in% names(result)) {
    result <- result[result$platform == "steam", , drop = FALSE]
  }

  df <- tibble::tibble(
    steamAppId = as.integer(result$externalId %||% NA),
    date = formatted_date,
    peakConcurrent = as.integer(result$ccuMax %||% NA),
    avgConcurrent = as.integer(result$ccuAvg %||% NA),

  )
  df <- df[!is.na(df$steamAppId), , drop = FALSE]
  if (nrow(df) == 0) {
    return(.vgi_clean_names(tibble::tibble(
      steamAppId = integer(),
      date = character(),
      peakConcurrent = integer(),
      avgConcurrent = integer(),
      concurrentRank = integer(),

    )))
  }

  df <- df[order(-df$peakConcurrent), , drop = FALSE]
  df$concurrentRank <- seq_len(nrow(df))
  .vgi_clean_names(df)
}
