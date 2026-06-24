#' Simulated Multi-Stock Panel Data for Alpha Factor Development
#'
#' A simulated daily panel dataset for 50 stocks over 500 trading days
#' (2010-01-01 to 2011-12-01). Designed to demonstrate all 101 WorldQuant
#' Alpha factor functions without requiring real market data.
#'
#' @name alpha_sim_data
#' @docType data
#' @format A data frame with 25000 rows (50 stocks x 500 days) and 12 variables:
#' \describe{
#'   \item{code}{Stock code (character), e.g. "STK0001".}
#'   \item{date}{Trading date (Date).}
#'   \item{open}{Opening price (numeric).}
#'   \item{high}{Intraday high price (numeric).}
#'   \item{low}{Intraday low price (numeric).}
#'   \item{close}{Closing price (numeric).}
#'   \item{volume}{Trading volume in shares (numeric).}
#'   \item{vwap}{Volume-weighted average price (numeric).}
#'   \item{returns}{Daily simple return: (close - lag(close)) / lag(close) (numeric).}
#'   \item{adv20}{20-day average daily volume, rolling (numeric).}
#'   \item{IndClass}{Industry classification (character): SectorA through SectorE.}
#'   \item{cap}{Market capitalisation in CNY (numeric).}
#' }
#' @usage data(alpha_sim_data)
#' @examples
#' data(alpha_sim_data)
#' str(alpha_sim_data)
#' head(alpha_sim_data)
#' table(alpha_sim_data$IndClass)
NULL
