#' eAlpha101: 101 Quantitative Alpha Factors
#'
#' A high-performance toolkit for computing 101 standard quantitative alpha
#' factors for stocks, futures, and multi-asset quantitative research.
#'
#' Powered by eTTR, xts, and data.table for fast rolling and cross-sectional
#' calculations. Seamlessly integrates with eFactor for factor analysis and
#' eBacktest for portfolio backtesting.
#'
#' @keywords quant finance alpha factors multi-asset backtesting
#' @section Dependencies:
#' \itemize{
#'   \item{\strong{eTTR}: Technical indicators (C-accelerated)}
#'   \item{\strong{xts}: Time series infrastructure}
#'   \item{\strong{data.table}: High-performance data manipulation}
#' }
#' @section Author:
#' Yishuo Deng (\email{dengyishuo@163.com})
#' @section License:
#' GPL-3
"_PACKAGE"

#' @import eTTR
#' @importFrom xts xts as.xts
#' @importFrom zoo rollapply
#' @importFrom data.table data.table setDT := frollmean frollsum
#' @importFrom dplyr %>% all_of
#' @importFrom stats sd cor
#' @import runner
#' @import tibble
NULL
