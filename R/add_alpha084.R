#' Add Alpha #084 Factor
#'
#' @title Add Alpha #084 Factor
#'
#' @description
#' Alpha 084 measures the signed power of the time-series rank of vwap's
#' distance below its recent maximum, raised to the power of the 5-day price
#' change, capturing momentum in relative vwap positioning.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param close_col Name of the close price column (default "close").
#' @param vwap_col Name of the vwap column (default "vwap").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha084.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha084}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha084(alpha_sim_data)
add_alpha084 <- function(mkt_data,
                         close_col = "close",
                         vwap_col  = "vwap",
                         append    = TRUE,
                         output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mx_vw15 = ts_max(.data[[vwap_col]], 15),
      .diff84  = .data[[vwap_col]] - .mx_vw15,
      .tsr84   = ts_rank(.diff84, 21),
      .dc5     = delta(.data[[close_col]], 5),
      alpha084 = signed_power(.tsr84, .dc5)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mx_vw15, -.diff84, -.tsr84, -.dc5)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha084)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
