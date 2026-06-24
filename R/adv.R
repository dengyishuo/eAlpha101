#' Compute Average Daily Dollar Volume (adv)
#'
#' Calculate the rolling average of daily dollar volume (close * volume) over a
#' specified window length for each stock. The calculation uses a right-aligned
#' window (including the current day) and fills missing values with NA.
#'
#' @param mkt_data A data frame with columns: code, date, close, volume.
#' @param n Window length (number of days). Default 20.
#' @param close_col Name of the close price column (default "close").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the adv column to the input data.
#'              If FALSE, return only code, date, and adv.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `adv_{n}` (e.g., `adv_20`).
#' @export
#'
#' @examples
#' \dontrun{
#' library(dplyr)
#' df <- data.frame(
#'   code = rep(c("A", "B"), each = 100),
#'   date = rep(seq.Date(Sys.Date() - 99, Sys.Date(), by = "day"), 2),
#'   close = rnorm(200, 100, 10),
#'   volume = rnorm(200, 1e6, 2e5)
#' )
#' mkt_data <- adv(mkt_data, n = 20, append = TRUE)
#' head(df)
#' }
adv <- function(mkt_data,
                n = 20,
                close_col = "close",
                volume_col = "volume",
                append = TRUE,
                output = c("tibble", "data.frame")) {
  output <- match.arg(output)
  n <- floor(n)
  if (n < 1) stop("n must be at least 1")

  # 构建列名
  adv_col <- paste0("adv_", n)

  # 计算美元交易额并滚动平均（右对齐）
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      dollar_vol = .data[[close_col]] * .data[[volume_col]],
      !!adv_col := zoo::rollapply(dollar_vol,
        width = n, FUN = mean,
        fill = NA, align = "right"
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-dollar_vol)

  if (!append) {
    res <- res %>% dplyr::select(code, date, all_of(adv_col))
  }

  if (output == "data.frame") {
    res <- as.data.frame(res)
  } else {
    res <- tibble::as_tibble(res)
  }
  return(res)
}
