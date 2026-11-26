# ============================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary)
# File: functions.R  -- utility functions to load data & compute stats
# ============================================================

# ---- Step 3: install / load packages ----
required_pkgs <- c("quantmod", "TTR", "xts", "zoo", "ggplot2")
for (p in required_pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}

# ---- Step 5: read portfolio.txt and import stock data ----
load_stock_data <- function(file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to   = Sys.Date()) {
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- toupper(symbols[symbols != ""])
  stocks <- list()
  for (s in symbols) {
    message("Downloading ", s, " ...")
    res <- tryCatch(
      getSymbols(s, src = "yahoo", from = from, to = to, auto.assign = FALSE),
      error = function(e) { warning("Failed: ", s, " - ", e$message); NULL })
    if (!is.null(res)) {
      df <- data.frame(Date = index(res), coredata(res))
      colnames(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
      stocks[[s]] <- df              # one separate data frame per symbol
    }
  }
  stocks
}

# ---- helper: statistical mode (base R has no mode function) ----
stat_mode <- function(x) {
  x <- round(x[!is.na(x)], 2)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# ---- Step 6: compute statistics for one stock data frame ----
calculate_statistics <- function(df, ma_n = 20) {
  close <- df$Close
  df$SMA <- TTR::SMA(close, n = ma_n)      # moving average column
  summary_tbl <- data.frame(
    Mean      = mean(close, na.rm = TRUE),
    Median    = median(close, na.rm = TRUE),
    Mode      = stat_mode(close),
    SD        = sd(close, na.rm = TRUE),
    Min       = min(close, na.rm = TRUE),
    Max       = max(close, na.rm = TRUE),
    Last_SMA  = tail(na.omit(df$SMA), 1)
  )
  list(data = df, summary = summary_tbl)
}

# apply to all stocks -> structured list + combined data frame
calculate_all <- function(stocks, ma_n = 20) {
  res <- lapply(stocks, calculate_statistics, ma_n = ma_n)
  combined <- do.call(rbind, lapply(names(res), function(s)
    cbind(Symbol = s, res[[s]]$summary)))
  list(per_stock = res, summary = combined)
}
