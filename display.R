# ============================================================
# File: display.R -- run this file. Displays data, stats, charts
# Set working directory to this folder first (Session > Set Working Directory)
# ============================================================
source("functions.R")

stocks <- load_stock_data("portfolio.txt")
stats  <- calculate_all(stocks, ma_n = 20)

# ---- Step 7: display utilities ----
show_head <- function(stocks, n = 6) {
  for (s in names(stocks)) { cat("\n=====", s, "=====\n"); print(head(stocks[[s]], n)) }
}
show_quote <- function(stocks) {             # Yahoo-Finance style quote summary
  q <- do.call(rbind, lapply(names(stocks), function(s) {
    d <- stocks[[s]]; l <- nrow(d)
    data.frame(Symbol = s, Last = round(d$Close[l], 2),
               Change = round(d$Close[l] - d$Close[l-1], 2),
               PctChange = round(100 * (d$Close[l] / d$Close[l-1] - 1), 2),
               DayRange = paste(round(d$Low[l],2), "-", round(d$High[l],2)),
               Range52W = paste(round(min(d$Low),2), "-", round(max(d$High),2)),
               Volume = d$Volume[l])
  })); print(q)
}

show_head(stocks)                    # 1. table view
show_quote(stocks)                   # 2. quote summary
print(stats$summary)                 # 3. statistics table
for (s in names(stocks)) View(stocks[[s]], title = s)   # 4. RStudio viewer

# 5. visualizations
for (s in names(stocks)) {
  x <- xts(stocks[[s]][, -1], order.by = stocks[[s]]$Date)
  chartSeries(x, name = s, theme = chartTheme("white"), TA = "addSMA(n=20);addVo()")
  p <- ggplot(stats$per_stock[[s]]$data, aes(Date)) +
    geom_line(aes(y = Close, colour = "Close")) +
    geom_line(aes(y = SMA, colour = "SMA 20")) +
    labs(title = paste(s, "Close vs 20-day SMA"), y = "Price (USD)", colour = "") +
    theme_minimal()
  print(p)
}
barplot(stats$summary$SD, names.arg = stats$summary$Symbol,
        main = "Volatility (SD of Close)", col = "steelblue")
write.csv(stats$summary, "statistics_summary.csv", row.names = FALSE)
