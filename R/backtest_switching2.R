#' Two-regime switching backtest with immediate signal-driven switching
#'
#' Trades to the offensive (signal = 1) or defensive (signal = 2) weights
#' on a regular rebalance interval, and *immediately* whenever the signal
#' changes. Weights drift buy-and-hold between trades.
#'
#' @param returns xts matrix of daily simple returns (assets in columns)
#' @param W_off, W_def xts of daily target weights, same columns as returns
#' @param signal xts single column, values in {1, 2}
#' @param rebalance "days","weeks","months","quarters","years"
#' @param Rf annual risk-free rate (percent) for the summary table
#' @return list(return, weights, trades, tab)
#'
#' @importFrom PerformanceAnalytics Return.portfolio
#' @importFrom PerformanceAnalytics chart.CumReturns
#' @importFrom PerformanceAnalytics table.AnnualizedReturns
#' @export

backtest_switching2 <- function(returns, W_off, W_def, signal,
                                rebalance = "months", Rf = 0) {

  common <- Reduce(intersect, list(index(returns), index(W_off),
                                   index(W_def), index(signal)))
  R  <- returns[common]
  Wo <- W_off[common]; Wd <- W_def[common]
  sig <- as.numeric(coredata(signal[common]))
  stopifnot(all(sig %in% c(1, 2)))
  dates <- index(R)

  ## target weights for each day, given the regime
  target <- Wo
  target[sig == 2, ] <- Wd[sig == 2, ]

  ## trade calendar: interval endpoints + signal-change days (+ day 1)
  ep     <- dates[xts::endpoints(R, rebalance)]
  ep     <- ep[ep %in% dates]
  change <- c(TRUE, diff(sig) != 0)          # first day = trade, then on flips
  trade_pos <- sort(unique(c(match(ep, dates),
                             which(change))))

  ## simulate
  n <- nrow(R); m <- ncol(R)
  w       <- rep(0, m)                       # start flat
  port    <- numeric(n)
  w_path  <- matrix(NA_real_, n, m, dimnames = list(NULL, colnames(R)))
  traded  <- logical(n)

  for (t in seq_len(n)) {
    if (t %in% trade_pos) {                  # (re)balance at today's close...
      w      <- as.numeric(target[t, ])
      traded[t] <- TRUE
    }
    r_t <- as.numeric(R[t, ])
    port[t]   <- sum(w * r_t)                # ...return accrues on held weights
    w_path[t, ] <- w
    g <- 1 + r_t                             # buy-and-hold drift for tomorrow
    w <- w * g / sum(w * g)
  }

  out_ret <- xts(port, dates)
  colnames(out_ret) <- "Regime"
  perf <- cbind(Regime = out_ret)
  tab  <- PerformanceAnalytics::table.AnnualizedReturns(
    perf, Rf = Rf / 252, scale = 252)
  PerformanceAnalytics::chart.CumReturns(out_ret, wealth.index = TRUE,
                                         legend.loc = "topleft", lwd = 2)

  list(return  = out_ret,
       weights = xts(w_path, dates),
       trades  = dates[traded],
       tab     = tab)
}
