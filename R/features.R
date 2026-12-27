# No "lead" values are stored in the predictor matrix.
lag_by <- function(x, k = 1L) c(rep(NA_real_, k), head(x, -k))
lead_by <- function(x, k = 1L) c(tail(x, -k), rep(NA_real_, k))

read_quotes <- function(symbol, folder = "data/raw") {
  archive <- getOption("newenergy.quotes")
  if (is.null(archive)) {
    path <- file.path(folder, paste0(symbol, ".csv"))
    if (symbol == "399808.SZ" && !file.exists(path) && folder == "data/raw") {
      path <- "data/csi/399808.SZ.csv"
      if (file.exists(path)) message("Index source: CSI (rounded prices)")
    }
    if (!file.exists(path)) stop("Missing ", symbol, ". Run python scripts/download.py first.")
    x <- read_table(path)
  } else {
    x <- archive[[symbol]]
    if (is.null(x)) stop("Missing ticker in merged CSV: ", symbol)
  }
  fields <- c("ts_code", "trade_date", "open", "high", "low", "close", "pre_close",
              "change", "pct_chg", "vol", "amount")
  stopifnot(all(fields %in% names(x)), all(x$ts_code == symbol), !anyNA(x[fields]),
            !anyDuplicated(x$trade_date), !is.unsorted(x$trade_date), all(x$close > 0))
  stopifnot(all(is.finite(as.matrix(x[fields[-1L]]))), all(x$vol >= 0), all(x$amount >= 0),
            all(x$low > 0), all(x$pre_close > 0), all(x$low <= pmin(x$open, x$close)),
            all(x$high >= pmax(x$open, x$close)))
  x[, fields]
}

bars <- function(symbol, folder = "data/raw") {
  x <- read_quotes(symbol, folder)
  # Truncate the additional index observations before computing anything.
  x <- x[x$trade_date >= 20230703 & x$trade_date <= 20260114, , drop = FALSE]
  if (nrow(x) < 170L) stop("Not enough observations for ", symbol)
  x
}

safe_ratio <- function(num, denom, neutral = 0) {
  ifelse(denom == 0, neutral, num / denom)
}

make_features <- function(x, legacy = FALSE) {
  stopifnot(nrow(x) > 67, !is.unsorted(x$trade_date), !anyDuplicated(x$trade_date))
  p <- x$close
  v <- x$vol
  f <- list()
  for (k in c(5, 10, 20, 60)) {
    ma <- as.numeric(TTR::SMA(p, k))
    f[[paste0("MA", k)]] <- ma
    f[[paste0("price_ma", k, "_cross")]] <- sign(p - ma)
    f[[paste0("price_position_ma", k)]] <- (p - ma) / ma * 100
  }
  for (k in c(1, 3, 5, 10)) {
    f[[sprintf("price_momentum_%dd", k)]] <-
      if (k == 1) x$pct_chg else (p / lag_by(p, k) - 1) * 100
    f[[sprintf("price_change_%dd", k)]] <- if (k == 1) x$change else p - lag_by(p, k)
  }
  f$amplitude <- (x$high - x$low) / x$pre_close * 100
  bb <- TTR::BBands(p, n = 20, sd = 2)
  f$BB_upper <- bb[, "up"]
  f$BB_middle <- bb[, "mavg"]
  f$BB_lower <- bb[, "dn"]
  width <- f$BB_upper - f$BB_lower
  f$BB_width <- width / f$BB_middle * 100
  f$price_bb_position <- 100 * safe_ratio(p - f$BB_lower, width, 0.5)
  f$ATR <- TTR::ATR(x[, c("high", "low", "close")], n = 14)[, "atr"]
  for (k in c(5, 10, 20)) {
    f[[paste0("ATR_", k)]] <- TTR::SMA(f$ATR, k)
    f[[paste0("VOL_MA", k)]] <- TTR::SMA(v, k)
    f[[sprintf("volatility_%dd", k)]] <- zoo::rollapplyr(x$pct_chg, k, sd, fill = NA) * sqrt(252)
    if (k == 20) next
    ratio <- safe_ratio(v, lag_by(f[[paste0("VOL_MA", k)]]), 1)
    f[[sprintf("volume_trend_%dd", k)]] <- ratio - 1
    f[[sprintf("volume_ratio_%dd", k)]] <- ratio
    f[[sprintf("volume_price_corr_%dd", k)]] <- zoo::rollapplyr(
      cbind(p, v), k, function(w) {
        if (sd(w[, 1]) == 0 || sd(w[, 2]) == 0) 0 else cor(w[, 1], w[, 2])
      }, by.column = FALSE, fill = NA)
  }
  for (k in c(6, 12, 24)) f[[paste0("RSI_", k)]] <- TTR::RSI(p, n = k)
  macd <- TTR::MACD(p, nFast = 12, nSlow = 26, nSig = 9)
  f$MACD_dea <- macd[, "signal"]
  # The original scripts stored the histogram in two columns. Keep that in legacy mode.
  f$MACD <- macd[, "macd"] - f$MACD_dea
  f$MACD_diff <- if (legacy) f$MACD else macd[, "macd"]
  lower <- TTR::runMin(x$low, 14)
  f$K <- TTR::SMA(100 * safe_ratio(p - lower, TTR::runMax(x$high, 14) - lower, 0.5), 3)
  f$D <- TTR::SMA(f$K, 3)
  f$J <- 3 * f$K - 2 * f$D
  stopifnot(setequal(names(f), spec$feature))
  as.data.frame(lapply(f[spec$feature], as.numeric), check.names = FALSE)
}

make_labels <- function(x, f, legacy = FALSE) {
  recent <- (x$pct_chg + lag_by(x$pct_chg) + lag_by(x$pct_chg, 2)) / 3
  if (!legacy) return(as.integer(recent < 2 & lead_by(x$close) > x$close))
  # These are unnormalised weights in the archived code. This target partly
  # depends on same-day predictors, so legacy accuracy is descriptive only.
  recent[1:2] <- c(x$pct_chg[1], sum(x$pct_chg[1:2])) / 3
  candidates <- cbind(recent < 2 & lead_by(x$close, 2) > lead_by(x$close),
                      f$price_ma5_cross > 0, f$price_ma10_cross > 0,
                      f$price_ma20_cross > 0, f$price_ma60_cross > 0)
  set.seed(123)
  vapply(seq_len(nrow(x)), function(i) {
    as.integer(sample(candidates[i, ], 1, prob = c(.5, .15, .125, .15, .125)))
  }, integer(1))
}

prepare <- function(raw, legacy = FALSE) {
  f <- make_features(raw, legacy)
  y <- make_labels(raw, f, legacy)
  keep <- seq.int(61L, nrow(raw) - 7L)
  x <- f[keep, , drop = FALSE]
  if (any(!is.finite(as.matrix(x))) || anyNA(y[keep])) stop("Nonfinite inputs after warm-up")
  list(x = x, y = y[keep], day = raw$trade_date[keep], label_day = raw$trade_date[keep + 1L],
       raw = raw[keep, , drop = FALSE])
}
