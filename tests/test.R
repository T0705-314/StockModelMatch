# Offline tests: no account, market-data files, or API calls.
source("R/tune.R", encoding = "UTF-8")
report <- audit_thesis(tempfile("audit-"))
stopifnot(sum(report$detail$hit) == 9, sum(report$detail$tied_best) == 1,
          abs(mean(report$detail$chosen_accuracy) - .66) < 1e-12,
          abs(mean(report$detail$LR) - .66242) < 1e-12,
          abs(mean(report$detail$oracle) - .6703133333) < 1e-8,
          all(report$selection$wins == c(23, 3, 14)),
          all(report$index$accuracy_delta_pp == c(8.18, 6.37, -3.64)))
stopifnot(vote(c("RF", "LR", "LR")) == "LR", vote(c("XGB", "LR", "RF")) == "XGB",
          metrics(c(1, 0, 0, 1), c(.9, .2, .3, .7))[["auc"]] == 1,
          metrics(c(1, 0), c(.4, .4))[["auc"]] == .5,
          is.na(metrics(c(0, 0), c(.3, .7))[["auc"]]),
          nrow(parameter_grid("XGB")) == 144, nrow(parameter_grid("RF")) == 30,
          nrow(parameter_grid("LR")) == 110)
failed <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
stopifnot(failed(match_rows("unknown", universe)),
          failed(match_rows("000009.SZ", rbind(universe, universe[2, ]))))
# Scaling before fitting is required for the stock replay. Test-only extremes
# must not affect the fitted scale. The MA levels and signs must remain unchanged.
toy <- data.frame(MA5 = 1:5, price_ma20_cross = c(-1, 0, 1, 1, -1),
                  K = c(1, 2, 3, 40, 500), J = rep(9, 5))
scaled <- scale_stock(toy, 1:3)
stopifnot(identical(toy[1:2], scaled[1:2]), all(scaled$K == c(-1, 0, 1, 38, 498)),
          all(scaled$J == 0))
set.seed(7)
pts <- data.frame(ts_code = letters[1:14], matrix(rnorm(140), ncol = 10))
proto <- data.frame(ts_code = letters[1:9], model = rep(models, each = 3))
targets <- letters[10:14]
a <- recommend(proto, pts, targets, "temporal")
b <- recommend(proto, pts[14:1, ], targets, "temporal")
stopifnot(identical(a, b), all(a$recommended %in% models),
          failed(recommend(proto, pts, "a", "temporal")))
message("PASS: reference figures, keyed joins, AUC, rankings, voting and tuning grid")

packages <- c("TTR", "zoo", "randomForest", "xgboost", "glmnet", "MASS")
if (all(vapply(packages, requireNamespace, logical(1), quietly = TRUE))) {
  set.seed(42)
  close <- 100 * cumprod(exp(rnorm(617, 0, .02)))
  prev <- c(100, head(close, -1))
  raw <- data.frame(ts_code = "000009.SZ", trade_date = seq_along(close),
                    open = prev, high = pmax(close, prev) * 1.01, low = pmin(close, prev) * .99,
                    close = close, pre_close = prev, change = close - prev,
                    pct_chg = (close - prev) / prev * 100, vol = runif(617, 1000, 2000),
                    amount = runif(617, 5e3, 9e3))
  x <- prepare(raw)
  old <- prepare(raw, TRUE)
  split <- time_split(x, x$day[441])
  stopifnot(identical(dim(x$x), c(550L, 51L)), identical(names(x$x), spec$feature),
            identical(old$x$MACD, old$x$MACD_diff), !identical(x$x$MACD, x$x$MACD_diff),
            identical(old$y, prepare(raw, TRUE)$y),
            length(split$train) == 439L, length(split$test) == 110L,
            max(x$label_day[split$train]) < min(x$day[split$test]),
            length(legacy_split(old, FALSE)$train) == 440L)
  # Perturbing the future cannot alter a past predictor, nor any usable training label.
  changed <- raw
  changed$close[501:617] <- 1.01 * changed$close[501:617]
  extra <- prepare(changed)
  stopifnot(identical(x$x[1:440, ], extra$x[1:440, ]),
            identical(x$y[1:439], extra$y[1:439]),
            all(x$y == as.integer((raw$pct_chg[59:608] + raw$pct_chg[60:609] +
                    raw$pct_chg[61:610]) / 3 < 2 & close[62:611] > close[61:610])))
  development <- temporal_split(x, x$day, TRUE)
  stopifnot(length(development$train) == 351, length(development$test) == 87,
            max(x$label_day[development$test]) < min(x$day[split$test]))
  old_fit <- evaluate(old, legacy_split(old, FALSE), "legacy", "000009.SZ")
  stopifnot(all(old_fit$detail$n_train == 440L), all(old_fit$detail$n_test == 110L),
            all(old_fit$detail$features == c(41, 35, 11)))
  csv_path <- tempfile(fileext = ".csv")
  excel_csv(data.frame(ts_code = "000009.SZ", name = "中国宝安"), csv_path)
  back <- read.csv(csv_path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  stopifnot(back$name == "中国宝安", back$ts_code == "000009.SZ")
  fit <- evaluate(x, split, "temporal", "000009.SZ")
  stopifnot(nrow(fit$detail) == 3, all(is.finite(fit$detail$accuracy)))
  grids <- setNames(lapply(models, function(m) head(parameter_grid(m), 1)), models)
  tuned <- tune_index(x, tempfile("tuning-"), grids)
  stopifnot(nrow(tuned) == 6L, all(tuned$features >= 2 & tuned$features <= 51))
  message("PASS: 51 predictors, labels, time boundaries, three model fits and fold-wise tuning")
} else {
  message("SKIP: model tests need packages from scripts/install.R")
}
