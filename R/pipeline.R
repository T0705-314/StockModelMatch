run_experiment <- function(mode, base = "results", stocks_only = FALSE) {
  stopifnot(mode %in% c("legacy", "temporal"))
  require_packages(c("TTR", "zoo", "randomForest", "xgboost", "glmnet", "MASS"))
  out <- file.path(base, if (stocks_only) paste0(mode, "_stocks") else mode)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  legacy <- mode == "legacy"
  by_symbol <- list()
  profiles <- list()
  symbol_index <- universe$ts_code[universe$pool == "index"]
  assets <- universe
  if (stocks_only) {
    assets <- assets[assets$pool != "index", ]
    dates <- sort(unique(unlist(lapply(assets$ts_code, function(id) bars(id)$trade_date))))
    calendar <- dates[61:(length(dates) - 7)]
  } else {
    index <- prepare(bars(symbol_index), legacy)
    calendar <- index$day
  }
  stopifnot(length(calendar) == 550L)
  cutoff <- calendar[441]
  inner_start <- calendar[353]
  inner_end <- calendar[439]
  for (i in seq_len(nrow(assets))) {
    id <- assets$ts_code[i]
    pool <- assets$pool[i]
    raw <- bars(id)
    sample <- if (pool == "index") index else prepare(raw, legacy)
    if (legacy) {
      split <- legacy_split(sample, pool == "index")
      # Script 5 removed the first 60 and last 7 rows in API (descending) order.
      history <- raw[8:(nrow(raw) - 60L), , drop = FALSE]
    } else {
      # Development stocks produce labels before the outer test window starts.
      if (pool == "selection") {
        split <- time_split(sample, inner_start, inner_end)
        split$test <- split$test[sample$label_day[split$test] < cutoff]
        stopifnot(length(split$test) >= 10L, all(sample$label_day[split$test] < cutoff))
      } else {
        split <- time_split(sample, cutoff)
      }
      history <- sample$raw[sample$day < cutoff, , drop = FALSE]
      stopifnot(max(history$trade_date) < cutoff)
    }
    if (pool != "index") profiles[[id]] <- profile_stock(history)
    by_symbol[[id]] <- evaluate(sample, split, mode, id, pool == "index")
    if (i %% 10 == 0 || i == 1 || i == nrow(assets)) {
      message(sprintf("[%s] %02d/%02d evaluated", mode, i, nrow(assets)))
    }
  }
  detail <- do.call(rbind, lapply(by_symbol, "[[", "detail"))
  scores <- do.call(rbind, lapply(by_symbol, "[[", "scores"))
  profiles <- do.call(rbind, profiles)
  selection <- rank_scores(match_rows(universe$ts_code[universe$pool == "selection"], scores))
  targets <- universe$ts_code[universe$pool == "validation"]
  validation <- rank_scores(match_rows(targets, scores))
  write_table(detail, file.path(out, "model_metrics.csv"))
  write_table(selection, file.path(out, "selection.csv"))
  write_table(profiles, file.path(out, "profiles.csv"))
  if (legacy) {
    # The fixed list was hard-coded in script 5. It does not contain test decisions.
    proto <- read_table("reference/prototypes.csv")
  } else {
    proto <- select_prototypes(selection)
  }
  predictions <- recommend(proto, profiles, targets, mode)
  stopifnot(identical(predictions$ts_code, validation$ts_code))
  validation <- cbind(validation, predictions[, -1])
  validation$chosen_accuracy <- chosen_scores(validation, validation$recommended)
  validation$hit <- validation$chosen_accuracy == apply(validation[, models], 1, max)
  summary <- score_summary(validation, validation$recommended)
  majority <- validation$majority
  summary <- rbind(summary, data.frame(strategy = "majority", mean_accuracy = mean(majority),
                                      sd = sd(majority), min = min(majority), max = max(majority)))
  write_table(proto, file.path(out, "prototypes.csv"))
  write_table(validation, file.path(out, "validation.csv"))
  write_table(summary, file.path(out, "summary.csv"))
  message(sprintf("[%s] recommended %.3f%%, hits %d/%d", mode,
                  100 * mean(validation$chosen_accuracy), sum(validation$hit), nrow(validation)))
  if (legacy) {
    original <- rbind(read_table("reference/selection.csv")[, c("ts_code", models)],
                      read_table("reference/validation.csv")[, c("ts_code", models)])
    actual <- match_rows(original$ts_code, scores)
    delta <- round(round(as.matrix(actual[, models]), 4) - as.matrix(original[, models]), 4)
    write_table(data.frame(ts_code = original$ts_code, delta), file.path(out, "delta_vs_paper.csv"))
    message(sprintf("Stock accuracy values matching the thesis at 4 decimals: %d/%d",
                    sum(delta == 0), length(delta)))
  }
  versions <- c("TTR", "zoo", "randomForest", "xgboost", "glmnet", "MASS")
  writeLines(c(R.version.string, vapply(versions, function(p) {
    paste(p, as.character(packageVersion(p)))
  }, character(1))), file.path(out, "versions.txt"))
  invisible(list(stock = validation, summary = summary, metrics = detail))
}
