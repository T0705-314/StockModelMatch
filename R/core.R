# Paths are relative to the project root. run.R establishes the working directory.
read_table <- function(path) {
  read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
}

write_table <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write.csv(x, path, row.names = FALSE, fileEncoding = "UTF-8", na = "")
}

require_packages <- function(packages) {
  missing <- Filter(function(p) !requireNamespace(p, quietly = TRUE), packages)
  if (length(missing)) stop("Missing R packages: ", paste(missing, collapse = ", "),
                            ". Run Rscript --vanilla scripts/install.R")
}

models <- c("RF", "XGB", "LR")
universe <- read_table("config/universe.csv")
spec <- read_table("config/features.csv")
feature_sets <- setNames(lapply(models, function(m) {
  spec$feature[order(spec[[m]], na.last = NA)]
}), models)
stopifnot(nrow(universe) == 56L, !anyDuplicated(universe$ts_code),
          sum(universe$pool == "index") == 1, sum(universe$pool == "selection") == 40,
          sum(universe$pool == "validation") == 15, nrow(spec) == 51L,
          !anyDuplicated(spec$feature), lengths(feature_sets) == c(41, 35, 11))

# Always join on the ticker; never align separate data sources by row number.
match_rows <- function(ids, frame) {
  if (anyDuplicated(frame$ts_code) || anyNA(ids) || anyNA(frame$ts_code)) {
    stop("Invalid or duplicate identifiers")
  }
  pos <- match(ids, frame$ts_code)
  if (anyNA(pos)) stop("Missing symbol: ", paste(ids[is.na(pos)], collapse = ", "))
  frame[pos, , drop = FALSE]
}

chosen_scores <- function(scores, labels) {
  stopifnot(length(labels) == nrow(scores), all(labels %in% models))
  as.matrix(scores[, models])[cbind(seq_len(nrow(scores)), match(labels, models))]
}

score_summary <- function(scores, recommended) {
  values <- cbind(scores[, models], KNN = chosen_scores(scores, recommended),
                  oracle = apply(scores[, models], 1, max))
  data.frame(strategy = names(values), mean_accuracy = colMeans(values),
             sd = vapply(values, sd, numeric(1)), min = vapply(values, min, numeric(1)),
             max = vapply(values, max, numeric(1)), row.names = NULL)
}

# Preserve recorded tie labels in the thesis. For new runs, break ties by model order.
rank_scores <- function(scores) {
  m <- as.matrix(scores[, models])
  stopifnot(all(is.finite(m)), all(m >= 0 & m <= 1))
  scores$best <- models[max.col(m, ties.method = "first")]
  scores$gap <- apply(m, 1, function(x) -diff(sort(x, decreasing = TRUE)[1:2]))
  scores
}

select_prototypes <- function(scores, per_model = 3L) {
  ranked <- rank_scores(scores)
  groups <- lapply(c("LR", "RF", "XGB"), function(m) {
    rows <- ranked[ranked$best == m, ]
    rows <- rows[order(-rows$gap, rows$ts_code), ]
    if (nrow(rows) < per_model) stop("Not enough examples for ", m)
    head(rows, per_model)
  })
  result <- do.call(rbind, groups)
  data.frame(ts_code = result$ts_code, name = result$name,
             model = result$best, gap = result$gap)
}

audit_thesis <- function(out = "results/reference") {
  selection <- read_table("reference/selection.csv")
  test <- read_table("reference/validation.csv")
  proto <- read_table("reference/prototypes.csv")
  reported <- read_table("reference/summary.csv")
  idx <- read_table("reference/index.csv")
  stopifnot(nrow(selection) == 40, nrow(test) == 15, nrow(proto) == 9,
            setequal(selection$ts_code, universe$ts_code[universe$pool == "selection"]),
            setequal(test$ts_code, universe$ts_code[universe$pool == "validation"]),
            !length(intersect(selection$ts_code, test$ts_code)),
            all(table(factor(proto$model, levels = models)) == 3),
            all(rank_scores(selection)$best == selection$best),
            max(abs(rank_scores(selection)$gap - selection$gap)) < 1e-5,
            setequal(select_prototypes(selection)$ts_code, proto$ts_code),
            all(match_rows(proto$ts_code, selection)$best == proto$model))
  test$chosen_accuracy <- chosen_scores(test, test$recommended)
  test$oracle <- apply(test[, models], 1, max)
  stopifnot(all(test$oracle == chosen_scores(test, test$best)))
  test$hit <- test$chosen_accuracy == test$oracle
  test$tied_best <- rowSums(test[, models] == test$oracle) > 1
  test$gap_to_oracle_pp <- round(100 * (test$oracle - test$chosen_accuracy), 4)
  summary <- score_summary(test, test$recommended)
  idx$accuracy_delta_pp <- round(100 * (idx$accuracy_after - idx$accuracy_before), 2)
  by_model <- data.frame(model = models, wins = as.integer(table(factor(selection$best, models))),
                         accuracy = colMeans(selection[, models]), row.names = NULL)
  write_table(test, file.path(out, "validation_detail.csv"))
  write_table(summary, file.path(out, "calculated.csv"))
  write_table(idx, file.path(out, "index_changes.csv"))
  write_table(by_model, file.path(out, "selection_summary.csv"))
  cat(sprintf("Table 11: %d/%d hits (%d tied), KNN %.2f%%, best fixed %.3f%%, oracle %.3f%%\n",
              sum(test$hit), nrow(test), sum(test$tied_best), 100 * mean(test$chosen_accuracy),
              100 * max(colMeans(test[, models])), 100 * mean(test$oracle)))
  cat(sprintf("Table 12 as printed: %.2f%% vs %.2f%%. Reported and calculated figures differ.\n",
              100 * reported$mean_accuracy[2], 100 * reported$mean_accuracy[1]))
  invisible(list(detail = test, summary = summary, index = idx, selection = by_model))
}
