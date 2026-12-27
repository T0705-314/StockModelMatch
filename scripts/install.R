deps <- c("TTR", "zoo", "randomForest", "xgboost", "glmnet", "MASS")
missing <- Filter(function(p) !requireNamespace(p, quietly = TRUE), deps)
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
stopifnot(all(vapply(deps, requireNamespace, logical(1), quietly = TRUE)))
