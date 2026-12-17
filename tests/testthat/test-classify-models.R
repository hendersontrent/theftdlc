context("test-classify-models")

# Fake feature_calculations object where every feature differs between classes

make_class_features <- function(classes, n_per_class = 20, n_features = 3, seed = 1){
  set.seed(seed)
  groups <- rep(classes, each = n_per_class)
  ids <- paste0("ts", seq_along(groups))
  out <- do.call(rbind, lapply(1:n_features, function(f){
    data.frame(id = ids, group = groups, feature_set = "setx", names = paste0("f", f),
               values = stats::rnorm(length(ids)) + 2 * (match(groups, classes) %% (f + 1)))
  }))
  structure(out, class = c("feature_calculations", "data.frame"))
}

quiet_classify <- function(...){
  suppressMessages(classify(...))
}

lda_classifier <- function(formula, data){MASS::lda(formula, data = data)}
lda_predictor <- function(model, newdata){predict(model, newdata)$class}

test_that("predictor gives the same results as scoring the model by hand", {

  feats <- make_class_features(c("A", "B", "C"))
  seen <- new.env()
  seen$data <- list()

  recorder <- function(formula, data){
    mod <- MASS::lda(formula, data = data)
    seen$data[[length(seen$data) + 1]] <- list(mod = mod)
    mod
  }

  recording_predictor <- function(model, newdata){
    seen$data[[length(seen$data)]]$test <- newdata
    preds <- predict(model, newdata)$class
    seen$data[[length(seen$data)]]$preds <- preds
    preds
  }

  # ids are in order of class, so the true labels of the original test set can be recovered

  tt_labels <- data.frame(id = unique(feats$id), set_split = rep(c("Train", "Train", "Train", "Test"), 15))
  truth <- feats$group[match(tt_labels$id[tt_labels$set_split == "Test"], feats$id)]

  res <- quiet_classify(feats, tt_labels = tt_labels, classifier = recorder, predictor = recording_predictor,
                        by_set = TRUE, n_resamples = 4)

  expect_equal(nrow(res$ClassificationResults), 4)
  expect_equal(res$ClassificationResults$accuracy[1], mean(as.character(seen$data[[1]]$preds) == truth))
  expect_gt(mean(res$ClassificationResults$accuracy), 0.5)

  # True labels aren't available to the predictor

  expect_equal(colnames(seen$data[[1]]$test), paste0("setx_f", 1:3))
})

test_that("classifiers that don't return class labels are stopped instead of scored", {

  feats <- make_class_features(c("A", "B"))

  # Log-odds

  expect_error(suppressWarnings(quiet_classify(feats, classifier = function(formula, data){stats::glm(formula, data = data, family = "binomial")}, n_resamples = 2)),
               "not class labels")

  # List

  expect_error(quiet_classify(feats, classifier = lda_classifier, n_resamples = 2), "'predictor' argument")

  # Not a function

  expect_error(quiet_classify(feats, predictor = "class", n_resamples = 2), "predictor should be a function")
})

test_that("check_predictions only accepts one known class label per row", {

  check <- function(preds){theftdlc:::check_predictions(preds, classes = c("1", "2", "10"), n = 3)}
  expected <- factor(c("1", "10", "1"), levels = c("1", "2", "10"))

  expect_equal(check(expected), expected)
  expect_equal(check(c("1", "10", "1")), expected)
  expect_equal(check(c(1, 10, 1)), expected)
  expect_equal(check(matrix(c("1", "10", "1"), ncol = 1)), expected)
  expect_equal(check(data.frame(class = c("1", "10", "1"))), expected)

  expect_error(check(c("1", "10")), "vector of 3 class labels")
  expect_error(check(matrix(0.5, nrow = 3, ncol = 2)), "vector of 3 class labels")
  expect_error(check(list("1", "10", "1")), "vector of 3 class labels")
  expect_error(check(c("1", NA, "1")), "missing values")
  expect_error(check(c("1", "3", "1")), "not class labels")
})

test_that("resample_rows keeps the original split first and the class counts of the train set after that", {

  groups <- factor(c("A", "A", "A", "B", "B", "C", "A", "B", "B", "C")) # First 6 are the original train set
  n_train <- table(groups[1:6])

  expect_equal(theftdlc:::resample_rows(groups, n_train, train_rows = 6, seed = 1), 1:6)

  splits <- lapply(2:20, function(i){theftdlc:::resample_rows(groups, n_train, train_rows = 6, seed = i)})

  for(i in splits){
    expect_equal(anyDuplicated(i), 0)
    expect_equal(table(groups[i]), n_train)
  }

  expect_gt(length(unique(splits)), 1)
  expect_equal(splits[[1]], theftdlc:::resample_rows(groups, n_train, train_rows = 6, seed = 2))
})

test_that("train and test sets are normalised using the train set only", {

  features <- list(setx_f1 = c(1, 5, 2, 8, 3, 9), setx_f2 = c(10, 20, 40, 10, 30, 50))
  groups <- factor(c("A", "B", "A", "B", "A", "B"))
  train_idx <- c(1L, 2L, 5L, 6L)
  seen <- new.env()

  res <- suppressMessages(
    theftdlc:::fit_resample(1, features = features, feature_sets = c(setx_f1 = "setx", setx_f2 = "setx"),
                            groups = groups, splits = list(train_idx),
                            iter_data = data.frame(seed = 1, set_name = "setx"),
                            classifier = function(formula, data){seen$train <- data; data},
                            predictor = function(model, newdata){seen$test <- newdata; c("A", "B")}))

  for(f in names(features)){
    x <- features[[f]]
    expect_equal(seen$train[[f]], (x[train_idx] - mean(x[train_idx])) / stats::sd(x[train_idx]))
    expect_equal(seen$test[[f]], (x[-train_idx] - mean(x[train_idx])) / stats::sd(x[train_idx]))
  }

  expect_equal(seen$train$group, groups[train_idx])
  expect_equal(res$accuracy, 1)
})

test_that("classifiers that use random numbers give the same results in serial and in parallel", {

  skip_on_cran()

  feats <- make_class_features(c("A", "B", "C"))

  bootstrap_lda <- function(formula, data){
    MASS::lda(formula, data = data[sample(nrow(data), replace = TRUE), ])
  }

  fit <- function(n_workers){
    quiet_classify(feats, classifier = bootstrap_lda, predictor = lda_predictor, by_set = FALSE,
                   n_resamples = 4, use_null = TRUE, n_workers = n_workers)
  }

  serial <- fit(1)
  expect_equal(serial, fit(1))
  expect_no_warning(parallel <- fit(2))
  expect_equal(serial, parallel)
})
