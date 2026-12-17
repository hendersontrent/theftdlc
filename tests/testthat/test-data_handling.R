context("test-data_handling")

# Fake feature_calculations object where every feature differs between classes. sets is a named list of feature names

make_data <- function(sets = list(setx = c("f1", "f2", "f3")), classes = c("A", "B"), n_per_class = 20, seed = 1){
  set.seed(seed)
  groups <- rep(classes, times = n_per_class)
  ids <- paste0("ts", seq_along(groups))
  out <- do.call(rbind, lapply(names(sets), function(s){
    do.call(rbind, lapply(sets[[s]], function(f){
      data.frame(id = ids, group = groups, feature_set = s, names = f,
                 values = stats::rnorm(length(ids)) + 2 * match(groups, classes))
    }))
  }))
  structure(out, class = c("feature_calculations", "data.frame"))
}

# Rename the feature sets of a feature_calculations object or the results of classify

rename_sets <- function(x, from, to){
  for(i in seq_along(from)){
    x <- sub(paste0("^", from[i], "(?=_|$)"), to[i], x, perl = TRUE)
  }
  x
}

#------------------- Train-test split -------------------

test_that("the default train-test split is stratified by class", {

  seen <- new.env()

  recorder <- function(formula, data){
    seen$train <- c(seen$train, list(table(data$group)))
    MASS::lda(formula, data = data)
  }

  predictor <- function(model, newdata){predict(model, newdata)$class}

  for(seed in 1:5){
    seen$train <- list()
    feats <- make_data(classes = c("A", "B", "C"), n_per_class = c(40, 20, 8))
    feats$group <- rep(rep(c("A", "B", "C"), times = c(40, 20, 8)), 3)
    res <- suppressMessages(classify(feats, classifier = recorder, predictor = predictor, n_resamples = 3, seed = seed))

    expect_equal(length(seen$train), 3)

    for(i in seen$train){
      expect_equal(as.vector(i), c(30, 15, 6))
    }

    expect_equal(res$TrainTestSizes, c(train_size = 51, test_size = 17))
  }
})

test_that("small classes are in both the train and test set where possible", {

  feats <- make_data(classes = c("A", "B"), n_per_class = 10)
  ids <- unique(feats$id)
  feats$group[feats$id %in% ids] <- rep(c(rep("A", 17), "B", "B", "C"), 3)

  # 17, 2, and 1 cases at 95% would be 16, 2, and 1 without making sure that the test set gets a case of B

  res <- suppressMessages(classify(feats, train_size = 0.95, n_resamples = 1,
                                   classifier = function(formula, data){table(data$group)},
                                   predictor = function(model, newdata){
                                     expect_equal(as.vector(model), c(16, 1, 1))
                                     rep("A", nrow(newdata))
                                   }))

  expect_equal(res$ClassificationResults$accuracy, 0.5)
})

test_that("train_size must leave samples for both train and test", {
  feats <- make_data()
  expect_error(classify(feats, train_size = 1), "train_size")
  expect_error(classify(feats, train_size = 0), "train_size")
})

test_that("tt_labels are used as supplied, or classify stops if a class has no train samples", {

  feats <- make_data(classes = c("A", "B", "C"))
  ids <- unique(feats$id)
  groups <- feats$group[match(ids, feats$id)]

  bad <- data.frame(id = ids, set_split = ifelse(groups == "C", "Test", "Train"))
  expect_error(suppressMessages(classify(feats, tt_labels = bad, n_resamples = 2)), "these classes have none: C")

  good <- data.frame(id = ids, set_split = ifelse(seq_along(ids) %in% c(1:10, 60), "Test", "Train"))
  res <- suppressMessages(classify(feats, tt_labels = good, n_resamples = 2))
  expect_equal(res$TrainTestSizes, c(train_size = 49, test_size = 11))
})

#------------------- Feature set names -------------------

test_that("feature sets with underscores in their names give the same results as those without", {

  # "set" is also a prefix of the others

  from <- c("one", "two", "three")
  to <- c("set", "set_a", "set_a_b")
  feats <- make_data(list(one = c("f1", "f_2"), two = c("f1", "f3"), three = c("x_y_z", "f4")))
  feats_under <- feats
  feats_under$feature_set <- rename_sets(feats$feature_set, from, to)
  expect_equal(unique(feats_under$feature_set), to)

  # By set

  plain <- suppressMessages(classify(feats, n_resamples = 3, use_null = TRUE, add_all_features = TRUE))$ClassificationResults
  under <- suppressMessages(classify(feats_under, n_resamples = 3, use_null = TRUE, add_all_features = TRUE))$ClassificationResults
  plain$feature_set <- rename_sets(plain$feature_set, from, to)
  sorted <- function(x){x <- x[order(x$feature_set, x$model_type, x$resample), ]; rownames(x) <- NULL; x}
  expect_equal(sorted(under), sorted(plain))
  expect_equal(sort(unique(under$feature_set)), sort(c(to, "All features")))

  # By feature

  under <- suppressMessages(classify(feats_under, by_set = FALSE, n_resamples = 3, use_null = TRUE))
  out <- suppressMessages(compare_features(under, by_set = FALSE, hypothesis = "null"))
  out <- out[match(c("set_f_2", "set_a_f1", "set_a_b_x_y_z"), out$names), ]
  expect_equal(out$feature_set, to)
  expect_equal(out$original_names, c("f_2", "f1", "x_y_z"))
  expect_equal(out$hypothesis, paste(out$names, "== own null"))

  # Results without information on sets fall back to splitting names at the first underscore

  attr(under$ClassificationResults, "feature_info") <- NULL
  out <- suppressMessages(compare_features(under, by_set = FALSE, hypothesis = "null"))
  expect_equal(unique(out$feature_set), "set")

  # Feature selection

  plain <- shrink(feats)
  under <- shrink(feats_under)
  expect_gt(nrow(plain), 0)
  plain$feature_set <- rename_sets(plain$feature_set, from, to)
  expect_equal(under, plain)
})

#------------------- Statistical tests -------------------

fake_by_feature <- function(...){
  accs <- list(...)
  list(TrainTestSizes = c(train_size = 75, test_size = 25),
       ClassificationResults = do.call(rbind, lapply(names(accs), function(i){
         data.frame(model_type = "Main", resample = seq_along(accs[[i]]), names = i, accuracy = accs[[i]])
       })))
}

test_that("features with the same performance in every resample still get p-values", {

  set.seed(1)
  x <- round(stats::runif(30, 0.4, 0.6), 2)
  res <- fake_by_feature(s_perfect = rep(1, 30), s_perfect2 = rep(1, 30), s_half = rep(0.5, 30), s_x = x, s_shifted = x + 0.1)
  out <- suppressMessages(compare_features(res, by_set = FALSE, hypothesis = "pairwise"))

  get <- function(a, b){out[(out$names_a == a & out$names_b == b) | (out$names_a == b & out$names_b == a), ]}

  # Varying differences

  t_expected <- mean(1 - x) / sqrt(stats::var(1 - x) * (1 / 30 + 25 / 75))
  expect_equal(abs(get("s_perfect", "s_x")$t_statistic), t_expected)
  expect_equal(get("s_perfect", "s_x")$p.value, 2 * stats::pt(-t_expected, 29))

  expect_true(get("s_perfect", "s_x")$hypothesis %in% c("s_perfect == s_x", "s_x == s_perfect"))

  # No difference

  expect_equal(get("s_perfect", "s_perfect2")$p.value, 1)

  # Constant differences that aren't 0, including when both features vary

  expect_true(is.na(get("s_perfect", "s_half")$p.value))
  expect_true(is.na(get("s_x", "s_shifted")$p.value))

  # Against the null

  res$ClassificationResults <- rbind(res$ClassificationResults[res$ClassificationResults$names == "s_perfect", ],
                                     data.frame(model_type = "Null", resample = 1:30, names = "s_perfect", accuracy = x))

  out <- suppressMessages(compare_features(res, by_set = FALSE, hypothesis = "null"))
  expect_equal(out$t_statistic, t_expected)
  expect_lt(out$p.value, 0.001)
})

#------------------- Dropped data -------------------

test_that("classify reports the features it removes", {

  feats <- make_data(list(setx = c("f1", "f2", "f3", "f4")))
  expect_no_warning(suppressMessages(classify(feats, n_resamples = 2)))

  feats$values[feats$names == "f2"][3] <- NaN
  feats$values[feats$names == "f3"][5] <- Inf
  feats$values[feats$names == "f4"] <- 1

  expect_warning(suppressMessages(classify(feats, by_set = FALSE, n_resamples = 2)),
                 "2 of 4 features removed due to missing or infinite values: setx_f2, setx_f3")

  msgs <- testthat::capture_messages(suppressWarnings(res <- classify(feats, by_set = FALSE, n_resamples = 2)))
  expect_true(any(grepl("1 of 4 features removed due to being constant.*: setx_f4", msgs)))
  expect_equal(unique(res$ClassificationResults$names), "setx_f1")

  expect_error(suppressMessages(classify(feats[feats$names != "f1", ], n_resamples = 2)), "None of the features can be used")
})

test_that("cluster and project treat infinite values as missing and report what they remove", {

  feats <- make_data(list(setx = c("f1", "f2", "f3", "f4")))
  feats$values[feats$names == "f2" & feats$id == "ts3"] <- Inf
  feats$values[feats$names == "f3" & feats$id == "ts4"] <- NaN
  feats$values[feats$names == "f4"] <- 1

  # The wide data supplied to each model

  for(fit in list(function(...){project(feats, ...)$ModelData},
                  function(...){t(cluster(feats, ...)$ModelFit$centers)})){

    msgs <- testthat::capture_messages(out <- fit(na_removal = "feature"))
    expect_true(any(grepl("1 features omitted due to having no usable values", msgs)))
    expect_true(any(grepl("2 features omitted due to NAs or infinite values", msgs)))
    expect_true("setx_f1" %in% c(colnames(out), rownames(out)))
  }

  msgs <- testthat::capture_messages(out <- project(feats, na_removal = "sample")$ModelData)
  expect_true(any(grepl("2 samples omitted due to NAs or infinite values", msgs)))
  expect_equal(colnames(out), paste0("setx_f", 1:3))
  expect_equal(setdiff(unique(feats$id), rownames(out)), c("ts3", "ts4"))

  # Infinite and missing values are handled in the same way

  feats_nan <- feats
  feats_nan$values[is.infinite(feats_nan$values)] <- NaN
  expect_equal(suppressMessages(project(feats_nan, na_removal = "sample"))$ModelData, out)

  # A time series without any values can't be kept, even if removing features

  feats$values[feats$id == "ts9"] <- NaN
  msgs <- testthat::capture_messages(out <- project(feats, na_removal = "feature")$ModelData)
  expect_true(any(grepl("1 samples omitted due to having no usable values", msgs)))
  expect_false("ts9" %in% rownames(out))

  expect_silent(project(make_data()))
})

test_that("cluster(clust_method = 'mclust') works without mclust being loaded", {
  skip_if("package:mclust" %in% search())
  clusts <- cluster(make_data(), clust_method = "mclust", k = 2)
  expect_equal(sort(unique(clusts$Data$cluster)), 1:2)
})

#------------------- Feature selection -------------------

test_that("shrink is reproducible, works with one feature, and reports features it can't use", {

  feats <- make_data(list(setx = paste0("f", 1:8)), classes = c("A", "B", "C"), n_per_class = 15)

  # Random folds come from seed, and the caller's random number generator is left alone

  set.seed(1)
  first <- shrink(feats)
  after <- stats::runif(1)
  set.seed(1)
  expect_equal(stats::runif(1), after)
  set.seed(2)
  expect_equal(shrink(feats), first)
  expect_s3_class(first, "feature_calculations")

  # One feature that separates classes, and one that is noise

  one <- feats[feats$names == "f1", ]
  expect_equal(unique(shrink(one)$names), "f1")
  expect_equal(nrow(shrink(one[one$group != "C", ])), 30)
  one$values <- rep(c(1, 1, 1, 2, 2, 2, 3, 3, 3), length.out = nrow(one)) # Unrelated to class
  expect_equal(nrow(shrink(one)), 0)

  # Features with missing or infinite values

  feats$values[1] <- NaN
  feats$values[feats$names == "f2"][1] <- Inf
  expect_message(out <- shrink(feats), "2 features omitted due to missing or infinite values")
  expect_false(any(c("f1", "f2") %in% out$names))

  expect_error(shrink(feats[feats$names %in% c("f1", "f2"), ]), "All features have missing or infinite values")
})
