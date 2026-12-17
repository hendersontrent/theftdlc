#' Fit all classification models for one resample
#'
#' The data is normalised once and then shared by every model in the resample.
#'
#' @importFrom stats sd
#' @importFrom dplyr bind_rows
#' @importFrom tibble new_tibble
#'
#' @param resample \code{integer} denoting the resample index to operate on
#' @param features \code{list} of \code{numeric} vectors containing the values of each feature
#' @param feature_sets \code{character} vector containing the set that each feature belongs to, with the same names as \code{features}. Only used if fitting models by set. Defaults to \code{NULL}
#' @param groups \code{factor} of class labels
#' @param splits \code{list} containing the train set row indices of each resample
#' @param iter_data \code{data.frame} containing the values to iterate over for seed and either feature name or set name
#' @param is_null_run \code{Boolean} whether the calculation is for a null model. Defaults to \code{FALSE}
#' @param classifier \code{function} specifying the classifier to fit. Should be a function with 2 arguments: \code{formula} and \code{data}
#' @param predictor \code{function} specifying how to get class labels from a fitted classifier. Defaults to \code{NULL} which means \code{stats::predict} is used
#' @return \code{data.frame} of classification results
#' @author Trent Henderson
#'

fit_resample <- function(resample, features, feature_sets = NULL, groups, splits, iter_data, is_null_run = FALSE,
                         classifier, predictor = NULL){

  #---------------
  # Normalise data
  #---------------

  # Rescale train and test sets using the mean and SD of the train set

  train_idx <- splits[[resample]]
  train <- vector("list", length(features))
  names(train) <- names(features)
  test <- train

  for(i in seq_along(features)){
    train_vals <- features[[i]][train_idx]
    ct <- mean(train_vals)
    spread <- stats::sd(train_vals)
    train[[i]] <- (train_vals - ct) / spread
    test[[i]] <- (features[[i]][-train_idx] - ct) / spread
  }

  train_groups <- groups[train_idx]
  test_groups <- groups[-train_idx]

  #-----------
  # Fit models
  #-----------

  by_feature <- "feature_name" %in% colnames(iter_data)

  results <- lapply(which(iter_data$seed == resample), function(row_id){

    if(!is_null_run){
      message(paste0("Fitting model ", row_id, "/", nrow(iter_data)))
    } else{
      message(paste0("Fitting null model ", row_id, "/", nrow(iter_data)))
    }

    if(by_feature){
      label <- iter_data$feature_name[row_id]
      cols <- label
    } else{
      label <- iter_data$set_name[row_id]
      cols <- names(features)[feature_sets[names(features)] == label]
    }

    # Seed every fit so that classifiers which use random numbers are reproducible, and
    # give the same results in serial and in parallel

    set.seed(resample)

    if(is_null_run){
      train_groups <- sample(train_groups, replace = FALSE) # Shuffle class labels for train set
    }

    metrics <- fit_model(train = tibble::new_tibble(c(list(group = train_groups), train[cols]), nrow = length(train_groups)),
                         test = tibble::new_tibble(c(list(group = test_groups), test[cols]), nrow = length(test_groups)),
                         classifier = classifier,
                         predictor = predictor)

    result <- c(list(model_type = ifelse(is_null_run, "Null", "Main"), resample = resample), metrics)
    result[[ifelse(by_feature, "names", "feature_set")]] <- label
    return(result)
  })

  return(as.data.frame(dplyr::bind_rows(results)))
}

#' Fit classification model and compute key metrics
#'
#' @importFrom stats predict
#'
#' @param train \code{data.frame} containing the train set, with class labels in a column named \code{group} and all other columns being features
#' @param test \code{data.frame} containing the test set, with the same columns as \code{train}
#' @param classifier \code{function} specifying the classifier to fit. Should be a function with 2 arguments: \code{formula} and \code{data}
#' @param predictor \code{function} specifying how to get class labels from a fitted classifier. Defaults to \code{NULL} which means \code{stats::predict} is used
#' @return \code{list} of classification performance metrics
#' @author Trent Henderson
#'

fit_model <- function(train, test, classifier, predictor = NULL){

  # Fit classifier, generate predictions, and calculate metrics

  mod <- classifier(formula = group ~ ., data = train)

  if(is.null(predictor)){
    preds <- stats::predict(mod, newdata = test)
  } else{
    preds <- predictor(mod, test[setdiff(colnames(test), "group")]) # Features only, so true labels can't leak into predictions
  }

  preds <- check_predictions(preds, classes = levels(factor(train$group)), n = nrow(test))

  # Use the same class levels for predictions and truth so the confusion matrix is square and its diagonal lines up

  lvls <- union(levels(factor(test$group)), levels(factor(preds)))
  cm <- t(as.matrix(table(factor(preds, levels = lvls), factor(test$group, levels = lvls)))) # Rows are true classes, columns are predicted classes
  acc <- sum(diag(cm)) / sum(cm)

  # Undefined per-class values (0 / 0) count as 0 rather than being dropped from the macro average,
  # so a class that is never predicted, or never predicted correctly, pulls the average down.
  # Classes absent from both the test set and the predictions are left out

  tp <- diag(cm)
  n_true <- rowSums(cm)
  n_pred <- colSums(cm)
  present <- n_true > 0 | n_pred > 0
  precision <- ifelse(n_pred > 0, tp / n_pred, 0) # TP / (TP + FP)
  recall <- ifelse(n_true > 0, tp / n_true, 0) # TP / (TP + FN)
  f1 <- ifelse(precision + recall > 0, 2 * (precision * recall) / (precision + recall), 0)

  results <- list(accuracy = acc,
                  mean_precision = mean(precision[present]),
                  mean_recall = mean(recall[present]),
                  mean_f1_score = mean(f1[present]))

  return(results)
}

#' Check that predictions are one known class label per test set row
#'
#' This stops other types of output (e.g., probabilities) from being scored as if they were class labels.
#'
#' @param preds predictions to check
#' @param classes \code{character} vector of class labels in the train set
#' @param n \code{integer} denoting the number of rows in the test set
#' @return \code{factor} of predicted class labels
#' @author Trent Henderson
#'

check_predictions <- function(preds, classes, n){

  advice <- "Use the 'predictor' argument of classify to convert the model's output to class labels."

  # A single column of labels is unambiguous

  if(length(dim(preds)) == 2 && ncol(preds) == 1){
    preds <- if(is.data.frame(preds)) preds[[1]] else preds[, 1]
  }

  if(!is.atomic(preds) || length(dim(preds)) > 1 || length(preds) != n){
    stop(paste0("Predictions should be a vector of ", n, " class labels (one per test set row), but the model returned an object of class '",
                class(preds)[1], "' and length ", length(preds), ". ", advice), call. = FALSE)
  }

  preds <- as.character(preds)

  if(anyNA(preds)){
    stop(paste0("Predictions contain missing values. ", advice), call. = FALSE)
  }

  unknown <- setdiff(preds, classes)

  if(length(unknown) > 0){
    stop(paste0("Predictions contain values that are not class labels (e.g., '", unknown[1], "'). Class labels include: ",
                paste(classes[seq_len(min(10, length(classes)))], collapse = ", "), ". ", advice), call. = FALSE)
  }

  return(factor(preds, levels = classes))
}
