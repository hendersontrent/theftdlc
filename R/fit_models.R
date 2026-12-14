#' Fit classification model and compute key metrics
#'
#' @importFrom stats predict
#' @importFrom dplyr select mutate
#'
#' @param data \code{list} containing train and test sets
#' @param iter_data \code{data.frame} containing the values to iterate over for seed and either feature name or set name
#' @param row_id \code{integer} denoting the row ID for \code{iter_data} to filter to
#' @param is_null_run \code{Boolean} whether the calculation is for a null model. Defaults to \code{FALSE}
#' @param classifier \code{function} specifying the classifier to fit. Should be a function with 2 arguments: \code{formula} and \code{data}. Please note that \code{tsfeature_classifier} z-scores data prior to modelling using the train set's information so disabling default scaling if your function uses it is recommended.
#' @return \code{data.frame} of classification results
#' @author Trent Henderson
#'

fit_models <- function(data, iter_data, row_id, is_null_run = FALSE, classifier){

  if(!is_null_run){
    message(paste0("Fitting model ", row_id, "/", nrow(iter_data)))
  } else{
    message(paste0("Fitting null model ", row_id, "/", nrow(iter_data)))
  }

  # Set up data for modelling

  iter_filt <- iter_data[row_id, ]
  train <- data[[iter_filt$seed]]$Train
  test <- data[[iter_filt$seed]]$Test

  if("feature_name" %in% colnames(iter_data)){
    train <- train[, c("group", iter_filt$feature_name)]
    test <- test[, c("group", iter_filt$feature_name)]
  } else{
    # Columns are named "<set>_<feature>", so match the set prefix exactly (a substring
    # match would also pick up e.g. "fftquantiles_*" for "quantiles" or "allfeatures_catch22_*" for "catch22")

    set_cols <- colnames(train)[startsWith(colnames(train), paste0(iter_filt$set_name, "_"))]

    train <- train %>%
      dplyr::select(c("group", dplyr::all_of(set_cols)))

    test <- test %>%
      dplyr::select(c("group", dplyr::all_of(set_cols)))
  }

  if(is_null_run){
    set.seed(iter_filt$seed)
    shuffles <- sample(train$group, replace = FALSE) # Shuffle class labels for train set
    train$group <- shuffles
  }

  #---------------
  # Normalise data
  #---------------

  # Get numbers to rescale by from train set

  rescalers <- get_rescale_vals(train)

  # Apply rescaling

  train <- rescale_zscore(train, rescalers)
  test <- rescale_zscore(test, rescalers)

  # Fit classifier, generate predictions, and calculate metrics

  mod <- classifier(formula = group ~ ., data = train)
  # Use the same class levels for predictions and truth so the confusion matrix is square and its diagonal lines up

  preds <- stats::predict(mod, newdata = test)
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
  mean_precision <- mean(precision[present])
  mean_recall <- mean(recall[present])
  mean_f1_score <- mean(f1[present])

  results <- data.frame(model_type = ifelse(is_null_run, "Null", "Main"),
                        resample = iter_filt$seed,
                        accuracy = acc,
                        mean_precision = mean_precision,
                        mean_recall = mean_recall,
                        mean_f1_score = mean_f1_score)

  if("feature_name" %in% colnames(iter_data)){
    results <- results %>%
      dplyr::mutate(names = iter_filt$feature_name)
  } else{
    results <- results %>%
      dplyr::mutate(feature_set = iter_filt$set_name)
  }

  return(results)
}
