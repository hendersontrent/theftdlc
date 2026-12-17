#' Fit classifiers using time-series features using a resample-based approach and get a fast understanding of performance
#'
#' @import dplyr
#' @importFrom tidyr pivot_wider crossing
#' @importFrom purrr map
#' @importFrom furrr future_map furrr_options
#' @importFrom future plan multisession
#' @importFrom e1071 svm
#'
#' @param data \code{feature_calculations} object containing the raw feature matrix produced by \code{theft::calculate_features}
#' @param tt_labels \code{data.frame} containing data with two columns: an \code{id} column that aligns with the id column in \code{data} and a column for train-test designation of each id named \code{set_split} where entries are \code{"Train"} or \code{"Test"}. Every class must have at least one \code{"Train"} entry. Defaults to \code{NULL}. If \code{tt_labels = NULL}, labels will be created by constructing a new train-test split using \code{train_size}
#' @param classifier \code{function} specifying the classifier to fit. Should be a function with 2 arguments: \code{formula} and \code{data} that returns a fitted model. If R's \code{predict} does not return class labels for that model, use \code{predictor} to specify how to get them. Please note that \code{classify} z-scores data prior to modelling using the train set's information so disabling default scaling if your function uses it is recommended. Defaults to \code{NULL} which means the following linear SVM is fit: \code{classifier = function(formula, data){e1071::svm(formula, data = data, kernel = "linear", scale = FALSE, probability = FALSE, fitted = FALSE)}}
#' @param train_size \code{numeric} denoting the proportion of samples to use in the training set. The split is stratified, so this proportion is applied to each class (to the nearest whole sample). Only used if \code{tt_labels = NULL}. Defaults to \code{0.75}
#' @param n_resamples \code{integer} denoting the number of resamples to calculate. Defaults to \code{30}
#' @param by_set \code{Boolean} specifying whether to compute classifiers for each feature set. Defaults to \code{TRUE}. If \code{FALSE}, the function will instead find the best individually-performing features
#' @param use_null \code{Boolean} whether to fit null models where class labels are shuffled in order to generate a null distribution that can be compared to performance on correct class labels. Defaults to \code{FALSE}
#' @param filter_duplicates \code{Boolean} denoting whether to filter duplicate features when \code{by_set = FALSE} or not. Only useful for determining top individual unique features for a problem. Defaults to \code{FALSE}
#' @param add_all_features \code{Boolean} denoting whether to construct a composite set of all features to use as a comparison. Only applicable if \code{by_set = TRUE}. Defaults to \code{FALSE}
#' @param n_workers \code{integer} denoting the number of parallel processes to use. Likely only beneficial when the classifier is slow to fit, as there is a cost to starting each process and sending it the data. Defaults to \code{1} for serial processing
#' @param seed \code{integer} to fix R's random number generator to ensure reproducibility. Defaults to \code{123}
#' @param predictor \code{function} specifying how to get class labels from a fitted classifier. Should be a function with 2 arguments: the model returned by \code{classifier} and a \code{data.frame} of test set features (which does not contain the true class labels). It should return one class label per row. Only needed for classifiers where \code{predict(model, newdata = newdata)} returns something other than class labels, such as probabilities. Defaults to \code{NULL} which means \code{stats::predict} is used
#' @return \code{list} containing a named \code{vector} of train-test set sizes, and a \code{data.frame} of classification performance results. Features are removed prior to modelling if they have any missing or infinite values (with a warning), or if they are constant in the train or test set of any resample (with a message)
#' @author Trent Henderson
#' @export
#' @examples
#'
#' library(theft)
#'
#' features <- theft::calculate_features(theft::simData,
#'   feature_set = "catch22")
#'
#' classifiers <- classify(features,
#'   by_set = FALSE,
#'   n_resamples = 3)
#'
#' # Use predictor for classifiers where predict does not return class labels
#'
#' classifiers_lda <- classify(features,
#'   classifier = function(formula, data){MASS::lda(formula, data = data)},
#'   predictor = function(model, newdata){predict(model, newdata)$class},
#'   by_set = FALSE,
#'   n_resamples = 3)
#'

classify <- function(data, tt_labels = NULL, classifier = NULL, train_size = 0.75, n_resamples = 30, by_set = TRUE,
                     use_null = FALSE, filter_duplicates = FALSE, add_all_features = FALSE, n_workers = 1, seed = 123,
                     predictor = NULL){

  stopifnot(inherits(data, "feature_calculations") == TRUE)

  if(train_size <= 0 || train_size >= 1){
    stop("train_size should be a proportion between 0 and 1 (exclusive).")
  }

  if(n_resamples < 1){
    stop("n_resamples must be an integer >= 1.")
  }

  # Check workers

  stopifnot(n_workers >= 1)

  if(n_workers > 1){
    is_parallel <- TRUE
  } else{
    is_parallel <- FALSE
  }

  # Validate train-test label data if supplied

  if(!is.null(tt_labels)){
    stopifnot(inherits(tt_labels, "data.frame") == TRUE)
    stopifnot(ncol(tt_labels) == 2)
    stopifnot("id" %in% colnames(tt_labels))

    if(!"set_split" %in% colnames(tt_labels)){
      stop("tt_labels must have a column named 'set_split' holding the train-test designation of each id ('Train' or 'Test').")
    }

    if(!all(tt_labels$set_split %in% c("Train", "Test"))){
      stop("tt_labels$set_split must only contain the values 'Train' or 'Test'.")
    }
  }

  # The seeds set below (and in filter_duplicates, resample_rows, and fit_resample) are restored to the
  # caller's random number generator state on exit, so they don't leak into the user's session

  withr::local_preserve_seed()

  # Set up data

  if(by_set){

    tmp <- data %>%
      dplyr::mutate(group = as.factor(as.character(.data$group)),
                    names = paste0(.data$feature_set, "_", .data$names)) %>%
      dplyr::select(c(.data$id, .data$group, .data$names, .data$values)) %>%
      tidyr::pivot_wider(id_cols = c("id", "group"), names_from = "names", values_from = "values") %>%
      dplyr::select_if(~sum(!is.na(.)) > 0) %>% # Delete features that are all NaNs
      dplyr::select(mywhere(~dplyr::n_distinct(.) > 1)) # Delete features with constant values

    # Set up "All features" set

    if(add_all_features){
      if(length(unique(data$feature_set)) > 1){

        # Remove duplicate features

        if(filter_duplicates){
          tmp2 <- filter_duplicates(data = data, seed = seed)
        } else{
          tmp2 <- data
        }

        # Construct set of all features

        tmp2 <- tmp2 %>%
          dplyr::mutate(group = as.factor(as.character(.data$group)),
                        names = paste0(.data$feature_set, "_", .data$names),
                        feature_set = "allfeatures",
                        names = paste0(.data$feature_set, "_", .data$names)) %>%
          dplyr::select(c(.data$id, .data$group, .data$names, .data$values)) %>%
          tidyr::pivot_wider(id_cols = c("id", "group"), names_from = "names", values_from = "values") %>%
          dplyr::select_if(~sum(!is.na(.)) > 0) %>% # Delete features that are all NaNs
          dplyr::select(mywhere(~dplyr::n_distinct(.) > 1)) # Delete features with constant values

        tmp <- tmp %>%
          dplyr::left_join(tmp2, by = c("id" = "id", "group" = "group"))
      } else{
        message("Only one unique feature set detected. Will not construct composite set of 'all features'.")
      }
    }

  } else{

    # Remove duplicate features

    if(filter_duplicates){
      data <- filter_duplicates(data = data, seed = seed)
    }

    tmp <- data %>%
      dplyr::mutate(group = as.factor(as.character(.data$group)),
                    names = paste0(.data$feature_set, "_", .data$names)) %>%
      dplyr::select(c(.data$id, .data$group, .data$names, .data$values)) %>%
      tidyr::pivot_wider(id_cols = c("id", "group"), names_from = "names", values_from = "values") %>%
      dplyr::select_if(~sum(!is.na(.)) > 0) %>% # Delete features that are all NaNs
      dplyr::select(mywhere(~dplyr::n_distinct(.) > 1)) # Delete features with constant values
  }

  # Assign samples to train or test

  if(is.null(tt_labels)){

    # Stratify by class, as every resample keeps the number of cases of each class found in this split.
    # Each class gets at least one train sample, and at least one test sample if it has more than one case

    group_counts <- table(tmp$group)
    n_train <- pmin(pmax(round(group_counts * train_size), 1), pmax(group_counts - 1, 1))

    set.seed(seed)
    dt <- stratified_rows(tmp$group, n_train = n_train)
    train <- tmp[dt, ] %>% dplyr::mutate(set_split = "Train")
    test <- tmp[-dt, ] %>% dplyr::mutate(set_split = "Test")
  } else{
    dt <- tmp %>%
      dplyr::inner_join(tt_labels, by = c("id" = "id"))

    train <- dt %>%
      filter(.data$set_split == "Train")

    test <- dt %>%
      filter(.data$set_split == "Test")

    # Models can't learn a class that isn't in the train set

    missing_classes <- setdiff(levels(tmp$group), as.character(train$group))

    if(length(missing_classes) > 0){
      stop(paste0("Every class in data needs at least one 'Train' entry in tt_labels, but these classes have none: ",
                  paste(missing_classes, collapse = ", "), ". Use tt_labels = NULL to have a stratified split created for you."))
    }
  }

  # Check the classifier function argument and set default if NULL

  if(is.null(classifier)){
    classifier <- default_classifier
  } else{
    if(length(names(formals(classifier))) != 2){
      stop("classifier should be a function with 2 arguments: 'formula' and 'data'.")
    }
    if(!identical(names(formals(classifier)), c("formula", "data"))){
      stop("classifier should be a function with 2 arguments: 'formula' and 'data'.")
    }
  }

  # Check the predictor function argument

  if(!is.null(predictor) && !is.function(predictor)){
    stop("predictor should be a function with 2 arguments: a fitted model and a data.frame of test set features.")
  }

  #------------------ Generate resamples ---------------

  # Get number of cases in each set

  train_rows <- nrow(train)
  test_rows <- nrow(test)

  # Get number of cases of each class in the train set

  n_train <- table(train$group)

  # Keep a single copy of the data (original train set first, then original test set).
  # Each resample is then just the row indices of its train set, rather than a copy of the data

  tmp <- dplyr::bind_rows(train, test)
  groups <- tmp$group
  features <- as.list(tmp[setdiff(colnames(tmp), c("id", "group", "set_split"))])
  data <- data[data$id %in% tmp$id, ]
  rm(tmp, train, test)

  message("Generating resampled data...\n")

  splits <- 1:n_resamples %>%
    purrr::map(~ resample_rows(groups, n_train = n_train, train_rows = train_rows, seed = .x))

  #-------------------------------------------------
  # Keep all features that have enough unique values
  # to not ruin models with resampling
  #-------------------------------------------------

  # Find only features across all resamples that have SD > 0

  good_features <- splits %>%
    purrr::map(~ find_good_features(features, train_idx = .x)) %>%
    unlist()

  if(length(good_features) == 0){
    stop("None of the features can be used, as each one has missing or infinite values, or is constant in the train or test set.")
  }

  counts <- table(good_features)
  good_features <- unique(good_features)
  good_features <- good_features[counts[good_features] == max(counts)]
  features <- features[good_features]
  report_dropped_features(data, good_features = good_features)

  # Look up which set each feature belongs to, as this can't be worked out from "<set>_<feature>" names when
  # the name of a set contains an underscore

  feature_info <- get_feature_info(data)
  rm(data)

  feature_sets <- c(stats::setNames(feature_info$feature_set, feature_info$names),
                    stats::setNames(rep("allfeatures", nrow(feature_info)), paste0("allfeatures_", feature_info$names)))

  feature_sets <- feature_sets[good_features]

  #---------------- Model fitting ----------------

  if(by_set){
    iters <- tidyr::crossing(seed = 1:n_resamples, set_name = unique(unname(feature_sets)))
  } else{
    iters <- tidyr::crossing(seed = 1:n_resamples, feature_name = good_features)
  }

  if(is_parallel){
    old_plan <- future::plan(future::multisession, workers = n_workers)
    on.exit(future::plan(old_plan), add = TRUE) # Restore the caller's plan
  }

  # fit_resample is passed directly (rather than in an anonymous function) so that only its arguments
  # get sent to the parallel workers, and not everything else in this environment

  run_models <- function(is_null_run){
    if(is_parallel){
      results <- furrr::future_map(1:n_resamples, fit_resample, features = features, feature_sets = feature_sets,
                                   groups = groups, splits = splits, iter_data = iters, is_null_run = is_null_run, classifier = classifier, predictor = predictor,
                                   .options = furrr::furrr_options(seed = NULL)) # fit_resample seeds every model
    } else{
      results <- purrr::map(1:n_resamples, fit_resample, features = features, feature_sets = feature_sets,
                            groups = groups, splits = splits, iter_data = iters, is_null_run = is_null_run, classifier = classifier, predictor = predictor)
    }

    return(dplyr::bind_rows(results))
  }

  # Compute main results

  outs <- run_models(is_null_run = FALSE)

  # Compute null results

  if(use_null){
    outs <- dplyr::bind_rows(outs, run_models(is_null_run = TRUE))
  }

  if(by_set){
    outs <- outs %>%
      dplyr::mutate(feature_set = ifelse(.data$feature_set == "allfeatures", "All features", .data$feature_set))

    if(use_null){
      outs <- outs %>%
        dplyr::arrange(.data$feature_set)
    }
  } else{
    attr(outs, "feature_info") <- feature_info # compare_features uses this to report the set that each feature is from
  }

  sizes <- c("train_size" = train_rows, "test_size" = test_rows)
  outs <- list(sizes, outs)
  names(outs) <- c("TrainTestSizes", "ClassificationResults")
  return(outs)
}

# Previous version

#' @rdname classify
#' @export
tsfeature_classifier <- classify

#' Default classifier for \code{classify}
#'
#' Probabilities and fitted values are switched off because \code{classify} only uses predicted class labels,
#' and they are slow to compute.
#'
#' @importFrom e1071 svm
#'
#' @param formula \code{formula} of the model to fit
#' @param data \code{data.frame} containing the train set
#' @return fitted linear SVM of class \code{svm}
#' @author Trent Henderson
#'

default_classifier <- function(formula, data){
  e1071::svm(formula, data = data, kernel = "linear", scale = FALSE, probability = FALSE, fitted = FALSE)
}
