#' Fit classifiers using time-series features using a resample-based approach and get a fast understanding of performance
#'
#' @import dplyr
#' @importFrom tidyr pivot_longer pivot_wider crossing
#' @importFrom purrr map map_dfr
#' @importFrom e1071 svm
#'
#' @param data \code{feature_calculations} object containing the raw feature matrix produced by \code{theft::calculate_features}
#' @param tt_labels \code{data.frame} containing data with two columns: an \code{id} column that aligns with the id column in \code{data} and a column for train-test designation of each id named \code{set_split} where entries are \code{"Train"} or \code{"Test"}. Defaults to \code{NULL}. If \code{tt_labels = NULL}, labels will be created by constructing a new train-test split using `train_size`
#' @param classifier \code{function} specifying the classifier to fit. Should be a function with 2 arguments: \code{formula} and \code{data} containing a classifier compatible with R's \code{predict} functionality. Please note that \code{classify} z-scores data prior to modelling using the train set's information so disabling default scaling if your function uses it is recommended. Defaults to \code{NULL} which means the following linear SVM is fit: \code{classifier = function(formula, data){mod <- e1071::svm(formula, data = data, kernel = "linear", scale = FALSE, probability = TRUE)}}
#' @param train_size \code{numeric} denoting the proportion of samples to use in the training set. Defaults to \code{0.75}
#' @param n_resamples \code{integer} denoting the number of resamples to calculate. Defaults to \code{30}
#' @param by_set \code{Boolean} specifying whether to compute classifiers for each feature set. Defaults to \code{TRUE}. If \code{FALSE}, the function will instead find the best individually-performing features
#' @param use_null \code{Boolean} whether to fit null models where class labels are shuffled in order to generate a null distribution that can be compared to performance on correct class labels. Defaults to \code{FALSE}
#' @param filter_duplicates \code{Boolean} denoting whether to filter duplicate features when \code{by_set = FALSE} or not. Only useful for determining top individual unique features for a problem. Defaults to \code{FALSE}
#' @param add_all_features \code{Boolean} denoting whether to construct a composite set of all features to use as a comparison. Only applicable if \code{by_set = TRUE}. Defaults to \code{FALSE}
#' @param n_workers \code{integer} denoting the number of parallel processes to use. Likely only beneficial for smaller datasets. Defaults to \code{1} for serial processing
#' @param seed \code{integer} to fix R's random number generator to ensure reproducibility. Defaults to \code{123}
#' @return \code{list} containing a named \code{vector} of train-test set sizes, and a \code{data.frame} of classification performance results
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

classify <- function(data, tt_labels = NULL, classifier = NULL, train_size = 0.75, n_resamples = 30, by_set = TRUE,
                     use_null = FALSE, filter_duplicates = FALSE, add_all_features = FALSE, n_workers = 1, seed = 123){

  stopifnot(inherits(data, "feature_calculations") == TRUE)

  if(train_size < 0 || train_size > 1){
    stop("train_size should be a proportion between 0 and 1.")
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

  # The seeds set below (and in filter_duplicates and resample_data) are restored to the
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
      tmp <- filter_duplicates(data = data, seed = seed)
    } else{
      tmp <- data
    }

    tmp <- tmp %>%
      dplyr::mutate(group = as.factor(as.character(.data$group)),
                    names = paste0(.data$feature_set, "_", .data$names)) %>%
      dplyr::select(c(.data$id, .data$group, .data$names, .data$values)) %>%
      tidyr::pivot_wider(id_cols = c("id", "group"), names_from = "names", values_from = "values") %>%
      dplyr::select_if(~sum(!is.na(.)) > 0) %>% # Delete features that are all NaNs
      dplyr::select(mywhere(~dplyr::n_distinct(.) > 1)) # Delete features with constant values
  }

  # Assign samples to train or test

  if(is.null(tt_labels)){
    set.seed(seed)
    dt <- sort(sample(nrow(tmp), nrow(tmp) * train_size))
    train <- tmp[dt, ] %>% dplyr::mutate(set_split = "Train")
    test <- tmp[-dt, ] %>% dplyr::mutate(set_split = "Test")
  } else{
    dt <- tmp %>%
      dplyr::inner_join(tt_labels, by = c("id" = "id"))

    train <- dt %>%
      filter(.data$set_split == "Train")

    test <- dt %>%
      filter(.data$set_split == "Test")
  }

  # Ensure train set gets at least a sample from each group

  if(length(unique(train$group)) != length(unique(tmp$group))){
    group_counts <- tmp %>%
      dplyr::group_by(.data$group) %>%
      dplyr::summarise(count = dplyr::n())

    min_group_samples <- round(group_counts$count * train_size)
    min_group_samples[min_group_samples < 1] <- 1
    selected_indices <- integer(0)

    for (i in 1:nrow(group_counts)) {
      group_indices <- which(tmp$group == group_counts$group[i])
      selected_indices <- c(selected_indices, group_indices[sample.int(length(group_indices), min_group_samples[i])]) # sample(x) on a single number k would draw from 1:k
    }

    train <- tmp[selected_indices, ] %>% dplyr::mutate(set_split = "Train")
    test <- tmp[setdiff(1:nrow(tmp), selected_indices), ] %>% dplyr::mutate(set_split = "Test")
  }

  stopifnot(nrow(train) + nrow(test) == nrow(dt))

  # Pivot back to tidy dataframe

  tmp <- dplyr::bind_rows(train, test) %>%
    tidyr::pivot_longer(cols = -c("id", "group", "set_split"), names_to = "names", values_to = "values")

  # Check the classifier function argument and set default if NULL

  if(is.null(classifier)){
    classifier <- function(formula, data){
      mod <- e1071::svm(formula, data = data, kernel = "linear", scale = FALSE, probability = TRUE)
    }
  } else{
    if(length(names(formals(classifier))) != 2){
      stop("classifier should be a function with 2 arguments: 'formula' and 'data'.")
    }
    if(!identical(names(formals(classifier)), c("formula", "data"))){
      stop("classifier should be a function with 2 arguments: 'formula' and 'data'.")
    }
  }

  #------------------ Find good features to retain across resamples ---------------

  # Get number of cases in each set

  train_rows <- nrow(train)
  test_rows <- nrow(test)

  # Get proportion of samples in each group in train-test splits

  train_props <- tmp %>%
    dplyr::filter(.data$set_split == "Train") %>%
    dplyr::select(c(.data$id, .data$group)) %>%
    dplyr::distinct() %>%
    dplyr::reframe(counter = dplyr::n(),
                   .by = c(.data$group))

  test_props <- tmp %>%
    dplyr::filter(.data$set_split == "Test") %>%
    dplyr::select(c(.data$id, .data$group)) %>%
    dplyr::distinct() %>%
    dplyr::reframe(counter = dplyr::n(),
                   .by = c(.data$group))

  #-------------------------------------------------
  # Keep all features that have enough unique values
  # to not ruin models with resampling
  #-------------------------------------------------

  # Generate resamples

  message("Generating resampled data...\n")

  res_data <- 1:n_resamples %>%
    purrr::map(~ resample_data(tmp, train_rows = train_rows, test_rows = test_rows, train_props, test_props, .x))

  # Find only features across all resamples that have SD > 0

  good_features <- 1:n_resamples %>%
    purrr::map(~ find_good_features(res_data, .x)) %>%
    unlist()

  good_features <- data.frame(names = good_features) %>%
    dplyr::reframe(counter = n(), .by = c(.data$names)) %>%
    dplyr::filter(.data$counter == max(.data$counter)) %>%
    dplyr::pull(.data$names)

  # Filter each resample by the new "good" feature vector

  res_data <- 1:n_resamples %>%
    purrr::map(~ filter_good_features(res_data, .x, good_features = good_features))

  #---------------- Model fitting ----------------

  if(by_set){

    feature_set_names <- colnames(res_data[[1]]$Train)
    feature_set_names <- feature_set_names[!feature_set_names %in% c("group")]
    feature_set_names <- unique(gsub("_.*", "\\1", feature_set_names))

    iters <- tidyr::crossing(1:n_resamples, feature_set_names) %>%
      dplyr::rename(seed = 1, set_name = 2)

    if(use_null){
      # Compute main results

      if(is_parallel){
        old_plan <- future::plan(future::multisession, workers = n_workers)
        on.exit(future::plan(old_plan), add = TRUE) # Restore the caller's plan

        outs <- 1:nrow(iters) %>%
          furrr::future_map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier))

        # Compute null results

        message("\n")

        outs_null <- 1:nrow(iters) %>%
          furrr::future_map_dfr(~ fit_models(res_data, iters, .x, is_null_run = TRUE, classifier = classifier))

      } else{
        outs <- 1:nrow(iters) %>%
          purrr::map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier))

        # Compute null results

        message("\n")

        outs_null <- 1:nrow(iters) %>%
          purrr::map_dfr(~ fit_models(res_data, iters, .x, is_null_run = TRUE, classifier = classifier))
      }

      outs <- dplyr::bind_rows(outs, outs_null) %>%
        dplyr::mutate(feature_set = ifelse(.data$feature_set == "allfeatures", "All features", .data$feature_set)) %>%
        dplyr::arrange(.data$feature_set)

    } else{

      if(is_parallel){
        old_plan <- future::plan(future::multisession, workers = n_workers)
        on.exit(future::plan(old_plan), add = TRUE) # Restore the caller's plan

        outs <- 1:nrow(iters) %>%
          furrr::future_map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier)) %>%
          dplyr::mutate(feature_set = ifelse(.data$feature_set == "allfeatures", "All features", .data$feature_set))
      } else{
        outs <- 1:nrow(iters) %>%
          purrr::map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier)) %>%
          dplyr::mutate(feature_set = ifelse(.data$feature_set == "allfeatures", "All features", .data$feature_set))
      }
    }
  } else{

    feature_names <- unique(names(res_data[[1]]$Train))
    feature_names <- feature_names[!feature_names %in% "group"]

    iters <- tidyr::crossing(1:n_resamples, feature_names) %>%
      dplyr::rename(seed = 1, feature_name = 2)

    if(use_null){
      # Compute main results

      if(is_parallel){
        old_plan <- future::plan(future::multisession, workers = n_workers)
        on.exit(future::plan(old_plan), add = TRUE) # Restore the caller's plan

        outs <- 1:nrow(iters) %>%
          furrr::future_map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier))

        # Compute null results

        outs_null <- 1:nrow(iters) %>%
          furrr::future_map_dfr(~ fit_models(res_data, iters, .x, is_null_run = TRUE, classifier = classifier))

        outs <- dplyr::bind_rows(outs, outs_null)
      }
      else{
        outs <- 1:nrow(iters) %>%
          purrr::map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier))

        # Compute null results

        outs_null <- 1:nrow(iters) %>%
          purrr::map_dfr(~ fit_models(res_data, iters, .x, is_null_run = TRUE, classifier = classifier))

        outs <- dplyr::bind_rows(outs, outs_null)
      }
    } else{

      if(is_parallel){
        old_plan <- future::plan(future::multisession, workers = n_workers)
        on.exit(future::plan(old_plan), add = TRUE) # Restore the caller's plan

        outs <- 1:nrow(iters) %>%
          furrr::future_map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier))
      }
      else{
        outs <- 1:nrow(iters) %>%
          purrr::map_dfr(~ fit_models(res_data, iters, .x, is_null_run = FALSE, classifier = classifier))
      }
    }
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
