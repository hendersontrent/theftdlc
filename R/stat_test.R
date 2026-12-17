#' Calculate p-values for feature sets or features relative to an empirical null or each other using resampled t-tests
#'
#' @importFrom stats sd
#' @import dplyr
#' @importFrom correctR resampled_ttest
#'
#' @param data \code{data.frame} of raw classification accuracy results
#' @param iter_data \code{data.frame} containing the values to iterate over for seed and either feature name or set name
#' @param row_id \code{integer} denoting the row ID for \code{iter_data} to filter to
#' @param by_set \code{Boolean} specifying whether you want to compare feature sets (if \code{TRUE}) or individual features (if \code{FALSE}).
#' @param hypothesis \code{character} denoting whether p-values should be calculated for each feature set or feature (depending on \code{by_set} argument) individually relative to the null if \code{use_null = TRUE} in \code{tsfeature_classifier} through \code{"null"}, or whether pairwise comparisons between each set or feature should be conducted on main model fits only through \code{"pairwise"}.
#' @param metric \code{character} denoting the classification performance metric to use in statistical testing. Can be one of \code{"accuracy"}, \code{"precision"}, \code{"recall"}, \code{"f1"}. Defaults to \code{"accuracy"}
#' @param train_test_sizes \code{integer} vector containing the train and test set sample sizes
#' @param n_resamples \code{integer} denoting the number of resamples that were calculated
#' @returns object of class \code{data.frame}
#' @author Trent Henderson
#'

stat_test <- function(data, iter_data, row_id, by_set = FALSE, hypothesis, metric, train_test_sizes, n_resamples){

  message(paste0("Calculating comparison ", row_id, "/", nrow(iter_data)))

  # Filter input data

  iter_filt <- iter_data[row_id, , drop = FALSE]

  if(hypothesis == "null"){
    if(by_set){
      tmp_data <- data %>%
        dplyr::filter(.data$feature_set == iter_filt$feature_set)
    } else{
      tmp_data <- data %>%
        dplyr::filter(.data$names == iter_filt$names)
    }
  } else{
    if(by_set){
      tmp_data <- data %>%
        dplyr::filter(.data$feature_set %in% c(iter_filt$method_a, iter_filt$method_b))
    } else{
      tmp_data <- data %>%
        dplyr::filter(.data$names %in% c(iter_filt$names_a, iter_filt$names_b))
    }
    if("model_type" %in% colnames(tmp_data)){
      tmp_data <- tmp_data %>%
        dplyr::filter(.data$model_type == "Main") # Catch cases where null results were calculated but we don't want these in pairwise comparisons
    }
  }

  # Select only relevant columns and rename for easier use later

  tmp_data <- select_stat_cols(data = tmp_data, by_set = by_set, metric = metric, hypothesis = hypothesis)

  # Set up vectors

  if(hypothesis == "null"){
    x <- tmp_data %>% dplyr::filter(.data$model_type == "Main") %>% dplyr::pull(.data$mymetric)
    y <- tmp_data %>% dplyr::filter(.data$model_type == "Null") %>% dplyr::pull(.data$mymetric)
  } else{
    if(by_set){
      x <- tmp_data %>% dplyr::filter(.data$feature_set == iter_filt$method_a) %>% dplyr::pull(.data$mymetric)
      y <- tmp_data %>% dplyr::filter(.data$feature_set == iter_filt$method_b) %>% dplyr::pull(.data$mymetric)
    } else{
      x <- tmp_data %>% dplyr::filter(.data$names == iter_filt$names_a) %>% dplyr::pull(.data$mymetric)
      y <- tmp_data %>% dplyr::filter(.data$names == iter_filt$names_b) %>% dplyr::pull(.data$mymetric)
    }
  }

  # Calculate means for final dataframe

  x_mean <- mean(x, na.rm = TRUE)
  y_mean <- mean(y, na.rm = TRUE)

  # Do statistical test calculation. The test only needs the differences to vary, so it is fine for either x or y
  # to be constant (e.g., a feature that is always 100% accurate). The test is undefined if the differences are all
  # the same, unless they are all 0 (which is no evidence of a difference). The tolerance is for rounding error

  d <- x - y
  is_constant <- isTRUE(stats::sd(d, na.rm = TRUE) < 1e-10)

  if(is_constant && abs(mean(d, na.rm = TRUE)) > 1e-10){
    t_test <- data.frame(statistic = NA_real_, p.value = NA_real_)
  } else if(is_constant){
    t_test <- data.frame(statistic = 0, p.value = 1)
  } else if(hypothesis == "null"){
    t_test <- correctR::resampled_ttest(x = x, y = y, n = n_resamples, n1 = train_test_sizes[1], n2 = train_test_sizes[2],
                                        tailed = "one", greater = "x")
  } else{
    t_test <- correctR::resampled_ttest(x = x, y = y, n = n_resamples, n1 = train_test_sizes[1], n2 = train_test_sizes[2])
  }

  # Produce final dataframe

  if(hypothesis == "null"){
    if(by_set){
      outs <- data.frame(hypothesis = paste0(iter_filt$feature_set, " == own null"),
                         feature_set = iter_filt$feature_set, metric = metric, set_mean = x_mean, null_mean = y_mean,
                         t_statistic = t_test$statistic, p.value = t_test$p.value)
    } else{
      outs <- data.frame(hypothesis = paste0(iter_filt$names, " == own null"),
                         names = iter_filt$names, original_names = iter_filt$original_names,
                         feature_set = iter_filt$feature_set, metric = metric,
                         feature_mean = x_mean, null_mean = y_mean,
                         t_statistic = t_test$statistic, p.value = t_test$p.value)
    }
  } else{
    if(by_set){
      outs <- data.frame(hypothesis = paste0(iter_filt$method_a, " == ", iter_filt$method_b),
                         feature_set_a = iter_filt$method_a, feature_set_b = iter_filt$method_b, metric = metric,
                         set_a_mean = x_mean, set_b_mean = y_mean,
                         t_statistic = t_test$statistic, p.value = t_test$p.value)
    } else{
      outs <- data.frame(hypothesis = paste0(iter_filt$names_a, " == ", iter_filt$names_b),
                         names_a = iter_filt$names_a, names_b = iter_filt$names_b, metric = metric,
                         names_a_mean = x_mean, names_b_mean = y_mean,
                         t_statistic = t_test$statistic, p.value = t_test$p.value)
    }
  }

  return(outs)
}
