#' Helper function to find features that are "good" (i.e., have SD > 0) in both the train and test set of a resample
#'
#' @importFrom stats sd
#'
#' @param features \code{list} of \code{numeric} vectors containing the values of each feature
#' @param train_idx \code{integer} vector of row indices that make up the train set
#' @return \code{character} vector of "good" feature names
#' @author Trent Henderson
#'

find_good_features <- function(features, train_idx){

  # isTRUE means that features with missing values are not "good"

  is_good <- vapply(features, function(x){
    isTRUE(stats::sd(x[train_idx]) > 0) && isTRUE(stats::sd(x[-train_idx]) > 0)
  }, logical(1))

  return(names(features)[is_good])
}

#' Helper function to list every feature along with the set it belongs to
#'
#' @importFrom rlang .data
#' @importFrom dplyr %>% distinct
#'
#' @param data \code{feature_calculations} object containing the raw feature matrix
#' @return \code{data.frame} containing the name used for each feature in models (\code{"<set>_<feature>"}), its original name, and its set
#' @author Trent Henderson
#'

get_feature_info <- function(data){

  info <- data %>%
    dplyr::distinct(.data$feature_set, .data$names)

  return(data.frame(names = paste0(info$feature_set, "_", info$names),
                    original_names = as.character(info$names),
                    feature_set = as.character(info$feature_set)))
}

#' Helper function to tell the user which features were removed prior to modelling and why
#'
#' @param data \code{feature_calculations} object containing the raw feature matrix of the cases that are used in modelling
#' @param good_features \code{character} vector containing the names of features that were kept
#' @return nothing. Called for its warning and message
#' @author Trent Henderson
#'

report_dropped_features <- function(data, good_features){

  n_usable <- tapply(is.finite(data$values), paste0(data$feature_set, "_", data$names), sum)
  dropped <- n_usable[!names(n_usable) %in% good_features]
  is_incomplete <- dropped < length(unique(data$id))

  describe <- function(x, reason){
    paste0(length(x), " of ", length(n_usable), " features removed due to ", reason, ": ",
           paste(x[seq_len(min(10, length(x)))], collapse = ", "), ifelse(length(x) > 10, ", ...", ""))
  }

  # Missing values are a warning, as a message would be lost amongst those for model fitting

  if(any(is_incomplete)){
    warning(describe(names(dropped)[is_incomplete], reason = "missing or infinite values"), call. = FALSE)
  }

  if(any(!is_incomplete)){
    message(describe(names(dropped)[!is_incomplete], reason = "being constant in the train or test set of at least one resample"), "\n")
  }
}
