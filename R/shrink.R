#' Use a cross validated penalized maximum likelihood generalized linear model to perform feature selection
#'
#' @importFrom rlang .data
#' @importFrom stats coef
#' @importFrom tibble column_to_rownames
#' @importFrom dplyr %>% select mutate filter
#' @importFrom tidyr pivot_wider
#' @importFrom glmnet cv.glmnet
#'
#' @param data \code{feature_calculations} object containing the raw feature matrix produced by \code{theft::calculate_features}. Features with any missing or infinite values are removed (with a message) as \code{glmnet} can't use them
#' @param threshold \code{character} denoting whether to retain features that have at least one non-zero coefficient \code{"one"} across all group levels or features that have non-zero coefficients across all group levels \code{"all"}. Applicable to multinomial case only. Defaults to \code{"one"} for less aggressive filtering
#' @param plot \code{Boolean} whether to draw the misclassification error lambda plot for a \code{cv.glmnet} object. Defaults to \code{FALSE}
#' @param seed \code{integer} to fix R's random number generator to ensure reproducibility, as cross validation folds are random. Defaults to \code{123}
#' @param ... arguments to be passed to \code{glmnet::cv.glmnet}
#' @return \code{feature_calculations} object containing a data frame of the reduced feature set
#' @author Trent Henderson
#' @export
#' @examples
#'
#' library(theft)
#'
#' features <- theft::calculate_features(theft::simData,
#'   feature_set = "catch22")
#'
#' best_features <- shrink(features)
#'

shrink <- function(data, threshold = c("one", "all"), plot = FALSE, seed = 123, ...){

  stopifnot(inherits(data, "feature_calculations") == TRUE)
  threshold <- match.arg(threshold)
  '%ni%' <- Negate('%in%')

  if("group" %ni% colnames(data)){
    stop("data must include a group column to perform feature selection.")
  }

  #--------------- Fit model -------------

  # Check number of classes

  num_classes <- length(unique(data[, c("group")]))

  if(num_classes < 2){
    stop("Data must have >= 2 groups.")
  }

  if(num_classes == 2){
    the_family <- "binomial"
  }

  if(num_classes > 2){
    the_family <- "multinomial"
  }

  # Widen model matrix and pull out response (class) vector

  X <- data %>%
    dplyr::mutate(group = as.factor(as.character(.data$group)),
                  names = paste0(.data$feature_set, "_", .data$names)) %>%
    dplyr::select(c(.data$id, .data$group, .data$names, .data$values)) %>%
    tidyr::pivot_wider(id_cols = c("id", "group"), names_from = "names", values_from = "values") %>%
    tibble::column_to_rownames(var = "id")

  y <- X %>%
    dplyr::select("group") %>%
    dplyr::pull("group")

  X <- X %>%
    dplyr::select(-c("group"))

  X <- as.matrix(X)
  is_complete <- colSums(!is.finite(X)) == 0 # Delete features with NAs or infinite values as {glmnet} requires it

  if(!any(is_complete)){
    stop("All features have missing or infinite values.")
  }

  if(!all(is_complete)){
    message(paste(sum(!is_complete), "features omitted due to missing or infinite values"))
  }

  X <- X[, is_complete, drop = FALSE]
  y <- as.vector(y)

  # {glmnet} needs at least two columns, so add a constant (which always gets a coefficient of 0) if there is only one feature

  if(ncol(X) == 1){
    X <- cbind(X, 0)
  }

  # Fit model

  withr::local_seed(seed) # Restores the caller's RNG state on exit
  mod <- glmnet::cv.glmnet(X, y, family = the_family, type.measure = "class", ...)

  if(plot){
    plot(mod)
  }

  # Pull out coefficients

  coefs <- stats::coef(mod)

  #--------------- Filter to important features -------------

  # Find features with a non-zero coefficient. There is one set of coefficients if binomial, or one for each class if multinomial

  if(the_family == "binomial"){
    coefs <- list(coefs)
  }

  nonzero <- rowSums(sapply(coefs, function(x){x[, 1] != 0}))

  if(threshold == "one"){
    important <- names(nonzero)[nonzero > 0]
  } else{
    important <- names(nonzero)[nonzero == length(coefs)]
  }

  # Perform final filtering of initial feature data

  tmp_all_features <- data %>%
    dplyr::filter(paste0(.data$feature_set, "_", .data$names) %in% important)

  return(tmp_all_features)
}
