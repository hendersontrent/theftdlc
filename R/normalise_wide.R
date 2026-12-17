#' Helper function to normalise features and convert them to a wide matrix without any missing values
#'
#' @importFrom rlang .data
#' @importFrom tibble column_to_rownames
#' @importFrom dplyr %>% select group_by mutate ungroup
#' @importFrom tidyr drop_na pivot_wider
#' @importFrom normaliseR normalise
#' @param data \code{feature_calculations} object containing the raw feature matrix produced by \code{theft::calculate_features}
#' @param norm_method \code{character} denoting the rescaling/normalising method to apply
#' @param unit_int \code{Boolean} whether to rescale into unit interval \code{[0,1]} after applying normalisation method
#' @param na_removal \code{character} defining the way to deal with missing and infinite values. Can be one of \code{"feature"} or \code{"sample"}
#' @return \code{data.frame} with a row for each time series and a column for each feature
#' @author Trent Henderson
#'

normalise_wide <- function(data, norm_method, unit_int, na_removal){

  # Treat infinite values as missing, as one of them would otherwise turn all values of that feature into NaN

  all_values <- data %>%
    dplyr::select(c("id", "names", "values", "feature_set")) %>%
    dplyr::mutate(values = ifelse(is.finite(.data$values), .data$values, NA_real_),
                  names = paste0(.data$feature_set, "_", .data$names)) # Same-named features from different sets are normalised separately

  normed <- all_values %>%
    tidyr::drop_na() %>%
    dplyr::group_by(.data$names) %>%
    dplyr::mutate(values = normaliseR::normalise(.data$values, norm_method = norm_method, unit_int = unit_int)) %>%
    dplyr::ungroup() %>%
    tidyr::drop_na()

  # Produce matrix

  wide_data <- normed %>%
    tidyr::pivot_wider(id_cols = "id", names_from = "names", values_from = "values") %>%
    tibble::column_to_rownames(var = "id")

  # Report features and samples that are already gone, as they have nothing left to normalise

  report_omitted(length(unique(all_values$names)) - ncol(wide_data), "features", "having no usable values (all missing, infinite, or constant)")
  report_omitted(length(unique(all_values$id)) - nrow(wide_data), "samples", "having no usable values for any feature")

  # Filter data

  n_features <- ncol(wide_data)
  n_samples <- nrow(wide_data)

  if(na_removal == "feature"){
    wide_data <- wide_data %>%
      dplyr::select(where(~!any(is.na(.))))
  } else{
    wide_data <- wide_data %>%
      tidyr::drop_na()
  }

  report_omitted(n_features - ncol(wide_data), "features", "NAs or infinite values")
  report_omitted(n_samples - nrow(wide_data), "samples", "NAs or infinite values")
  return(wide_data)
}

#' Helper function to tell the user how many features or samples were omitted
#'
#' @param n \code{integer} denoting the number omitted
#' @param what \code{character} denoting what was omitted
#' @param reason \code{character} denoting why
#' @return nothing. Called for its message
#' @author Trent Henderson
#'

report_omitted <- function(n, what, reason){
  if(n > 0){
    message(paste(n, what, "omitted due to", reason))
  }
}
