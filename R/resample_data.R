#' Helper function to find the train set rows of a resampled dataset
#'
#' @param groups \code{factor} of class labels with the original train set first, followed by the original test set
#' @param n_train \code{table} containing the number of cases of each class in the original train set
#' @param train_rows \code{integer} denoting the number of cases in the train set
#' @param seed \code{integer} denoting the resample index, which is also the fixed value for R's pseudorandom number generator
#' @return \code{integer} vector of row indices that make up the train set. All other rows make up the test set
#' @author Trent Henderson
#'

resample_rows <- function(groups, n_train, train_rows, seed){

  # Use pre-designated train-test split

  if(seed == 1){
    return(seq_len(train_rows))
  }

  # Randomly allocate the correct number of each class to train and test

  set.seed(seed)
  return(stratified_rows(groups, n_train = n_train))
}

#' Helper function to draw a random sample of rows with a set number from each class
#'
#' @param groups \code{factor} of class labels
#' @param n_train \code{table} containing the number of cases of each class to draw
#' @return \code{integer} vector of row indices
#' @author Trent Henderson
#'

stratified_rows <- function(groups, n_train){

  rows <- lapply(as.character(unique(groups)), function(i){
    feasible_rows <- which(groups == i)
    feasible_rows[sample.int(length(feasible_rows), size = n_train[[i]])] # sample(x) on a single number k would draw from 1:k
  })

  return(sort(unlist(rows)))
}
