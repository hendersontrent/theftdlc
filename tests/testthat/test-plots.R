context("test-plots")

make_plot_data <- function(n_classes = 2, sets = list(setx = c("f1", "f2", "f3")), n_per_class = 10, seed = 1){
  set.seed(seed)
  groups <- rep(paste0("class", seq_len(n_classes)), each = n_per_class)
  ids <- paste0("ts", seq_along(groups))
  out <- do.call(rbind, lapply(names(sets), function(s){
    do.call(rbind, lapply(sets[[s]], function(f){
      data.frame(id = ids, group = groups, feature_set = s, names = f, values = stats::rnorm(length(ids)))
    }))
  }))
  structure(out, class = c("feature_calculations", "data.frame"))
}

# Every plot is drawn to a null device, as dropped points are only reported at that stage

draw <- function(p){
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  print(p)
  invisible(p)
}

test_that("every class gets a colour regardless of how many there are", {

  for(n_classes in c(2, 8, 9, 12)){

    feats <- make_plot_data(n_classes)

    plots <- list(plot(feats, type = "violin", feature_names = "f1"),
                  plot(feats, type = "box", feature_names = "f1"),
                  plot(project(feats)),
                  plot(project(feats, low_dim_method = "ClassicalMDS")))

    for(p in plots){
      expect_no_warning(draw(p))

      for(i in seq_along(p$layers)){
        layer <- ggplot2::layer_data(p, i)
        aesthetic <- ifelse(i == 1 && "fill" %in% names(layer) && length(unique(layer$fill)) > 1, "fill", "colour")
        expect_equal(length(unique(layer[[aesthetic]])), n_classes)
        expect_false(any(is.na(layer[[aesthetic]]) | layer[[aesthetic]] == "grey50"))
      }
    }
  }
})

test_that("the quality plot keeps features with the same name in different sets separate", {

  feats <- make_plot_data(sets = list(setx = c("f1", "f2"), sety = c("f1", "f2")))
  feats$values[feats$feature_set == "sety" & feats$names == "f1"] <- NaN

  p <- draw(plot(feats, type = "quality"))
  expect_equal(sort(unique(p$data$names)), c("setx_f1", "setx_f2", "sety_f1", "sety_f2"))
  expect_equal(p$data$props, rep(1, 4))
  expect_equal(as.character(p$data$quality[p$data$names == "sety_f1"]), "NaN")
  expect_equal(as.character(p$data$quality[p$data$names == "setx_f1"]), "Good")
})

test_that("correlation and matrix plots work when every time series has a missing value", {

  feats <- make_plot_data(sets = list(setx = paste0("f", 1:6)))
  ids <- unique(feats$id)

  # f1 to f4 each have missing values for a different quarter of the time series

  for(i in seq_along(ids)){
    feats$values[feats$id == ids[i] & feats$names == paste0("f", i %% 4 + 1)] <- c(NaN, Inf)[i %% 2 + 1]
  }

  # Correlations use all of the time series with values for both features

  p <- draw(plot(feats, type = "cor"))
  x <- feats$values[feats$names == "f1"]
  y <- feats$values[feats$names == "f2"]
  ok <- is.finite(x) & is.finite(y)
  expect_equal(nrow(p$data), 36)
  expect_equal(p$data$value[p$data$Var1 == "setx_f1" & p$data$Var2 == "setx_f2"], abs(stats::cor(x[ok], y[ok])))

  expect_message(p <- draw(plot(feats, type = "matrix")), "4 features omitted")
  expect_equal(sort(unique(as.character(p$data$names))), c("setx_f5", "setx_f6"))

  # Pairs of features that are never both available have no correlation

  feats <- make_plot_data(sets = list(setx = paste0("f", 1:4)))
  feats$values[feats$names == "f1" & feats$id %in% ids[1:10]] <- NaN
  feats$values[feats$names == "f2" & feats$id %in% ids[11:20]] <- NaN
  expect_message(p <- draw(plot(feats, type = "cor")), "1 features omitted")
  expect_equal(nrow(p$data), 9)
  expect_false(anyNA(p$data$value))

  expect_error(suppressMessages(plot(feats[feats$names %in% c("f1", "f2"), ], type = "cor")), "At least 2 features")
})
