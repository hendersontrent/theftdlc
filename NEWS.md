# theftdlc 0.4.0

## Changes to results

The same code and seed can give different results to previous versions:

* `classify()` now stratifies the train-test split by class when `tt_labels = NULL`. Previously, it was a simple random sample, so classes could be unevenly represented in the test set of every resample. Results are unchanged if you supply `tt_labels`, other than for classifiers that use random numbers.
* `classify()` now sets the random seed before fitting each model, so classifiers that use random numbers give the same results each time, in serial or in parallel.
* `interval(type = "se")` now corrects for the overlap between resamples, in the same way as `compare_features()`. Intervals are wider than before (around 3 times wider with the default settings of `classify()`).
* `compare_features()` now returns a p-value for feature sets or features that have the same performance in every resample (e.g., 100% accuracy) instead of `NA`. The p-value is only `NA` if the difference being tested is the same non-zero value in every resample.
* The `hypothesis` column returned by `compare_features()` now states the null hypothesis being tested (e.g., `catch22 == own null`) instead of the alternative (e.g., `catch22 != own null`). Code that matches on the old text will need to be updated.
* `shrink()` has a new `seed` argument, which defaults to `123`. Previously, the features it selected could change each time it was run.
* `cluster()` and `project()` now treat infinite values as missing values. Previously, a single infinite value removed the whole feature, even if `na_removal = "sample"`.

## New features

* `classify()` has a new `predictor` argument for classifiers where `predict()` does not return class labels.
* `classify()` is faster and uses less memory.

## Bug fixes

* `classify()` now stops if a class has no `"Train"` entries in `tt_labels`. Previously, it silently replaced `tt_labels` with a random split.
* `classify()` now stops if a model's predictions are not class labels, instead of scoring them as if they were.
* `classify()` now warns if features are removed because they have missing or infinite values. `cluster()`, `project()`, and `shrink()` now report everything they remove.
* Feature sets with an underscore in their name now work in `classify()`, `compare_features()`, and `shrink()`.
* `shrink()` now works if there is only one feature.
* `cluster(clust_method = "mclust")` no longer needs `mclust` to be loaded first.
* Plots of data with more than 8 classes no longer drop the points of some classes.
* `plot(type = "quality")` no longer combines features from different sets that have the same name. Features are now labelled with their set, as in the other plots.
* `plot(type = "cor")` and `plot(type = "matrix")` now work if every time series has at least one missing value. Each correlation now uses every time series that has values for both features. Both plots now treat infinite values as missing values.
