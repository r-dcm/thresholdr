# Package index

- [`find_threshold()`](https://thresholdr.r-dcm.org/reference/find_threshold.md)
  : Find the optimal probability classification threshold

## Approximation methods

- [`optimal_resample()`](https://thresholdr.r-dcm.org/reference/optimal_resample.md)
  : Use resampling to estimate an optimal probability threshold
- [`optimal_iterate()`](https://thresholdr.r-dcm.org/reference/optimal_iterate.md)
  : Use iteration to estimate an optimal probability threshold

## Optimal cut-point methods

- [`calc_cz()`](https://thresholdr.r-dcm.org/reference/calc_cz.md) :
  Concordance probability method
- [`calc_gmean()`](https://thresholdr.r-dcm.org/reference/calc_gmean.md)
  : G-mean method
- [`calc_iu()`](https://thresholdr.r-dcm.org/reference/calc_iu.md) :
  Index of union method
- [`calc_minp()`](https://thresholdr.r-dcm.org/reference/calc_minp.md) :
  Minimum p-value method
- [`calc_topleft()`](https://thresholdr.r-dcm.org/reference/calc_topleft.md)
  : Top-left statistic
- [`calc_youden()`](https://thresholdr.r-dcm.org/reference/calc_youden.md)
  : Youden's J statistic

## Miscellaneous helpers

- [`generate_truth()`](https://thresholdr.r-dcm.org/reference/generate_truth.md)
  [`generate_beta_wt_truth()`](https://thresholdr.r-dcm.org/reference/generate_truth.md)
  [`generate_distance_wt_truth()`](https://thresholdr.r-dcm.org/reference/generate_truth.md)
  [`generate_logodds_wt_truth()`](https://thresholdr.r-dcm.org/reference/generate_truth.md)
  : Generate binary values from a vector of probabilities
- [`rbern()`](https://thresholdr.r-dcm.org/reference/rbern.md) : Random
  Bernoulli draws
- [`shapes_to_muphi()`](https://thresholdr.r-dcm.org/reference/beta-conversion.md)
  [`muphi_to_shapes()`](https://thresholdr.r-dcm.org/reference/beta-conversion.md)
  : Convert between parametrizations of the Beta distribution
- [`create_roc()`](https://thresholdr.r-dcm.org/reference/create_roc.md)
  : Calculate a receiver operating characteristic curve

## Example data

- [`dcm_probs`](https://thresholdr.r-dcm.org/reference/dcm_probs.md) :
  Example probabilities from a diagnostic classification model
