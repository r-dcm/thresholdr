# Generate binary values from a vector of probabilities

For each probability a binary outcome is generated. In practice, it is
likely useful generate multiple truth values that can be tested.

## Usage

``` r
generate_truth(estimates, ...)

generate_beta_wt_truth(estimates, threshold = 0.5, ..., precision = 2)

generate_distance_wt_truth(estimates, threshold = 0.5, ...)

generate_logodds_wt_truth(estimates, threshold = 0.5, ...)
```

## Arguments

- estimates:

  A vector of probabilities.

- ...:

  Currently unused.

- threshold:

  For weighted generation, the probability classification threshold.

- precision:

  For Beta-weighted generation, the precision for the Beta distribution.
  See details for specifics.

## Value

An integer vector of `0` and `1`, the same length as `estimates`.

## Details

When generating truth values, `generate_truth()` uses
[`rbern()`](https://thresholdr.r-dcm.org/reference/rbern.md) to create
truth values from the supplied probabilities based on a Bernoulli
distribution.

When using a classification threshold other than .5, you may wish to
weight the truth generation process. For example, a proficiency estimate
of 0.7 should be more likely to result in a truth value of `1` if the
classification threshold is .5 than if the threshold is .8. There are
currently three weighting methods implemented: Beta-weighted,
distance-weighted, and log-odds-weighted. For all three methods, a
respondent with an estimate equal to the `threshold` has a .5
probability of a generated truth value of `1`.

For Beta-weighted generation we generate a series of random numbers from
a Beta distribution. The Beta distribution is defined by its median
(`threshold`) and `precision` (i.e., the mean is chosen such that the
median of the distribution is equal to `threshold`). For each
proficiency estimate, we draw a random value from the Beta distribution.
If the random value is less than the estimate, the generated truth value
is `1`, and `0` otherwise. When the `threshold` is .5 and the
`precision` is 2 (i.e., a flat Beta distribution), this method is
equivalent to unweighted generation.

For distance-weighted generation, the `threshold` is subtracted from
each proficiency estimate. We then add .5 to each difference, creating
new proficiency estimates. For example, if we specified a `threshold` of
0.6, respondents with an original proficiency estimate of .8 would have
a new proficiency estimate of `.8 - .6 + .5 = .7`. That, because the
classification threshold has increased, this respondent is less likely
to be classified as proficient. Respondents with an original estimate
equal to the `threshold` will always have a new estimate of .5. The new
estimates are then used to generate truth values using
[`rbern()`](https://thresholdr.r-dcm.org/reference/rbern.md). When the
`threshold` is set to .5, this method is equivalent to unweighted
generation.

For log-odds-weighted generation, the log-odds of the `threshold` are
subtracted from the log-odds of each proficiency estimate, and the
result is converted back to the probability scale. For example, if we
specified a `threshold` of 0.6, respondents with an original proficiency
estimate of .8 would have a new proficiency estimate of
`plogis(qlogis(.8) - qlogis(.6)) = .73`. This is equivalent to adjusting
the prior odds of proficiency, and unlike distance-weighted generation,
the new estimates never need to be truncated to remain within \[0, 1\].
The new estimates are then used to generate truth values using
[`rbern()`](https://thresholdr.r-dcm.org/reference/rbern.md). When the
`threshold` is set to .5, this method is equivalent to unweighted
generation.

To ensure that the generated values can be used to calculate a receiver
operating characteristic curve, all generation methods require that the
generated truth values include both `0` and `1` values. If a set of
generated values contains only `0` or only `1` values, the values are
re-generated, up to 100 attempts. If valid values cannot be generated
(e.g., if all `estimates` are 0), an error is returned. This requirement
is not applied when `estimates` is of length 1.

## Author

W. Jake Thompson

Jonathan A. Pedroza

## Examples

``` r
generate_truth(runif(10))
#>  [1] 0 1 1 0 0 0 0 0 1 0

generate_beta_wt_truth(runif(10), threshold = 0.7, precision = 5)
#>  [1] 0 0 1 0 1 1 0 0 0 0

generate_distance_wt_truth(runif(10), threshold = 0.6)
#>  [1] 0 1 1 1 0 0 1 0 0 0

generate_logodds_wt_truth(runif(10), threshold = 0.6)
#>  [1] 0 0 0 0 1 0 1 1 0 1
```
