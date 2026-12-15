# an error is returned when no sample is feasible

    Code
      optimal_resample(estimates = dcm_probs$att1$estimate, optimal_method = "youden",
      samples = 10, constraints = constrain(ppv >= 1, sensitivity >= 0.99))
    Condition
      Error in `optimal_resample()`:
      ! No threshold satisfied the constraints in any sample.
      i Try less strict constraints.

