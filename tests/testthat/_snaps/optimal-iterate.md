# an error is returned when no iteration is feasible

    Code
      optimal_iterate(estimates = dcm_probs$att1$estimate, optimal_method = "youden",
      chains = 2, iter_burnin = 5, iter_retain = 5, constraints = constrain(ppv >= 1,
      sensitivity >= 0.99))
    Condition
      Error in `optimal_iterate()`:
      ! No threshold satisfied the constraints in any iteration.
      i Try less strict constraints.

