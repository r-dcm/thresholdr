# constrain() checks inputs

    Code
      constrain()
    Condition
      Error in `constrain()`:
      ! `constrain()` requires at least one constraint.
      i For example, `constrain(ppv >= .8)`.

---

    Code
      constrain(ppv = 0.8)
    Condition
      Error in `constrain()`:
      ! Constraints must be comparisons, not named arguments.
      x Found named argument: `ppv`.
      i Did you mean `ppv >= ...`?

---

    Code
      constrain(ppv == 0.8)
    Condition
      Error in `constrain()`:
      ! Each constraint must compare a metric to a value.
      x `ppv == 0.8` is not a valid constraint.
      i Use `>=`, `>`, `<=`, or `<` (e.g., `ppv >= .8`).

---

    Code
      constrain(ppv)
    Condition
      Error in `constrain()`:
      ! Each constraint must compare a metric to a value.
      x `ppv` is not a valid constraint.
      i Use `>=`, `>`, `<=`, or `<` (e.g., `ppv >= .8`).

---

    Code
      constrain(0.8 <= ppv)
    Condition
      Error in `constrain()`:
      ! The left side of each constraint must be a metric name.
      x `0.8 <= ppv` has `0.8`.
      i Put the metric first (e.g., `ppv >= .8`).

---

    Code
      constrain(auc >= 0.8)
    Condition
      Error in `constrain()`:
      ! Unknown constraint metric "auc" in `auc >= 0.8`.
      i Supported metrics: "accuracy", "bal_accuracy", "detection_prevalence", "detection_rate", "f_meas", "fall_out", "j_index", "kap", "markedness", "mcc", "miss_rate", "npv", "ppv", "precision", "recall", "roc_dist", "sedi", "sensitivity", and "specificity".
      i Supported aliases: "sens", "tpr", "spec", "tnr", "fpr", "fnr", and "f1".

---

    Code
      constrain(ppv >= "high")
    Condition
      Error in `constrain()`:
      ! The value in each constraint must be a single number.
      x `ppv >= "high"` has a value of a string.

---

    Code
      constrain(ppv >= c(0.8, 0.9))
    Condition
      Error in `constrain()`:
      ! The value in each constraint must be a single number.
      x `ppv >= c(0.8, 0.9)` has a value of a double vector.

---

    Code
      constrain(ppv >= NA)
    Condition
      Error in `constrain()`:
      ! The value in each constraint must be a single number.
      x `ppv >= NA` has a value of `NA`.

---

    Code
      constrain(ppv >= not_an_object)
    Condition
      Error in `constrain()`:
      ! Can't evaluate the value in `ppv >= not_an_object`.
      Caused by error:
      ! object 'not_an_object' not found

---

    Code
      constrain(ppv >= 1.2)
    Condition
      Error in `constrain()`:
      ! The value in each constraint must be within the range of the metric.
      x `ppv >= 1.2`: ppv ranges from 0 to 1.

---

    Code
      constrain(mcc >= -2)
    Condition
      Error in `constrain()`:
      ! The value in each constraint must be within the range of the metric.
      x `mcc >= -2`: mcc ranges from -1 to 1.

# constraints print

    Code
      constrain(ppv >= 0.8)
    Output
      <thresholdr_constraints> 1 constraint
      * ppv >= 0.8

---

    Code
      constrain(ppv >= 1, fpr < 0.1, mcc >= -0.25)
    Output
      <thresholdr_constraints> 3 constraints
      * ppv >= 1
      * fall_out < 0.1
      * mcc >= -0.25

# constraint arguments are checked

    Code
      calc_youden(estimates = dcm_probs$att1$estimate, truth = dcm_probs$att1$truth,
      constraints = list(ppv = 0.8))
    Condition
      Error in `calc_youden()`:
      ! `constraints` must be `NULL` or created by `constrain()`.
      x `constraints` is a list.
      i For example, `constraints = constrain(ppv >= .8)`.

---

    Code
      optimal_resample(estimates = dcm_probs$att1$estimate, optimal_method = "youden",
      constraints = "ppv >= .8")
    Condition
      Error in `optimal_resample()`:
      ! `constraints` must be `NULL` or created by `constrain()`.
      x `constraints` is a string.
      i For example, `constraints = constrain(ppv >= .8)`.

# the constraints class validates its properties

    Code
      thresholdr_constraints()
    Condition
      Error in `thresholdr_constraints()`:
      ! <thresholdr::thresholdr_constraints> object is invalid:
      - must contain at least one constraint

---

    Code
      thresholdr_constraints(metric = c("ppv", "npv"), operator = ">=", value = c(0.8,
        0.8))
    Condition
      Error in `thresholdr_constraints()`:
      ! <thresholdr::thresholdr_constraints> object is invalid:
      - @metric, @operator, and @value must be the same length

---

    Code
      thresholdr_constraints(metric = "auc", operator = ">=", value = 0.8)
    Condition
      Error in `thresholdr_constraints()`:
      ! <thresholdr::thresholdr_constraints> object is invalid:
      - @metric contains unknown metrics: auc

---

    Code
      thresholdr_constraints(metric = "ppv", operator = "==", value = 0.8)
    Condition
      Error in `thresholdr_constraints()`:
      ! <thresholdr::thresholdr_constraints> object is invalid:
      - @operator contains unknown operators: ==

---

    Code
      thresholdr_constraints(metric = "ppv", operator = ">=", value = NA_real_)
    Condition
      Error in `thresholdr_constraints()`:
      ! <thresholdr::thresholdr_constraints> object is invalid:
      - @value must not contain missing values

