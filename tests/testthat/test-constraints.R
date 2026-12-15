test_that("constrain() parses comparisons", {
  cons <- constrain(ppv >= .8, fall_out < .1, mcc > -0.2, npv <= 1)
  expect_true(S7::S7_inherits(cons, thresholdr_constraints))
  expect_equal(cons@metric, c("ppv", "fall_out", "mcc", "npv"))
  expect_equal(cons@operator, c(">=", "<", ">", "<="))
  expect_equal(cons@value, c(.8, .1, -.2, 1))
})

test_that("constrain() resolves aliases", {
  cons <- constrain(
    fpr < .1,
    fnr <= .2,
    tpr >= .7,
    tnr >= .6,
    sens > .5,
    spec > .5,
    f1 >= .5
  )
  expect_equal(
    cons@metric,
    c(
      "fall_out",
      "miss_rate",
      "sensitivity",
      "specificity",
      "sensitivity",
      "specificity",
      "f_meas"
    )
  )
})

test_that("constrain() evaluates values in the calling environment", {
  min_ppv <- .85
  cons <- constrain(ppv >= min_ppv, sensitivity >= min_ppv - .1)
  expect_equal(cons@value, c(.85, .75))

  make_cons <- function(x) constrain(ppv >= x)
  expect_equal(make_cons(.9)@value, .9)
})

test_that("constrain() checks inputs", {
  expect_snapshot(error = TRUE, constrain())
  expect_snapshot(error = TRUE, constrain(ppv = .8))
  expect_snapshot(error = TRUE, constrain(ppv == .8))
  expect_snapshot(error = TRUE, constrain(ppv))
  expect_snapshot(error = TRUE, constrain(.8 <= ppv))
  expect_snapshot(error = TRUE, constrain(auc >= .8))
  expect_snapshot(error = TRUE, constrain(ppv >= "high"))
  expect_snapshot(error = TRUE, constrain(ppv >= c(.8, .9)))
  expect_snapshot(error = TRUE, constrain(ppv >= NA))
  expect_snapshot(error = TRUE, constrain(ppv >= not_an_object))
  expect_snapshot(error = TRUE, constrain(ppv >= 1.2))
  expect_snapshot(error = TRUE, constrain(mcc >= -2))
})

test_that("constraints print", {
  expect_snapshot(constrain(ppv >= .8))
  expect_snapshot(constrain(ppv >= 1, fpr < .1, mcc >= -0.25))
  expect_equal(
    format(constrain(ppv >= 1, fpr < .1)),
    c("ppv >= 1", "fall_out < 0.1")
  )
})

test_that("constraint arguments are checked", {
  expect_snapshot(
    error = TRUE,
    calc_youden(
      estimates = dcm_probs$att1$estimate,
      truth = dcm_probs$att1$truth,
      constraints = list(ppv = .8)
    )
  )
  expect_snapshot(
    error = TRUE,
    optimal_resample(
      estimates = dcm_probs$att1$estimate,
      optimal_method = "youden",
      constraints = "ppv >= .8"
    )
  )
})

test_that("comparisons allow for floating point error", {
  x <- c(.8 - 1e-12, .8, .8 + 1e-12, .7, .9, NA, NaN)
  expect_equal(
    compare_constraint(x, ">=", .8),
    c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE)
  )
  expect_equal(
    compare_constraint(x, ">", .8),
    c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )
  expect_equal(
    compare_constraint(x, "<=", .8),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_equal(
    compare_constraint(x, "<", .8),
    c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("feasible thresholds are identified on the ROC curve", {
  est <- c(.1, .4, .35, .8)
  tru <- c(0L, 0L, 1L, 1L)
  roc <- roc_table(est, tru)

  expect_equal(roc$.threshold, c(-Inf, .1, .35, .4, .8, Inf))
  expect_equal(roc$tp, c(2, 2, 2, 1, 1, 0))
  expect_equal(roc$fp, c(2, 2, 1, 1, 0, 0))

  # ppv is .5, .5, .67, .5, 1, and undefined (no predicted 1s)
  expect_equal(
    roc_feasible(roc, constrain(ppv >= .6)),
    c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE)
  )

  # fall_out is 1, 1, .5, .5, 0, 0; the infinite thresholds are excluded
  expect_equal(
    roc_feasible(roc, constrain(fpr <= .5)),
    c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE)
  )

  # multiple constraints must all be met
  expect_equal(
    roc_feasible(roc, constrain(fpr <= .5, sensitivity >= 1)),
    c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)
  )
})

test_that("constraint metrics match yardstick", {
  withr::local_seed(1213)
  est <- round(runif(60), 2)
  tru <- rbern(60, prob = est)
  thresholds <- c(0, sort(unique(est)), 1.01)

  for (metric in constraint_metric_choices()) {
    ys_fun <- getExportedValue("yardstick", paste0(metric, "_vec"))
    ys_args <- if ("event_level" %in% names(formals(ys_fun))) {
      list(event_level = "second")
    } else {
      list()
    }

    for (thr in thresholds) {
      pred <- as.integer(est >= thr)
      expected <- suppressWarnings(
        rlang::exec(
          ys_fun,
          truth = factor(tru, levels = c(0, 1)),
          estimate = factor(pred, levels = c(0, 1)),
          !!!ys_args
        )
      )
      tp <- sum(pred == 1 & tru == 1)
      fp <- sum(pred == 1 & tru == 0)
      actual <- confusion_metrics(
        tp = tp,
        fp = fp,
        n_pos = sum(tru),
        n_neg = sum(1 - tru),
        metrics = metric
      )[[metric]]

      # treat NaN and NA the same
      expected <- if (is.na(expected)) NA_real_ else expected
      actual <- if (is.na(actual)) NA_real_ else actual
      expect_equal(
        actual,
        expected,
        info = paste0(metric, " at threshold ", thr)
      )
    }
  }
})

test_that("every yardstick class metric is supported", {
  exports <- getNamespaceExports("yardstick")
  class_metrics <- exports[vapply(
    exports,
    \(x) inherits(getExportedValue("yardstick", x), "class_metric"),
    logical(1)
  )]

  supported <- c(
    constraint_metric_choices(),
    names(constraint_metric_aliases())
  )
  expect_true(length(class_metrics) > 0)
  expect_equal(setdiff(class_metrics, supported), character(0))

  # aliases and metric names resolve to supported metrics
  expect_true(all(constraint_metric_aliases() %in% constraint_metric_choices()))
  expect_true(all(
    constraint_metric_choices() %in% getNamespaceExports("yardstick")
  ))
})

test_that("the constraints class validates its properties", {
  expect_snapshot(error = TRUE, thresholdr_constraints())
  expect_snapshot(
    error = TRUE,
    thresholdr_constraints(
      metric = c("ppv", "npv"),
      operator = ">=",
      value = c(.8, .8)
    )
  )
  expect_snapshot(
    error = TRUE,
    thresholdr_constraints(metric = "auc", operator = ">=", value = .8)
  )
  expect_snapshot(
    error = TRUE,
    thresholdr_constraints(metric = "ppv", operator = "==", value = .8)
  )
  expect_snapshot(
    error = TRUE,
    thresholdr_constraints(metric = "ppv", operator = ">=", value = NA_real_)
  )

  cons <- thresholdr_constraints(metric = "ppv", operator = ">=", value = .8)
  expect_equal(format(cons), "ppv >= 0.8")
})
