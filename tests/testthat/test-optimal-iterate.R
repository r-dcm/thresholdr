test_that("iteration works", {
  it_youden <- optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    weighting_method = "beta",
    precision = 10,
    optimal_method = "youden"
  )

  expect_equal(
    colnames(it_youden),
    c("threshold", "sensitivity", "specificity", "j_index", "distance")
  )
  expect_equal(typeof(it_youden$threshold), "double")
  expect_s3_class(it_youden$sensitivity, "rvar")
  expect_s3_class(it_youden$specificity, "rvar")
  expect_s3_class(it_youden$j_index, "rvar")
  expect_s3_class(it_youden$distance, "rvar")

  expect_equal(length(it_youden$threshold), 1L)
  expect_equal(posterior::ndraws(it_youden$sensitivity), 1000L)
  expect_equal(posterior::ndraws(it_youden$specificity), 1000L)
  expect_equal(posterior::ndraws(it_youden$j_index), 1000L)
  expect_equal(posterior::ndraws(it_youden$distance), 1000L)
})

test_that("additional criteria works", {
  it_topleft <- optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    weighting_method = "beta",
    optimal_method = "topleft",
    chains = 2,
    iter_retain = 125,
    additional_criterion = "roc_auc"
  )

  expect_equal(
    colnames(it_topleft),
    c(
      "threshold",
      "roc_auc",
      "sensitivity",
      "specificity",
      "j_index",
      "distance"
    )
  )
  expect_equal(typeof(it_topleft$threshold), "double")
  expect_s3_class(it_topleft$roc_auc, "rvar")
  expect_s3_class(it_topleft$sensitivity, "rvar")
  expect_s3_class(it_topleft$specificity, "rvar")
  expect_s3_class(it_topleft$j_index, "rvar")
  expect_s3_class(it_topleft$distance, "rvar")

  expect_equal(length(it_topleft$threshold), 1L)
  expect_equal(posterior::ndraws(it_topleft$roc_auc), 250L)
  expect_equal(posterior::ndraws(it_topleft$sensitivity), 250L)
  expect_equal(posterior::ndraws(it_topleft$specificity), 250L)
  expect_equal(posterior::ndraws(it_topleft$j_index), 250L)
  expect_equal(posterior::ndraws(it_topleft$distance), 250L)
})

test_that("metrics work", {
  it_topleft <- optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    optimal_method = "topleft",
    weighting_method = "distance",
    iter_retain = 25,
    metrics = yardstick::metric_set(
      yardstick::precision,
      yardstick::f_meas,
      yardstick::kap
    )
  )

  expect_equal(
    colnames(it_topleft),
    c("threshold", "precision", "f_meas", "kap")
  )
  expect_equal(typeof(it_topleft$threshold), "double")
  expect_s3_class(it_topleft$precision, "rvar")
  expect_s3_class(it_topleft$f_meas, "rvar")
  expect_s3_class(it_topleft$kap, "rvar")

  expect_equal(length(it_topleft$threshold), 1L)
  expect_equal(posterior::ndraws(it_topleft$precision), 100L)
  expect_equal(posterior::ndraws(it_topleft$f_meas), 100L)
  expect_equal(posterior::ndraws(it_topleft$kap), 100L)

  it_youden <- optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    optimal_method = "youden",
    weighting_method = "distance",
    additional_criterion = "gain_capture",
    chains = 2,
    iter_retain = 125,
    metrics = yardstick::metric_set(
      yardstick::recall,
      yardstick::ppv
    )
  )

  expect_equal(
    colnames(it_youden),
    c("threshold", "gain_capture", "recall", "ppv")
  )
  expect_equal(typeof(it_youden$threshold), "double")
  expect_s3_class(it_youden$gain_capture, "rvar")
  expect_s3_class(it_youden$recall, "rvar")
  expect_s3_class(it_youden$ppv, "rvar")

  expect_equal(length(it_youden$threshold), 1L)
  expect_equal(posterior::ndraws(it_youden$gain_capture), 250L)
  expect_equal(posterior::ndraws(it_youden$recall), 250L)
  expect_equal(posterior::ndraws(it_youden$ppv), 250L)
})

test_that("comparison thresholds work", {
  it_youden <- optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    optimal_method = "topleft",
    weighting_method = "distance",
    additional_criterion = "pr_auc",
    comp_thresholds = c(0.5, 0.8),
    iter_retain = 50,
    metrics = yardstick::metric_set(
      yardstick::sens,
      yardstick::spec,
      yardstick::ppv
    )
  )

  expect_equal(
    colnames(it_youden),
    c("threshold", "pr_auc", "sens", "spec", "ppv")
  )
  expect_equal(typeof(it_youden$threshold), "double")
  expect_s3_class(it_youden$pr_auc, "rvar")
  expect_s3_class(it_youden$sens, "rvar")
  expect_s3_class(it_youden$spec, "rvar")
  expect_s3_class(it_youden$ppv, "rvar")

  expect_equal(length(it_youden$threshold), 3L)
  expect_equal(
    vapply(it_youden$pr_auc, posterior::ndraws, integer(1)),
    c(200L, 200L, 200L)
  )
  expect_equal(
    vapply(
      it_youden$pr_auc,
      \(x) posterior::E(posterior::rvar_is_na(x)),
      double(1)
    ),
    c(0, 1, 1)
  )
  expect_equal(
    vapply(it_youden$sens, posterior::ndraws, integer(1)),
    c(200L, 200L, 200L)
  )
  expect_equal(
    vapply(
      it_youden$sens,
      \(x) posterior::E(posterior::rvar_is_na(x)),
      double(1)
    ),
    c(0, 0, 0)
  )
  expect_equal(
    vapply(it_youden$spec, posterior::ndraws, integer(1)),
    c(200L, 200L, 200L)
  )
  expect_equal(
    vapply(
      it_youden$spec,
      \(x) posterior::E(posterior::rvar_is_na(x)),
      double(1)
    ),
    c(0, 0, 0)
  )
  expect_equal(
    vapply(it_youden$ppv, posterior::ndraws, integer(1)),
    c(200L, 200L, 200L)
  )
  expect_equal(
    vapply(
      it_youden$ppv,
      \(x) posterior::E(posterior::rvar_is_na(x)),
      double(1)
    ),
    c(0, 0, 0)
  )
})

test_that("chains and diagnostics work", {
  it_logodds <- optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    optimal_method = "youden",
    weighting_method = "logodds",
    additional_criterion = "roc_auc",
    chains = 3,
    iter_burnin = 20,
    iter_retain = 40
  )

  expect_equal(posterior::ndraws(it_logodds$sensitivity), 120L)
  expect_equal(posterior::nchains(it_logodds$sensitivity), 3L)
  expect_type(attr(it_logodds, "converged"), "logical")

  diag <- attr(it_logodds, "diagnostics")
  expect_equal(
    colnames(diag),
    c("parameter", "rhat", "ess_bulk", "ess_tail", "converged")
  )
  expect_equal(diag$parameter, c("threshold", "roc_auc"))
  expect_true(all(is.finite(diag$rhat)))
  expect_type(diag$converged, "logical")
  expect_equal(attr(it_logodds, "converged"), all(diag$converged))

  it_single <- suppressWarnings(
    optimal_iterate(
      estimates = dcm_probs$att1$estimate,
      optimal_method = "youden",
      weighting_method = "distance",
      chains = 1,
      iter_burnin = 20,
      iter_retain = 40
    )
  )
  expect_equal(posterior::ndraws(it_single$sensitivity), 40L)
  expect_equal(attr(it_single, "diagnostics")$parameter, "threshold")
})

test_that("optimal threshold is first, then comparison thresholds", {
  it_youden <- suppressWarnings(
    optimal_iterate(
      estimates = dcm_probs$att1$estimate,
      optimal_method = "youden",
      weighting_method = "distance",
      chains = 2,
      iter_burnin = 10,
      iter_retain = 10,
      comp_thresholds = c(0.8, 0.05, 0.5)
    )
  )

  expect_equal(nrow(it_youden), 4L)
  expect_false(it_youden$threshold[1] %in% c(0.8, 0.05, 0.5))
  expect_equal(it_youden$threshold[-1], c(0.8, 0.05, 0.5))
})

test_that("undefined rhat is handled", {
  # all draws identical: chains agree perfectly
  expect_true(statistic_converged(matrix(0.5, 10, 2), rhat = NA_real_))
  # missing draws: convergence cannot be assessed
  draws <- matrix(runif(20), 10, 2)
  draws[1, 1] <- NA
  expect_false(statistic_converged(draws, rhat = NA_real_))
  # otherwise, compare to the 1.01 cut-off
  expect_true(statistic_converged(draws, rhat = 1.01))
  expect_false(statistic_converged(draws, rhat = 1.02))
  expect_false(statistic_converged(draws, rhat = Inf))

  # well-separated estimates give the same threshold at every iteration
  withr::local_seed(1213)
  expect_no_warning(
    it_constant <- optimal_iterate(
      estimates = c(rep(0.02, 50), rep(0.98, 50)),
      optimal_method = "youden",
      chains = 2,
      iter_burnin = 5,
      iter_retain = 10
    )
  )
  diag <- attr(it_constant, "diagnostics")
  expect_true(is.na(diag$rhat))
  expect_true(diag$converged)
  expect_true(attr(it_constant, "converged"))
})

# muffle convergence warnings from the short chains used in these tests
quiet_convergence <- function(expr) {
  withCallingHandlers(
    expr,
    thresholdr_warning_convergence = \(cnd) invokeRestart("muffleWarning")
  )
}

test_that("constraints work", {
  withr::local_seed(1213)
  it <- quiet_convergence(optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    optimal_method = "youden",
    chains = 2,
    iter_burnin = 20,
    iter_retain = 30,
    comp_thresholds = 0.5,
    constraints = constrain(fpr < .1)
  ))

  expect_equal(
    colnames(it),
    c(
      "threshold",
      "sensitivity",
      "specificity",
      "j_index",
      "distance",
      "fall_out",
      "constraints_met"
    )
  )
  expect_s3_class(it$constraints_met, "rvar")
  expect_equal(posterior::nchains(it$constraints_met), 2L)
  expect_equal(posterior::ndraws(it$constraints_met), 60L)
  expect_equal(attr(it, "feasible"), 1)
  expect_false(is.null(attr(it, "diagnostics")))
})

test_that("constraints don't change unconstrained iteration results", {
  withr::local_seed(1213)
  it_default <- quiet_convergence(optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    optimal_method = "youden",
    chains = 2,
    iter_burnin = 10,
    iter_retain = 10
  ))
  withr::local_seed(1213)
  it_null <- quiet_convergence(optimal_iterate(
    estimates = dcm_probs$att1$estimate,
    optimal_method = "youden",
    chains = 2,
    iter_burnin = 10,
    iter_retain = 10,
    constraints = NULL
  ))
  expect_identical(it_null, it_default)
  expect_null(attr(it_null, "feasible"))
})

test_that("infeasible iterations carry the threshold forward", {
  calls <- 0
  # feasible on odd calls only
  fake_optimal <- function(estimates, truth, constraints = NULL) {
    calls <<- calls + 1
    if (calls %% 2 == 1) 0.3 + calls / 1000 else NA_real_
  }
  chain <- iterate_chain(
    estimates = dcm_probs$att1$estimate,
    init = 0.5,
    chain_id = 1,
    optimal_function = fake_optimal,
    weight_function = generate_distance_wt_truth,
    iter_burnin = 0,
    iter_retain = 6,
    constraints = constrain(ppv >= .8)
  )

  expect_equal(chain$feasible, rep(c(TRUE, FALSE), 3))
  expect_equal(chain$threshold, c(.301, .301, .303, .303, .305, .305))
})

test_that("infeasible iterations are excluded with a warning", {
  withr::local_seed(1213)
  expect_warning(
    it <- quiet_convergence(optimal_iterate(
      estimates = dcm_probs$att1$estimate,
      optimal_method = "youden",
      chains = 2,
      iter_burnin = 10,
      iter_retain = 20,
      constraints = constrain(ppv >= 1, sensitivity >= .4)
    )),
    class = "thresholdr_warning_infeasible"
  )
  expect_gt(attr(it, "feasible"), 0)
  expect_lt(attr(it, "feasible"), 1)
})

test_that("an error is returned when no iteration is feasible", {
  withr::local_seed(1213)
  expect_snapshot(
    error = TRUE,
    optimal_iterate(
      estimates = dcm_probs$att1$estimate,
      optimal_method = "youden",
      chains = 2,
      iter_burnin = 5,
      iter_retain = 5,
      constraints = constrain(ppv >= 1, sensitivity >= .99)
    )
  )
})
