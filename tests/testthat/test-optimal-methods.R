test_that("youden works", {
  att1 <- calc_youden(
    estimates = dcm_probs$att1$estimate,
    truth = dcm_probs$att1$truth
  )
  expect_equal(typeof(att1), "double")
  expect_true(0 <= att1 && att1 <= 1)

  att2 <- calc_youden(
    estimates = dcm_probs$att2$estimate,
    truth = dcm_probs$att2$truth
  )
  expect_equal(typeof(att2), "double")
  expect_true(0 <= att2 && att2 <= 1)

  att3 <- calc_youden(
    estimates = dcm_probs$att3$estimate,
    truth = dcm_probs$att3$truth
  )
  expect_equal(typeof(att3), "double")
  expect_true(0 <= att3 && att3 <= 1)
})

test_that("topleft works", {
  att1 <- calc_topleft(
    estimates = dcm_probs$att1$estimate,
    truth = dcm_probs$att1$truth
  )
  expect_equal(typeof(att1), "double")
  expect_true(0 <= att1 && att1 <= 1)

  att2 <- calc_topleft(
    estimates = dcm_probs$att2$estimate,
    truth = dcm_probs$att2$truth
  )
  expect_equal(typeof(att2), "double")
  expect_true(0 <= att2 && att2 <= 1)

  att3 <- calc_topleft(
    estimates = dcm_probs$att3$estimate,
    truth = dcm_probs$att3$truth
  )
  expect_equal(typeof(att3), "double")
  expect_true(0 <= att3 && att3 <= 1)
})

test_that("concordance probability works", {
  att1 <- calc_cz(
    estimates = dcm_probs$att1$estimate,
    truth = dcm_probs$att1$truth
  )
  expect_equal(typeof(att1), "double")
  expect_true(0 <= att1 && att1 <= 1)

  att2 <- calc_cz(
    estimates = dcm_probs$att2$estimate,
    truth = dcm_probs$att2$truth
  )
  expect_equal(typeof(att2), "double")
  expect_true(0 <= att2 && att2 <= 1)

  att3 <- calc_cz(
    estimates = dcm_probs$att3$estimate,
    truth = dcm_probs$att3$truth
  )
  expect_equal(typeof(att3), "double")
  expect_true(0 <= att3 && att3 <= 1)
})

test_that("index of union works", {
  att1 <- calc_iu(
    estimates = dcm_probs$att1$estimate,
    truth = dcm_probs$att1$truth
  )
  expect_equal(typeof(att1), "double")
  expect_true(0 <= att1 && att1 <= 1)

  att2 <- calc_iu(
    estimates = dcm_probs$att2$estimate,
    truth = dcm_probs$att2$truth
  )
  expect_equal(typeof(att2), "double")
  expect_true(0 <= att2 && att2 <= 1)

  att3 <- calc_iu(
    estimates = dcm_probs$att3$estimate,
    truth = dcm_probs$att3$truth
  )
  expect_equal(typeof(att3), "double")
  expect_true(0 <= att3 && att3 <= 1)
})

test_that("g-mean works", {
  att1 <- calc_gmean(
    estimates = dcm_probs$att1$estimate,
    truth = dcm_probs$att1$truth
  )
  expect_equal(typeof(att1), "double")
  expect_true(0 <= att1 && att1 <= 1)

  att2 <- calc_gmean(
    estimates = dcm_probs$att2$estimate,
    truth = dcm_probs$att2$truth
  )
  expect_equal(typeof(att2), "double")
  expect_true(0 <= att2 && att2 <= 1)

  att3 <- calc_gmean(
    estimates = dcm_probs$att3$estimate,
    truth = dcm_probs$att3$truth
  )
  expect_equal(typeof(att3), "double")
  expect_true(0 <= att3 && att3 <= 1)
})

test_that("minimum p-value works", {
  att1 <- calc_minp(
    estimates = dcm_probs$att1$estimate,
    truth = dcm_probs$att1$truth
  )
  expect_equal(typeof(att1), "double")
  expect_true(0 <= att1 && att1 <= 1)

  att2 <- calc_minp(
    estimates = dcm_probs$att2$estimate,
    truth = dcm_probs$att2$truth
  )
  expect_equal(typeof(att2), "double")
  expect_true(0 <= att2 && att2 <= 1)

  att3 <- calc_minp(
    estimates = dcm_probs$att3$estimate,
    truth = dcm_probs$att3$truth
  )
  expect_equal(typeof(att3), "double")
  expect_true(0 <= att3 && att3 <= 1)
})

test_that("constraints restrict the candidate thresholds", {
  est <- dcm_probs$att1$estimate
  tru <- dcm_probs$att1$truth
  ppv_at <- function(thr) {
    yardstick::ppv_vec(
      factor(tru, levels = c(0, 1)),
      factor(as.integer(est >= thr), levels = c(0, 1)),
      event_level = "second"
    )
  }

  for (method in optimal_method_choices()) {
    calc <- get_optimal_function(method)
    unconstrained <- calc(estimates = est, truth = tru)

    # NULL and non-binding constraints match the unconstrained threshold
    expect_identical(
      calc(estimates = est, truth = tru, constraints = NULL),
      unconstrained,
      info = method
    )
    expect_identical(
      calc(estimates = est, truth = tru, constraints = constrain(npv >= 0)),
      unconstrained,
      info = method
    )

    # binding constraints are satisfied
    constrained <- calc(
      estimates = est,
      truth = tru,
      constraints = constrain(ppv >= .95)
    )
    expect_true(ppv_at(unconstrained) < .95, info = method)
    expect_true(ppv_at(constrained) >= .95, info = method)
    expect_true(constrained > unconstrained, info = method)

    # impossible constraints return NA
    expect_identical(
      calc(
        estimates = est,
        truth = tru,
        constraints = constrain(ppv >= 1, sensitivity >= .99)
      ),
      NA_real_,
      info = method
    )
  }
})

test_that("constrained threshold is optimal among feasible thresholds", {
  est <- dcm_probs$att2$estimate
  tru <- dcm_probs$att2$truth
  cons <- constrain(fpr <= .05)

  roc <- roc_table(est, tru)
  feasible <- roc_feasible(roc, cons)
  youden <- roc$sensitivity + roc$specificity - 1
  expected <- roc$.threshold[feasible][which.max(youden[feasible])]

  expect_identical(
    calc_youden(estimates = est, truth = tru, constraints = cons),
    expected
  )
})
