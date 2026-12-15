#' Methods for identifying optimal probability classification thresholds
#'
#' @return A vector of supported methods for identifying an optimal threshold.
#' @noRd
optimal_method_choices <- function() {
  c("youden", "topleft", "cz", "gmean", "iu", "minp")
}


#' Determine the function needed for each optimal threshold method
#'
#' @param method The method to use for finding the optimal threshold. Should be
#'   one of the values included in `optimal_method_choices()`.
#'
#' @return The function that corresponds to the chosen method.
#' @noRd
get_optimal_function <- function(method) {
  rlang::arg_match(method, values = optimal_method_choices())

  switch(
    method,
    "youden" = calc_youden,
    "topleft" = calc_topleft,
    "cz" = calc_cz,
    "gmean" = calc_gmean,
    "iu" = calc_iu,
    "minp" = calc_minp,
    cli::cli_abort("No function found for {.arg method = \"{method}\"}") # nocov
  )
}


#' Methods for generating weighted proficiency classifications
#'
#' @return A vector of supported methods for weighting proficiency
#'   classifications.
#' @noRd
weighting_method_choices <- function() {
  c("beta", "distance", "logodds")
}


#' Determine the function needed for each weighting method
#'
#' @param method The method to use for finding the optimal threshold. Should be
#'   one of the values included in `weighting_method_choices()`.
#'
#' @return The function that corresponds to the chosen method.
#' @noRd
get_weighting_function <- function(method) {
  rlang::arg_match(method, values = weighting_method_choices())

  switch(
    method,
    "beta" = generate_beta_wt_truth,
    "distance" = generate_distance_wt_truth,
    "logodds" = generate_logodds_wt_truth,
    cli::cli_abort("No function found for {.arg method = \"{method}\"}") # nocov
  )
}


#' Methods for approximating the optimal threshold
#'
#' @return A vector of supported methods for approximating an optimal threshold
#'   when true classifications are unknown.
#' @noRd
approx_method_choices <- function() {
  c("resample", "iterate")
}


#' Determine the function needed for each approximation method
#'
#' @param method The method to use for approximating the optimal threshold.
#'   Should be one of the values included in `approx_method_choices()`.
#'
#' @return The function that corresponds to the chosen method.
#' @noRd
get_approx_function <- function(method) {
  rlang::arg_match(method, values = approx_method_choices())

  switch(
    method,
    "resample" = optimal_resample,
    "iterate" = optimal_iterate,
    cli::cli_abort("No function found for {.arg method = \"{method}\"}") # nocov
  )
}


#' Metrics that can be used to constrain the optimal threshold
#'
#' @return A character vector of supported metric names for [constrain()].
#'   These are the yardstick class metric names (excluding aliases).
#' @noRd
constraint_metric_choices <- function() {
  names(constraint_metrics())
}


#' Aliases for constraint metrics
#'
#' @return A named character vector. Names are the aliases that can be used in
#'   [constrain()], and values are the metric names they resolve to. Aliases
#'   for sensitivity and specificity resolve to `sensitivity` and
#'   `specificity` so they match the default performance metrics.
#' @noRd
constraint_metric_aliases <- function() {
  c(
    sens = "sensitivity",
    tpr = "sensitivity",
    spec = "specificity",
    tnr = "specificity",
    fpr = "fall_out",
    fnr = "miss_rate",
    f1 = "f_meas"
  )
}


#' Registry of metrics that can be used to constrain the optimal threshold
#'
#' Each metric is a vectorized function of the binary confusion counts, so that
#' a metric can be calculated for every candidate threshold at once. The
#' formulas mirror the binary implementations in
#' [yardstick][yardstick::yardstick-package], including the cases in which
#' yardstick returns `NA` (e.g., precision when there are no predicted events).
#' `ppv` and `npv` use the sample prevalence, and `f_meas` uses `beta = 1`.
#'
#' @return A named list. Each element is a list with `fn`, a function of
#'   `tp`, `fp`, `tn`, and `fn` (the counts of true positives, false
#'   positives, true negatives, and false negatives), and `range`, the minimum
#'   and maximum possible values of the metric.
#' @noRd
constraint_metrics <- function() {
  list(
    accuracy = list(
      fn = \(tp, fp, tn, fn) (tp + tn) / (tp + fp + tn + fn),
      range = c(0, 1)
    ),
    bal_accuracy = list(
      fn = \(tp, fp, tn, fn) (cm_sens(tp, fn) + cm_spec(tn, fp)) / 2,
      range = c(0, 1)
    ),
    detection_prevalence = list(
      fn = \(tp, fp, tn, fn) (tp + fp) / (tp + fp + tn + fn),
      range = c(0, 1)
    ),
    detection_rate = list(
      fn = \(tp, fp, tn, fn) tp / (tp + fp + tn + fn),
      range = c(0, 1)
    ),
    f_meas = list(
      fn = \(tp, fp, tn, fn) {
        prec <- cm_precision(tp, fp)
        rec <- cm_recall(tp, fn)
        f <- (2 * prec * rec) / (prec + rec)
        f[!is.na(prec) & !is.na(rec) & prec == 0 & rec == 0] <- 0
        f
      },
      range = c(0, 1)
    ),
    fall_out = list(
      fn = \(tp, fp, tn, fn) 1 - cm_spec(tn, fp),
      range = c(0, 1)
    ),
    j_index = list(
      fn = \(tp, fp, tn, fn) cm_sens(tp, fn) + cm_spec(tn, fp) - 1,
      range = c(-1, 1)
    ),
    kap = list(
      fn = \(tp, fp, tn, fn) {
        n <- tp + fp + tn + fn
        p_obs <- (tp + tn) / n
        p_exp <- (((tp + fp) * (tp + fn)) + ((fn + tn) * (fp + tn))) / n^2
        (p_obs - p_exp) / (1 - p_exp)
      },
      range = c(-1, 1)
    ),
    markedness = list(
      fn = \(tp, fp, tn, fn) {
        cm_precision(tp, fp) + cm_precision(tn, fn) - 1
      },
      range = c(-1, 1)
    ),
    mcc = list(
      fn = \(tp, fp, tn, fn) {
        d1 <- tp + fp
        d2 <- tp + fn
        d3 <- tn + fp
        d4 <- tn + fn
        # use doubles to avoid integer overflow in the product
        mcc <- ((tp * tn) - (fp * fn)) /
          sqrt(as.double(d1) * as.double(d2) * as.double(d3) * as.double(d4))
        mcc[d1 == 0 | d2 == 0 | d3 == 0 | d4 == 0] <- NA_real_
        mcc
      },
      range = c(-1, 1)
    ),
    miss_rate = list(
      fn = \(tp, fp, tn, fn) 1 - cm_sens(tp, fn),
      range = c(0, 1)
    ),
    npv = list(
      fn = \(tp, fp, tn, fn) {
        prev <- (tp + fn) / (tp + fp + tn + fn)
        sens <- cm_sens(tp, fn)
        spec <- cm_spec(tn, fp)
        (spec * (1 - prev)) / (((1 - sens) * prev) + (spec * (1 - prev)))
      },
      range = c(0, 1)
    ),
    ppv = list(
      fn = \(tp, fp, tn, fn) {
        prev <- (tp + fn) / (tp + fp + tn + fn)
        sens <- cm_sens(tp, fn)
        spec <- cm_spec(tn, fp)
        (sens * prev) / ((sens * prev) + ((1 - spec) * (1 - prev)))
      },
      range = c(0, 1)
    ),
    precision = list(
      fn = \(tp, fp, tn, fn) cm_precision(tp, fp),
      range = c(0, 1)
    ),
    recall = list(
      fn = \(tp, fp, tn, fn) cm_recall(tp, fn),
      range = c(0, 1)
    ),
    roc_dist = list(
      fn = \(tp, fp, tn, fn) {
        sqrt((1 - cm_sens(tp, fn))^2 + (1 - cm_spec(tn, fp))^2)
      },
      range = c(0, sqrt(2))
    ),
    sedi = list(
      fn = \(tp, fp, tn, fn) {
        # bound the rates away from 0 and 1, as in yardstick
        small <- 1e-9
        hit <- pmax(pmin(cm_sens(tp, fn), 1 - small), small)
        fa <- pmax(pmin(1 - cm_spec(tn, fp), 1 - small), small)
        (log(fa) - log(hit) - log(1 - fa) + log(1 - hit)) /
          (log(fa) + log(hit) + log(1 - fa) + log(1 - hit))
      },
      range = c(-1, 1)
    ),
    sensitivity = list(
      fn = \(tp, fp, tn, fn) cm_sens(tp, fn),
      range = c(0, 1)
    ),
    specificity = list(
      fn = \(tp, fp, tn, fn) cm_spec(tn, fp),
      range = c(0, 1)
    )
  )
}


#' Confusion matrix building blocks for constraint metrics
#'
#' @param tp,fp,tn,fn Counts of true positives, false positives, true
#'   negatives, and false negatives.
#'
#' @return A numeric vector. `cm_precision()` and `cm_recall()` return `NA`
#'   when their denominator is zero, matching yardstick.
#' @noRd
cm_sens <- function(tp, fn) {
  tp / (tp + fn)
}

#' @rdname cm_sens
#' @noRd
cm_spec <- function(tn, fp) {
  tn / (tn + fp)
}

#' @rdname cm_sens
#' @noRd
cm_precision <- function(tp, fp) {
  out <- tp / (tp + fp)
  out[(tp + fp) == 0] <- NA_real_
  out
}

#' @rdname cm_sens
#' @noRd
cm_recall <- function(tp, fn) {
  out <- tp / (tp + fn)
  out[(tp + fn) == 0] <- NA_real_
  out
}
