#' Constrain the optimal threshold to meet performance requirements
#'
#' Create a set of performance constraints that a threshold must satisfy to be
#' considered optimal. For example, we may want the threshold that maximizes
#' Youden's J statistic, but only among thresholds that result in a positive
#' predictive value of at least .8. The constraints can be supplied to any of
#' the optimal threshold methods (e.g., [calc_youden()]), the approximation
#' methods ([optimal_resample()] and [optimal_iterate()]), or
#' [find_threshold()].
#'
#' @param ... One or more comparisons, each of the form
#'   `<metric> <operator> <value>` (e.g., `ppv >= .8` or `fpr < .1`).
#'   * `metric` must be the name of a metric listed in the details below.
#'   * `operator` must be one of `>=`, `>`, `<=`, or `<`.
#'   * `value` must evaluate to a single number within the range of the
#'     metric. It may refer to objects in the calling environment (e.g.,
#'     `ppv >= min_ppv`).
#'
#'   A threshold must satisfy every comparison to be considered.
#'
#' @details
#' All class metrics from [yardstick][yardstick::yardstick-package] are
#' supported, using the yardstick metric names:
#'
#' | Metric | Definition | Range |
#' |:---|:---|:---|
#' | `accuracy` | \eqn{(TP + TN) / n} | \[0, 1\] |
#' | `bal_accuracy` | \eqn{(sensitivity + specificity) / 2} | \[0, 1\] |
#' | `detection_prevalence` | \eqn{(TP + FP) / n} | \[0, 1\] |
#' | `detection_rate` | \eqn{TP / n} | \[0, 1\] |
#' | `f_meas` | Harmonic mean of precision and recall | \[0, 1\] |
#' | `fall_out` | \eqn{FP / (FP + TN)} | \[0, 1\] |
#' | `j_index` | \eqn{sensitivity + specificity - 1} | \[-1, 1\] |
#' | `kap` | Cohen's kappa | \[-1, 1\] |
#' | `markedness` | \eqn{precision + inverse\ precision - 1} | \[-1, 1\] |
#' | `mcc` | Matthews correlation coefficient | \[-1, 1\] |
#' | `miss_rate` | \eqn{FN / (TP + FN)} | \[0, 1\] |
#' | `npv` | \eqn{TN / (TN + FN)} | \[0, 1\] |
#' | `ppv` | \eqn{TP / (TP + FP)} | \[0, 1\] |
#' | `precision` | \eqn{TP / (TP + FP)} | \[0, 1\] |
#' | `recall` | \eqn{TP / (TP + FN)} | \[0, 1\] |
#' | `roc_dist` | Distance to the top-left corner of the ROC plot | \[0, \eqn{\sqrt{2}}\] |
#' | `sedi` | Symmetric extremal dependence index | \[-1, 1\] |
#' | `sensitivity` | \eqn{TP / (TP + FN)} | \[0, 1\] |
#' | `specificity` | \eqn{TN / (TN + FP)} | \[0, 1\] |
#'
#' The following aliases may also be used: `sens` and `tpr` for
#' `sensitivity`, `spec` and `tnr` for `specificity`, `fpr` (false positive
#' rate) for `fall_out`, `fnr` (false negative rate) for `miss_rate`, and `f1`
#' for `f_meas`. Aliases are converted to the metric names above.
#'
#' Metrics are calculated in the same way as yardstick. As in yardstick, `ppv`
#' and `npv` use the prevalence in the data, and `f_meas` weights precision
#' and recall equally (i.e., `beta = 1`). A threshold does not satisfy a
#' constraint if the metric is undefined at that threshold (e.g., `ppv` when
#' no respondents are classified as `1`).
#'
#' When true classifications are unknown, constraints are applied separately to
#' each set of generated "true" values (see [optimal_resample()] and
#' [optimal_iterate()] for details).
#'
#' @returns A `thresholdr_constraints` object.
#' @export
#' @examples
#' constrain(ppv >= .8)
#' constrain(ppv >= .8, fpr < .1)
#'
#' min_sens <- .7
#' constrain(sensitivity >= min_sens)
#'
#' calc_youden(
#'   estimates = dcm_probs$att1$estimate,
#'   truth = dcm_probs$att1$truth,
#'   constraints = constrain(ppv >= .95)
#' )
constrain <- function(...) {
  quos <- rlang::enquos(..., .ignore_empty = "all")
  if (length(quos) == 0) {
    cli::cli_abort(
      c(
        "{.fn constrain} requires at least one constraint.",
        i = "For example, {.code constrain(ppv >= .8)}."
      )
    )
  }

  arg_names <- names(quos)
  named <- !is.null(arg_names) & arg_names != ""
  if (any(named)) {
    cli::cli_abort(
      c(
        "Constraints must be comparisons, not named arguments.",
        x = "Found named argument{?s}: {.code {arg_names[named]}}.",
        i = "Did you mean {.code {arg_names[named][1]} >= ...}?"
      )
    )
  }

  parsed <- lapply(
    unname(quos),
    parse_constraint,
    call = rlang::current_env()
  )

  thresholdr_constraints(
    metric = vapply(parsed, \(x) x$metric, character(1)),
    operator = vapply(parsed, \(x) x$operator, character(1)),
    value = vapply(parsed, \(x) x$value, double(1))
  )
}


#' Parse a single constraint
#'
#' @param quo A quosure containing a comparison such as `ppv >= .8`.
#' @param call The call stack for error messages.
#'
#' @return A list with `metric` (the resolved metric name), `operator`, and
#'   `value`.
#' @noRd
parse_constraint <- function(quo, call = rlang::caller_env()) {
  expr <- rlang::quo_get_expr(quo)
  env <- rlang::quo_get_env(quo)
  label <- rlang::expr_deparse(expr, width = Inf)

  if (!rlang::is_call(expr, constraint_operator_choices(), n = 2)) {
    cli::cli_abort(
      c(
        "Each constraint must compare a metric to a value.",
        x = "{.code {label}} is not a valid constraint.",
        i = paste(
          "Use {.or {.code {constraint_operator_choices()}}}",
          "(e.g., {.code ppv >= .8})."
        )
      ),
      call = call
    )
  }

  operator <- rlang::call_name(expr)
  lhs <- expr[[2]]
  rhs <- expr[[3]]

  if (!rlang::is_symbol(lhs)) {
    cli::cli_abort(
      c(
        "The left side of each constraint must be a metric name.",
        x = "{.code {label}} has {.code {rlang::expr_deparse(lhs)}}.",
        i = "Put the metric first (e.g., {.code ppv >= .8})."
      ),
      call = call
    )
  }
  metric <- resolve_constraint_metric(
    rlang::as_string(lhs),
    label = label,
    call = call
  )

  value <- rlang::try_fetch(
    rlang::eval_tidy(rhs, env = env),
    error = \(cnd) {
      cli::cli_abort(
        "Can't evaluate the value in {.code {label}}.",
        parent = cnd,
        call = call
      )
    }
  )
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      is.na(value) ||
      !is.finite(value)
  ) {
    cli::cli_abort(
      c(
        "The value in each constraint must be a single number.",
        x = "{.code {label}} has a value of {.obj_type_friendly {value}}."
      ),
      call = call
    )
  }

  range <- constraint_metrics()[[metric]]$range
  if (value < range[1] || value > range[2]) {
    cli::cli_abort(
      c(
        "The value in each constraint must be within the range of the metric.",
        x = paste(
          "{.code {label}}: {.field {metric}} ranges from",
          "{format(range[1], digits = 4)} to {format(range[2], digits = 4)}."
        )
      ),
      call = call
    )
  }

  list(metric = metric, operator = operator, value = as.double(value))
}


#' Resolve a constraint metric name
#'
#' @param metric A metric name or alias.
#' @param label The deparsed constraint, for the error message.
#' @param call The call stack for the error message.
#'
#' @return The metric name from `constraint_metric_choices()`. An error is
#'   returned if `metric` is not a supported metric or alias.
#' @noRd
resolve_constraint_metric <- function(
  metric,
  label = metric,
  call = rlang::caller_env()
) {
  aliases <- constraint_metric_aliases()
  if (metric %in% names(aliases)) {
    return(unname(aliases[metric]))
  }
  if (metric %in% constraint_metric_choices()) {
    return(metric)
  }

  cli::cli_abort(
    c(
      "Unknown constraint metric {.val {metric}} in {.code {label}}.",
      i = "Supported metrics: {.val {constraint_metric_choices()}}.",
      i = "Supported aliases: {.val {names(aliases)}}."
    ),
    call = call
  )
}


#' Operators that can be used in constraints
#'
#' @return A character vector of comparison operators.
#' @noRd
constraint_operator_choices <- function() {
  c(">=", ">", "<=", "<")
}


#' The constraints class
#'
#' An S7 class holding the constraints created by [constrain()]. Each
#' constraint is one element of the parallel `metric`, `operator`, and `value`
#' properties.
#'
#' @noRd
thresholdr_constraints <- new_class(
  "thresholdr_constraints",
  package = "thresholdr",
  properties = list(
    metric = class_character,
    operator = class_character,
    value = class_double
  ),
  validator = function(self) {
    n <- length(self@metric)
    if (n == 0) {
      return("must contain at least one constraint")
    }
    if (length(self@operator) != n || length(self@value) != n) {
      return("@metric, @operator, and @value must be the same length")
    }
    bad_metric <- setdiff(self@metric, constraint_metric_choices())
    if (length(bad_metric) > 0) {
      return(paste("@metric contains unknown metrics:", toString(bad_metric)))
    }
    bad_op <- setdiff(self@operator, constraint_operator_choices())
    if (length(bad_op) > 0) {
      return(paste("@operator contains unknown operators:", toString(bad_op)))
    }
    if (anyNA(self@value)) {
      return("@value must not contain missing values")
    }
    NULL
  }
)

method(format, thresholdr_constraints) <- function(x, ...) {
  paste(x@metric, x@operator, vapply(x@value, format, character(1)))
}

method(print, thresholdr_constraints) <- function(x, ...) {
  n <- length(x@metric)
  cli::cat_line(cli::format_inline(
    "<thresholdr_constraints> {n} constraint{?s}"
  ))
  cli::cat_line(paste0("* ", format(x)))
  invisible(x)
}


#' Compare metric values to a constraint
#'
#' A small tolerance is used so that values that are equal to the constraint
#' value, up to floating point error, are treated as equal.
#'
#' @param x A numeric vector of metric values.
#' @param operator A comparison operator from `constraint_operator_choices()`.
#' @param value The constraint value.
#'
#' @return A logical vector the same length as `x`. Missing values in `x` are
#'   `FALSE`.
#' @noRd
compare_constraint <- function(x, operator, value) {
  tol <- sqrt(.Machine$double.eps)
  out <- switch(
    operator,
    ">=" = x >= value - tol,
    ">" = x > value + tol,
    "<=" = x <= value + tol,
    "<" = x < value - tol
  )
  out & !is.na(out)
}


#' Calculate whether constraints are met for confusion counts
#'
#' @param tp,fp Counts of true and false positives. May be vectors (e.g., one
#'   value per threshold or per draw).
#' @param n_pos,n_neg The number of `1` and `0` values in the truth. Either
#'   scalars or vectors the same length as `tp`.
#' @param constraints A `thresholdr_constraints` object.
#'
#' @return A logical vector the same length as `tp`, `TRUE` when every
#'   constraint is met.
#' @noRd
constraints_met <- function(tp, fp, n_pos, n_neg, constraints) {
  values <- confusion_metrics(
    tp = tp,
    fp = fp,
    n_pos = n_pos,
    n_neg = n_neg,
    metrics = unique(constraints@metric)
  )

  met <- rep(TRUE, length(tp))
  for (i in seq_along(constraints@metric)) {
    met <- met &
      compare_constraint(
        values[[constraints@metric[i]]],
        operator = constraints@operator[i],
        value = constraints@value[i]
      )
  }
  met
}


#' Calculate constraint metrics from confusion counts
#'
#' @inheritParams constraints_met
#' @param metrics A character vector of metric names from
#'   `constraint_metric_choices()`.
#'
#' @return A named list with one numeric vector per metric.
#' @noRd
confusion_metrics <- function(tp, fp, n_pos, n_neg, metrics) {
  registry <- constraint_metrics()
  tn <- n_neg - fp
  fn <- n_pos - tp

  rlang::set_names(
    lapply(metrics, \(m) registry[[m]]$fn(tp = tp, fp = fp, tn = tn, fn = fn)),
    metrics
  )
}
