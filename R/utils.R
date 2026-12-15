#' Create a tibble of predictions
#'
#' @param estimate A vector of probability estimates.
#' @param truth A vector of `0` and `1` integers.
#'
#' @return A [tibble][tibble::tibble-package] with two columns and rows equal to
#'   the length of `estimate` and `truth`.
#'
#' @noRd
estimate_tibble <- function(estimate, truth) {
  tibble::tibble(
    estimate = estimate,
    truth = factor(truth, levels = c(0, 1))
  )
}


#' Create a grouped tibble of predictions for multiple draws
#'
#' @param estimate A vector of probability estimates.
#' @param truths A list of vectors of `0` and `1` integers. Each vector should
#'   be the same length as `estimate`.
#'
#' @return A [tibble][tibble::tibble-package], grouped by `.draw`, with three
#'   columns (`.draw`, `estimate`, and `truth`) and rows equal to
#'   `length(estimate) * length(truths)`.
#'
#' @noRd
draws_tibble <- function(estimate, truths) {
  tibble::tibble(
    .draw = rep(seq_along(truths), each = length(estimate)),
    estimate = rep(estimate, times = length(truths)),
    truth = factor(unlist(truths), levels = c(0, 1))
  ) |>
    dplyr::group_by(.data$.draw)
}


#' Calculate a class probability metric for each draw
#'
#' @param draws A grouped tibble created by `draws_tibble()`.
#' @param criterion_function A class probability metric function from
#'   [yardstick][yardstick::yardstick-package].
#'
#' @return A numeric vector with one value per draw.
#'
#' @noRd
draw_criterion <- function(draws, criterion_function) {
  criterion_function(
    draws,
    truth = "truth",
    "estimate",
    event_level = "second"
  ) |>
    dplyr::pull(".estimate") |>
    rep_len(dplyr::n_groups(draws))
}


#' Calculate performance metrics for each draw
#'
#' @param draws A grouped tibble created by `draws_tibble()`.
#' @param thresholds The thresholds to evaluate.
#' @param metrics Either `NULL` or a [yardstick::metric_set()].
#' @param constraints Optional. A `thresholdr_constraints` object. If
#'   provided, any constrained metrics that are not already in `metrics` are
#'   added after the other metrics, and a `constraints_met` column indicates
#'   whether every constraint was met (`1`) or not (`0`) for each draw and
#'   threshold.
#'
#' @return A [tibble][tibble::tibble-package] with one row per draw and
#'   threshold, and one column per metric.
#'
#' @noRd
draw_performance <- function(draws, thresholds, metrics, constraints = NULL) {
  perf_metrics <- add_constraint_metrics(metrics, constraints)

  perf <- probably::threshold_perf(
    draws,
    truth = "truth",
    estimate = "estimate",
    thresholds = thresholds,
    event_level = "second",
    metrics = perf_metrics
  ) |>
    dplyr::ungroup() |>
    dplyr::select(".draw", ".threshold", ".metric", ".estimate") |>
    tidyr::pivot_wider(names_from = ".metric", values_from = ".estimate")

  if (is.null(constraints)) {
    return(perf)
  }

  added <- setdiff(
    names(attr(perf_metrics, "metrics")),
    names(attr(metrics %||% default_metrics(), "metrics"))
  )
  perf |>
    dplyr::relocate(dplyr::all_of(added), .after = dplyr::last_col()) |>
    dplyr::left_join(
      draw_constraints(draws, thresholds = thresholds, constraints),
      by = c(".draw", ".threshold")
    )
}


#' Default performance metrics
#'
#' @return The [yardstick::metric_set()] used by [probably::threshold_perf()]
#'   when `metrics = NULL`.
#' @noRd
default_metrics <- function() {
  yardstick::metric_set(
    yardstick::sensitivity,
    yardstick::specificity,
    yardstick::j_index
  )
}


#' Add constrained metrics to a metric set
#'
#' @param metrics Either `NULL` or a [yardstick::metric_set()].
#' @param constraints Optional. A `thresholdr_constraints` object.
#'
#' @return If `constraints` is `NULL`, `metrics` unchanged. Otherwise, a
#'   [yardstick::metric_set()] that contains `metrics` (or the default
#'   metrics, if `metrics` is `NULL`), followed by the yardstick metric for each
#'   constrained metric that is not already included.
#' @noRd
add_constraint_metrics <- function(metrics, constraints) {
  if (is.null(constraints)) {
    return(metrics)
  }

  base <- attr(metrics %||% default_metrics(), "metrics")
  new_names <- setdiff(unique(constraints@metric), names(base))
  new <- rlang::set_names(
    lapply(new_names, \(m) getExportedValue("yardstick", m)),
    new_names
  )

  yardstick::metric_set(!!!c(base, new))
}


#' Calculate whether constraints are met for each draw
#'
#' @param draws A grouped tibble created by `draws_tibble()`.
#' @param thresholds The thresholds to evaluate.
#' @param constraints A `thresholdr_constraints` object.
#'
#' @return A [tibble][tibble::tibble-package] with columns `.draw`,
#'   `.threshold`, and `constraints_met` (a double, `1` if every constraint
#'   was met and `0` otherwise), with one row per draw and threshold.
#' @noRd
draw_constraints <- function(draws, thresholds, constraints) {
  draw_ids <- unique(draws$.draw)

  # `draws_tibble()` stacks the draws, so each column is one draw
  estimate <- matrix(draws$estimate, ncol = length(draw_ids))
  truth <- matrix(draws$truth == "1", ncol = length(draw_ids))
  n_pos <- colSums(truth)
  n_neg <- nrow(truth) - n_pos

  purrr::map(
    thresholds,
    \(thr) {
      pred <- estimate >= thr
      tp <- colSums(pred & truth)
      fp <- colSums(pred & !truth)
      tibble::tibble(
        .draw = draw_ids,
        .threshold = thr,
        constraints_met = as.double(
          constraints_met(tp, fp, n_pos, n_neg, constraints)
        )
      )
    }
  ) |>
    purrr::list_rbind()
}


#' Check that draws produced feasible thresholds
#'
#' @param feasible A logical vector with one value per draw (or retained
#'   iteration), `TRUE` when a threshold satisfied the constraints.
#' @param unit The unit of `feasible` for messages (e.g., `"sample"`).
#' @param call The call stack for the error message.
#'
#' @return Invisibly returns `feasible`. An error of class
#'   `thresholdr_error_infeasible` is returned if no value is feasible, and a
#'   warning of class `thresholdr_warning_infeasible` is issued if only some
#'   values are feasible.
#' @noRd
check_feasible <- function(feasible, unit, call = rlang::caller_env()) {
  n_total <- length(feasible)
  n_bad <- sum(!feasible)

  if (n_bad == n_total) {
    cli::cli_abort(
      c(
        "No threshold satisfied the constraints in any {unit}.",
        i = "Try less strict constraints."
      ),
      class = "thresholdr_error_infeasible",
      call = call
    )
  }

  if (n_bad > 0) {
    pct <- sprintf("%.1f%%", 100 * n_bad / n_total)
    cli::cli_warn(
      c(
        paste0(
          "No threshold satisfied the constraints in {n_bad} of {n_total} ",
          "{unit}s (",
          pct,
          ")."
        ),
        i = paste(
          "These {unit}s were excluded when averaging the optimal threshold.",
          "See {.code attr(x, \"feasible\")}."
        )
      ),
      class = "thresholdr_warning_infeasible"
    )
  }

  invisible(feasible)
}
