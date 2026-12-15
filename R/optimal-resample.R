#' Use resampling to estimate an optimal probability threshold
#'
#' Use resampling to estimate an optimal probability classification threshold
#' when true classifications are unknown.
#'
#' @param estimates A vector of probabilities.
#' @param optimal_method The method for estimating the optimal threshold. One of
#'   `r paste0("\"", optimal_method_choices(), "\"", collapse = ", ")`.
#' @param samples The number of samples of generated true values to create.
#' @param weight_by Optional. If provided, must be a class probability metric
#'   from [yardstick][yardstick::yardstick-package]. Used to weight the optimal
#'   threshold from each resample when calculating the overall optimal threshold
#'   (see details below). If `NULL` (the default), all resamples are weighted
#'   equally.
#' @param comp_thresholds Additional threshold values to evaluate against the
#'   average optimal threshold (e.g., to compare the optimal threshold to a
#'   competing threshold such as 0.5). If `NULL` (the default), no additional
#'   thresholds are included in the performance evaluation.
#' @param metrics Either `NULL` or a [yardstick::metric_set()] with a list of
#'   performance metrics to calculate. The metrics should all be oriented
#'   towards hard class predictions (e.g., [yardstick::sensitivity()],
#'   [yardstick::accuracy()], [yardstick::recall()]) and not class
#'   probabilities. A set of default metrics is used when `NULL` (see
#'   [probably::threshold_perf()] for details).
#' @param constraints Optional. Performance constraints created with
#'   [constrain()] that the optimal threshold must satisfy (e.g.,
#'   `constrain(ppv >= .8)`). If `NULL` (the default), the optimal threshold is
#'   not constrained. See details below.
#'
#' @details
#' For each sample requested, a new vector of "true" values is generated using
#' [generate_truth()]. Then, the optimal threshold is calculated for each set of
#' generated "true" values using the specified `optimal_method`.
#'
#' The final optimal threshold is then calculated as the average of the
#' thresholds that were estimated for each sample. If desired, a distance-
#' weighted mean can be specified by supplying a class probability metric from
#' the [yardstick][yardstick::yardstick-package] (e.g., [yardstick::roc_auc()]).
#' When `weight_by` is specified, the chosen metric is computed for the
#' provided `estimates` and each sample of generated "true" values. For example,
#' we could calculate the area under the ROC curve (AUC) for each sample. The
#' weight given to each threshold is then determined by the distance of
#' corresponding AUC values from other AUC values (i.e., give less weight to
#' outlying metrics).
#'
#' Finally, the average threshold is applied to each of the generated samples of
#' "true" values to calculate performance metrics for each resample (e.g.,
#' sensitivity, specificity). In addition, we can also specify additional
#' thresholds to compare (`comp_thresholds`) that may be of interest (e.g.,
#' comparing our optimal threshold to the traditional threshold of 0.5). Thus,
#' the final returned object includes each of the investigated thresholds (i.e.,
#' the optimal threshold and any specified in `comp_thresholds`) and the
#' distribution of performance metrics across all resamples for each of the
#' thresholds. To change the metrics that are provided by default, specify new
#' `metrics`.
#'
#' ## Constraints
#'
#' When `constraints` are specified, they are applied separately to each
#' sample. That is, for each set of generated "true" values, only thresholds
#' that satisfy every constraint are considered, and the optimal threshold is
#' chosen from among them using the specified `optimal_method`. If no threshold
#' satisfies the constraints for a sample, that sample is excluded when
#' averaging the optimal threshold, and a warning is issued. An error is
#' returned if no threshold satisfies the constraints in any sample.
#'
#' Because the final threshold is an average across samples, it is not
#' guaranteed to satisfy the constraints in every sample. Therefore, the
#' returned object includes a `constraints_met` column, which contains the
#' distribution of whether every constraint was met (`1`) or not (`0`) across
#' all samples (including any samples excluded from the average). The mean of
#' `constraints_met` is the proportion of samples in which the threshold
#' satisfies the constraints. Each constrained metric is also added to the
#' performance metrics, if it is not already included in `metrics`.
#'
#' @return A [tibble][tibble::tibble-package] with 1 row per threshold. The
#' first row is the averaged optimal threshold, followed by any
#' `comp_thresholds` in the order they were specified. The columns are:
#'   * `threshold`: The averaged optimal threshold and any specified
#'     `comp_thresholds`.
#'   * If `weight_by` was specified, an [rvar][posterior::rvar()] containing the
#'     distribution of class probability metrics across all samples.
#'   * A set of [rvar][posterior::rvar()] objects for each of the specified
#'     performance metrics, containing the distributions across all samples
#'     (i.e., 1 column per specified metric). If `constraints` were
#'     specified, any constrained metrics not included in `metrics` are added
#'     after the specified metrics.
#'   * `constraints_met`: An [rvar][posterior::rvar()] containing whether
#'     every constraint was met (`1`) or not (`0`) for each sample. Only
#'     included if `constraints` were specified.
#'
#' If `constraints` were specified, the returned object also has a
#' `"feasible"` attribute: The proportion of samples in which at least one
#' threshold satisfied the constraints.
#' @export
#' @family threshold approximation methods
#' @concept rvar
#'
#' @examples
#' est <- runif(100)
#' optimal_resample(estimates = est, optimal_method = "youden", samples = 200)
#'
#' # require a positive predictive value of at least .8
#' optimal_resample(
#'   estimates = dcm_probs$att1$estimate,
#'   optimal_method = "youden",
#'   samples = 200,
#'   comp_thresholds = 0.5,
#'   constraints = constrain(ppv >= .8)
#' )
optimal_resample <- function(
  estimates,
  optimal_method,
  samples = 1000,
  weight_by = NULL,
  comp_thresholds = NULL,
  metrics = NULL,
  constraints = NULL
) {
  # check inputs -----
  check_double(estimates, min = 0, max = 1)
  optimal_method <- rlang::arg_match(optimal_method, optimal_method_choices())
  check_constraints(constraints)
  samples <- check_integer(samples, min = 1, exp_length = 1)
  weight_function <- if (is.null(weight_by)) {
    weight_by <- "identity"
    \(data, truth, ...) tibble::tibble(.estimate = 1)
  } else {
    check_prob_metric(weight_by)
  }
  check_double(comp_thresholds, min = 0, max = 1, allow_null = TRUE)

  # identify needed functions -----
  optimal_function <- get_optimal_function(optimal_method)

  # create data -----
  truths <- lapply(seq_len(samples), \(x) generate_truth(estimates))
  draws <- draws_tibble(estimates, truths)

  # calculate thresholds -----
  thresholds <- vapply(
    truths,
    \(x) {
      optimal_function(
        estimates = estimates,
        truth = x,
        constraints = constraints
      )
    },
    double(1)
  )
  feasible <- !is.na(thresholds)
  check_feasible(feasible, unit = "sample")
  wt_func <- draw_criterion(draws, weight_function)
  weight <- if (weight_by == "identity") {
    rep(1, samples)
  } else {
    vapply(wt_func, \(x) 1 / sum(abs(x - wt_func)), double(1))
  }
  wt_threshold <- stats::weighted.mean(thresholds[feasible], weight[feasible])

  # calculate performance -----
  eval_thresholds <- c(wt_threshold, comp_thresholds)
  results <- draw_performance(
    draws,
    thresholds = eval_thresholds,
    metrics = metrics,
    constraints = constraints
  ) |>
    dplyr::mutate(
      wt_func = dplyr::case_when(
        .data$.threshold %in% comp_thresholds ~ NA_real_,
        .default = wt_func[.data$.draw]
      )
    ) |>

    # clean-up
    dplyr::rename(!!weight_by := "wt_func") |>
    dplyr::select(
      ".draw",
      !!weight_by,
      ".threshold":dplyr::last_col(),
      -dplyr::any_of("identity")
    ) |>
    dplyr::summarize(
      dplyr::across(dplyr::where(is.double), posterior::rvar),
      .threshold = posterior::E(.data$.threshold),
      .by = ".threshold"
    ) |>
    dplyr::arrange(match(.data$.threshold, eval_thresholds)) |>
    dplyr::relocate(".threshold", .before = 1) |>
    dplyr::rename(threshold = ".threshold")

  if (!is.null(constraints)) {
    attr(results, "feasible") <- mean(feasible)
  }

  results
}
