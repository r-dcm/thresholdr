#' Extract attribute probabilities from a diagnostic model
#'
#' @param x A model estimated with [CDM::din()], [CDM::gdina()],
#'   [CDM::mcdina()], or [CDM::gdm()].
#' @param call The call stack for the error message.
#'
#' @return A matrix with one row per respondent and one column per attribute,
#'   containing the marginal probability that each respondent has mastered each
#'   attribute. Columns are named using the column names of the Q-matrix (or
#'   `theta.k` for [CDM::gdm()] models). Probabilities are bounded to
#'   \[0, 1\].
#' @noRd
cdm_attribute_probs <- function(x, call = rlang::caller_env()) {
  if (inherits(x, "gdm")) {
    # gdm models do not retain the Q-matrix names; skills are named after the
    # columns of `theta.k` (F1, F2, ..., unless a named matrix was supplied)
    theta <- as.matrix(x$theta.k)
    n_levels <- apply(theta, 2, \(lv) length(unique(lv)))
    bad_skills <- n_levels[n_levels != 2]
    if (length(bad_skills) > 0) {
      cli::cli_abort(
        c(
          "All skills in a {.cls gdm} model must have exactly two levels.",
          x = paste(
            "Skills without two levels:",
            "{paste0(names(bad_skills), ' (', bad_skills, ' levels)')}."
          ),
          i = "Estimate the model with {.code theta.k = c(0, 1)}."
        ),
        call = call
      )
    }

    # mastery is defined as the upper level of each skill
    mastery <- apply(theta, 2, \(lv) as.numeric(lv == max(lv)))
    att_names <- colnames(theta)
    probs <- x$posterior %*% mastery
  } else if (inherits(x, "mcdina")) {
    # `CDM::IRT.factor.scores()` returns MLE classes for mcdina models, even
    # when `type = "EAP"` is requested, so use the EAP estimates directly
    att_names <- setdiff(colnames(x$q.matrix), c("item", "categ"))
    probs <- as.matrix(x$EAP.class)
  } else {
    att_names <- colnames(x$q.matrix)
    probs <- as.matrix(
      x$pattern[, paste0("post.attr", seq_len(ncol(x$q.matrix)))]
    )
  }

  colnames(probs) <- att_names
  rownames(probs) <- NULL

  # floating point error can put probabilities just outside [0, 1] (e.g.,
  # -1e-17), depending on how CDM was compiled
  probs[] <- pmin(pmax(probs, 0), 1)
  probs
}


#' Find the optimal threshold for each attribute
#'
#' @param probs A data frame or matrix with one column per attribute,
#'   containing the probabilities of proficiency for each respondent. Columns
#'   must be named with the attribute names.
#' @inheritParams find_threshold
#' @param call The call stack for error messages.
#'
#' @return A [tibble][tibble::tibble-package] with one row per threshold per
#'   attribute. See `combine_attribute_thresholds()` for details on the returned
#'   attributes. Convergence and infeasibility warnings are consolidated across
#'   attributes, and an infeasibility error identifies the attribute.
#' @noRd
find_attribute_thresholds <- function(
  probs,
  ...,
  approx_method,
  optimal_method,
  call = rlang::call2("find_threshold")
) {
  # validate the method, then call it by name for informative error messages
  get_approx_function(approx_method)
  method_name <- paste0("optimal_", approx_method)
  att_names <- colnames(probs)

  # convergence and infeasibility warnings are consolidated across attributes
  results <- withCallingHandlers(
    lapply(
      rlang::set_names(att_names),
      \(att) {
        att_probs <- if (is.data.frame(probs)) probs[[att]] else probs[, att]
        rlang::try_fetch(
          rlang::exec(
            method_name,
            att_probs,
            optimal_method = optimal_method,
            ...
          ),
          thresholdr_error_infeasible = \(cnd) {
            cli::cli_abort(
              "Can't find a threshold for attribute {.val {att}}.",
              parent = cnd,
              class = "thresholdr_error_infeasible",
              call = call
            )
          }
        )
      }
    ),
    thresholdr_warning_convergence = \(cnd) invokeRestart("muffleWarning"),
    thresholdr_warning_infeasible = \(cnd) invokeRestart("muffleWarning")
  ) |>
    combine_attribute_thresholds()

  if (isFALSE(attr(results, "converged"))) {
    warn_attribute_convergence(attr(results, "diagnostics"))
  }
  feasible <- attr(results, "feasible")
  if (!is.null(feasible) && any(feasible < 1)) {
    warn_attribute_infeasible(feasible)
  }

  results
}


#' Combine the thresholds estimated for each attribute
#'
#' @param results A named list of [tibble][tibble::tibble-package] objects
#'   returned by [optimal_resample()] or [optimal_iterate()], one per attribute.
#'
#' @return A [tibble][tibble::tibble-package] with the `results` combined by
#'   row, with an additional `attribute` column. If the `results` include
#'   convergence diagnostics (i.e., from [optimal_iterate()]), the returned
#'   object also has two attributes:
#'   * `"converged"`: A logical indicating whether all monitored statistics for
#'     all attributes have converged.
#'   * `"diagnostics"`: A [tibble][tibble::tibble-package] with the diagnostics
#'     for each attribute, with an additional `attribute` column.
#'
#'   If the `results` include a `"feasible"` attribute (i.e., constraints were
#'   specified), the returned object has a `"feasible"` attribute: A named
#'   numeric vector with the proportion of feasible draws for each attribute.
#' @noRd
combine_attribute_thresholds <- function(results) {
  combined <- purrr::list_rbind(results, names_to = "attribute")

  feasible <- purrr::map(results, \(x) attr(x, "feasible"))
  if (!all(purrr::map_lgl(feasible, is.null))) {
    attr(combined, "feasible") <- unlist(feasible)
  }

  diagnostics <- purrr::map(results, \(x) attr(x, "diagnostics"))
  if (all(purrr::map_lgl(diagnostics, is.null))) {
    return(combined)
  }

  attr(combined, "diagnostics") <- purrr::list_rbind(
    diagnostics,
    names_to = "attribute"
  )
  attr(combined, "converged") <- all(
    purrr::map_lgl(results, \(x) isTRUE(attr(x, "converged")))
  )

  combined
}


#' Warn about attributes that did not converge
#'
#' @param diagnostics A [tibble][tibble::tibble-package] of combined
#'   diagnostics, as returned in the `"diagnostics"` attribute of
#'   `combine_attribute_thresholds()`.
#'
#' @return Called for its side effect of issuing a single warning, created by
#'   [cli::cli_warn()], that lists the statistics that did not converge for
#'   each attribute.
#' @noRd
warn_attribute_convergence <- function(diagnostics) {
  not_converged <- diagnostics |>
    dplyr::filter(!.data$converged) |>
    dplyr::summarize(parameter = list(.data$parameter), .by = "attribute")

  details <- purrr::map2_chr(
    not_converged$attribute,
    not_converged$parameter,
    \(att, par) cli::format_inline("{.val {att}}: {.arg {par}}")
  )
  # escape braces so cli does not re-interpolate the formatted details
  details <- gsub("([{}])", "\\1\\1", details)

  cli::cli_warn(
    c(
      paste(
        "Statistics did not converge (Rhat > 1.01) for",
        "{length(details)} attribute{?s}:"
      ),
      rlang::set_names(details, rep("*", length(details))),
      i = "See {.code attr(x, \"diagnostics\")} for details."
    ),
    class = "thresholdr_warning_convergence"
  )
}


#' Check a data frame or matrix of attribute probabilities
#'
#' @param x A data frame or matrix with one column per attribute.
#' @param call The call stack for the error message.
#'
#' @return `x`, with default column names (`A1`, `A2`, etc.) if `x` is an
#'   unnamed matrix. An error is returned if `x` has no columns, has duplicated
#'   column names, has non-numeric columns, or contains values that are not
#'   probabilities.
#' @noRd
check_attribute_probs <- function(x, call = rlang::caller_env()) {
  if (ncol(x) == 0) {
    cli::cli_abort("{.arg x} must have at least one column.", call = call)
  }
  if (is.null(colnames(x))) {
    colnames(x) <- paste0("A", seq_len(ncol(x)))
  }

  att_names <- colnames(x)
  dup_names <- unique(att_names[duplicated(att_names)])
  if (length(dup_names) > 0) {
    cli::cli_abort(
      c(
        "Column names of {.arg x} must be unique.",
        x = "Duplicated name{?s}: {.val {dup_names}}."
      ),
      call = call
    )
  }

  if (is.data.frame(x)) {
    non_numeric <- att_names[!vapply(x, is.numeric, logical(1))]
    if (length(non_numeric) > 0) {
      cli::cli_abort(
        c(
          "All columns of {.arg x} must be numeric probabilities.",
          x = "Non-numeric column{?s}: {.var {non_numeric}}.",
          i = "Remove any respondent identifiers before finding thresholds."
        ),
        call = call
      )
    }
  }

  for (att in att_names) {
    if (is.data.frame(x)) {
      probs <- x[[att]]
      arg <- paste0("x$", att)
    } else {
      probs <- x[, att]
      arg <- paste0("x[, \"", att, "\"]")
    }
    check_double(probs, min = 0, max = 1, arg = arg, call = call)
  }

  x
}


#' Warn about attributes with infeasible draws
#'
#' @param feasible A named numeric vector with the proportion of feasible draws
#'   for each attribute, as returned in the `"feasible"` attribute of
#'   `combine_attribute_thresholds()`.
#'
#' @return Called for its side effect of issuing a single warning, created by
#'   [cli::cli_warn()], that lists the percentage of infeasible draws for each
#'   attribute with at least one infeasible draw.
#' @noRd
warn_attribute_infeasible <- function(feasible) {
  infeasible <- feasible[feasible < 1]

  details <- purrr::map2_chr(
    names(infeasible),
    infeasible,
    \(att, prop) {
      pct <- sprintf("%.1f%%", 100 * (1 - prop))
      paste0(cli::format_inline("{.val {att}}"), ": ", pct, " of draws")
    }
  )
  # escape braces so cli does not re-interpolate the formatted details
  details <- gsub("([{}])", "\\1\\1", details)

  cli::cli_warn(
    c(
      paste(
        "No threshold satisfied the constraints in some draws for",
        "{length(details)} attribute{?s}:"
      ),
      rlang::set_names(details, rep("*", length(details))),
      i = paste(
        "These draws were excluded when averaging the optimal threshold.",
        "See {.code attr(x, \"feasible\")}."
      )
    ),
    class = "thresholdr_warning_infeasible"
  )
}
