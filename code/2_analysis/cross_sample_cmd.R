# Firm-score construction and null-centered inference for cross-sample belief comparisons.

# Invert a covariance matrix only when it is numerically full rank.
safe_solve <- function(matrix_value) {
  matrix_value <- as.matrix(matrix_value)
  if (qr(matrix_value)$rank < nrow(matrix_value)) return(NULL)
  tryCatch(solve(matrix_value), error = function(e) NULL)
}

# Wald quadratic form for a supplied difference vector and covariance matrix.
compute_wald_statistic <- function(difference_vector, covariance_matrix) {
  covariance_inverse <- safe_solve(covariance_matrix)
  if (is.null(covariance_inverse)) return(NA_real_)
  as.numeric(t(difference_vector) %*% covariance_inverse %*% difference_vector)
}

# Minimum-distance fit of the perfect-correlation null, allowing an intercept
# and positive slope between the two firm-level belief vectors.
compute_minimum_distance_fit <- function(
    belief_sample_1,
    belief_sample_2,
    robust_covariance_sample_1,
    robust_covariance_sample_2,
    starting_intercept_and_slope = NULL
) {
  weight_matrix_sample_1 <- safe_solve(robust_covariance_sample_1)
  weight_matrix_sample_2 <- safe_solve(robust_covariance_sample_2)
  if (is.null(weight_matrix_sample_1) || is.null(weight_matrix_sample_2)) return(NULL)

  if (is.null(starting_intercept_and_slope)) {
    starting_intercept_and_slope <- unname(coef(lm(belief_sample_1 ~ belief_sample_2)))
  }
  if (length(starting_intercept_and_slope) != 2 ||
      any(!is.finite(starting_intercept_and_slope))) {
    starting_intercept_and_slope <- c(mean(belief_sample_1) - mean(belief_sample_2), 1)
  }
  if (!is.finite(starting_intercept_and_slope[2]) ||
      starting_intercept_and_slope[2] <= 0) {
    starting_intercept_and_slope[2] <- 1
  }

  compute_distance <- function(intercept_and_slope) {
    perfect_fit_intercept <- intercept_and_slope[1]
    perfect_fit_slope <- intercept_and_slope[2]
    if (!is.finite(perfect_fit_intercept) ||
        !is.finite(perfect_fit_slope) ||
        perfect_fit_slope <= 0) {
      return(.Machine$double.xmax)
    }

    perfect_fit_belief_sample_2 <- tryCatch(
      solve(
        perfect_fit_slope^2 * weight_matrix_sample_1 + weight_matrix_sample_2,
        perfect_fit_slope * weight_matrix_sample_1 %*%
          (belief_sample_1 - perfect_fit_intercept) +
          weight_matrix_sample_2 %*% belief_sample_2
      ),
      error = function(e) NULL
    )
    if (is.null(perfect_fit_belief_sample_2)) return(.Machine$double.xmax)

    perfect_fit_belief_sample_2 <- as.numeric(perfect_fit_belief_sample_2)
    perfect_fit_belief_sample_1 <- perfect_fit_intercept +
      perfect_fit_slope * perfect_fit_belief_sample_2

    diff_sample_1 <- belief_sample_1 - perfect_fit_belief_sample_1
    diff_sample_2 <- belief_sample_2 - perfect_fit_belief_sample_2

    as.numeric(
      t(diff_sample_1) %*% weight_matrix_sample_1 %*% diff_sample_1 +
        t(diff_sample_2) %*% weight_matrix_sample_2 %*% diff_sample_2
    )
  }

  fit <- optim(
    par = starting_intercept_and_slope,
    fn = compute_distance,
    method = "BFGS"
  )
  if (fit$convergence != 0 || !is.finite(fit$value) || fit$par[2] <= 0) {
    fit <- optim(
      par = starting_intercept_and_slope,
      fn = compute_distance,
      method = "Nelder-Mead"
    )
  }
  if (fit$convergence != 0 || !is.finite(fit$value) || fit$par[2] <= 0) return(NULL)

  fitted_belief_sample_2 <- solve(
    fit$par[2]^2 * weight_matrix_sample_1 + weight_matrix_sample_2,
    fit$par[2] * weight_matrix_sample_1 %*% (belief_sample_1 - fit$par[1]) +
      weight_matrix_sample_2 %*% belief_sample_2
  )
  fitted_belief_sample_2 <- as.numeric(fitted_belief_sample_2)
  fitted_belief_sample_1 <- fit$par[1] + fit$par[2] * fitted_belief_sample_2

  list(
    statistic = as.numeric(fit$value),
    intercept = as.numeric(fit$par[1]),
    slope = as.numeric(fit$par[2]),
    fitted_belief_sample_1 = fitted_belief_sample_1,
    fitted_belief_sample_2 = fitted_belief_sample_2
  )
}

# Build a respondent-by-firm score matrix for one subgroup, outcome, and
# aggregation method. Bootstrap draws are then just respondent weights on this
# fixed matrix.
prepare_bootstrap_score_input <- function(sample_data, outcome, aggregation_method, firm_id_vector) {
  method_without_suffix <- sub("_not_recentered$", "", aggregation_method)
  stopifnot(method_without_suffix %in% c("OLS", "Borda"))

  prep <- suppressWarnings(prepare_pltree_data(
    data = sample_data,
    rank_col = outcome
  ))

  if (method_without_suffix == "OLS") {
    scores <- prep$data_rating_long |>
      dplyr::mutate(
        score = 6 - .data$rating,
        aggregation_weight = 1
      ) |>
      dplyr::select(resp_id, firm_id, score, aggregation_weight)
  } else {
    scores <- compute_borda_individual_wide(
      data_wide = prep$data_wide_pltree,
      id_map = prep$id_map,
      higher_is_better = FALSE,
      ref_firm_ids = c(38, 76, 90)
    ) |>
      dplyr::transmute(
        resp_id,
        firm_id,
        score = B,
        aggregation_weight = e
      )
  }

  scores <- scores |>
    dplyr::mutate(
      resp_id = as.character(.data$resp_id),
      firm_id = as.integer(.data$firm_id),
      score = as.numeric(.data$score),
      aggregation_weight = as.numeric(.data$aggregation_weight)
    ) |>
    dplyr::filter(
      .data$firm_id %in% firm_id_vector,
      is.finite(.data$score),
      is.finite(.data$aggregation_weight),
      .data$aggregation_weight >= 0
    )

  if (anyDuplicated(scores[c("resp_id", "firm_id")])) {
    stop("Bootstrap score input has duplicated respondent-firm scores for ",
         outcome, " / ", aggregation_method)
  }

  respondent_ids <- sort(unique(scores$resp_id))
  score_matrix <- matrix(
    NA_real_,
    nrow = length(respondent_ids),
    ncol = length(firm_id_vector),
    dimnames = list(respondent_ids, as.character(firm_id_vector))
  )

  score_matrix[cbind(
    match(scores$resp_id, respondent_ids),
    match(scores$firm_id, firm_id_vector)
  )] <- scores$score

  aggregation_weight_matrix <- matrix(
    NA_real_,
    nrow = length(respondent_ids),
    ncol = length(firm_id_vector),
    dimnames = list(respondent_ids, as.character(firm_id_vector))
  )
  aggregation_weight_matrix[cbind(
    match(scores$resp_id, respondent_ids),
    match(scores$firm_id, firm_id_vector)
  )] <- scores$aggregation_weight

  if (any(colSums(is.finite(score_matrix)) == 0)) {
    stop("Bootstrap score input is missing at least one firm for ",
         outcome, " / ", aggregation_method)
  }

  list(
    respondent_ids = respondent_ids,
    score_matrix = score_matrix,
    aggregation_weight_matrix = aggregation_weight_matrix
  )
}

# Recompute non-recentered firm means and robust VCVs from respondent bootstrap
# weights. This is algebraically equivalent to expanding the data by the
# respondent resample, but much faster.
compute_weighted_firm_mean_result <- function(bootstrap_score_input, respondent_weights) {
  score_matrix <- bootstrap_score_input$score_matrix
  aggregation_weight_matrix <- bootstrap_score_input$aggregation_weight_matrix
  observed_score <- is.finite(score_matrix)
  respondent_weights <- as.numeric(respondent_weights)
  stopifnot(length(respondent_weights) == nrow(score_matrix))
  stopifnot(
    identical(dim(aggregation_weight_matrix), dim(score_matrix)),
    all(is.finite(aggregation_weight_matrix[observed_score])),
    all(aggregation_weight_matrix[observed_score] >= 0)
  )

  aggregation_weight_matrix_zero <- aggregation_weight_matrix
  aggregation_weight_matrix_zero[!observed_score] <- 0
  bootstrap_aggregation_weights <-
    aggregation_weight_matrix_zero * respondent_weights

  firm_weighted_counts <- colSums(bootstrap_aggregation_weights)
  if (any(!is.finite(firm_weighted_counts)) || any(firm_weighted_counts <= 0)) {
    return(NULL)
  }

  score_matrix_zero <- score_matrix
  score_matrix_zero[!observed_score] <- 0

  firm_estimates <-
    colSums(score_matrix_zero * bootstrap_aggregation_weights) /
    firm_weighted_counts

  residual_matrix <- sweep(score_matrix_zero, 2, firm_estimates, "-")
  residual_matrix[!observed_score] <- 0
  # The bootstrap expands each respondent according to respondent_weights.
  # Each replicated respondent contributes e_ij * (B_ij - mean_j) to the
  # weighted-mean estimating equation.
  weighted_residual_matrix <-
    residual_matrix * aggregation_weight_matrix_zero *
    sqrt(respondent_weights)

  robust_covariance_matrix <- crossprod(weighted_residual_matrix) /
    outer(firm_weighted_counts, firm_weighted_counts)

  dimnames(robust_covariance_matrix) <- list(
    colnames(score_matrix),
    colnames(score_matrix)
  )

  list(
    firm_estimates = as.numeric(firm_estimates),
    robust_covariance_matrix = robust_covariance_matrix
  )
}

# Bootstrap both null distributions for one table cell.
compute_bootstrap_null_p_values <- function(
    score_input_sample_1,
    score_input_sample_2,
    sample_1,
    sample_2,
    outcome,
    aggregation_method,
    observed_belief_sample_1,
    observed_belief_sample_2,
    observed_wald_statistic,
    observed_cmd_statistic,
    cmd_fitted_belief_sample_1,
    cmd_fitted_belief_sample_2,
    bootstrap_reps,
    max_attempt_multiplier,
    progress_label = "",
    progress_interval = 25L
) {
  if (bootstrap_reps == 0) {
    return(list(
      wald_p_value = NA_real_,
      cmd_p_value = NA_real_,
      wald_reps_used = 0L,
      cmd_reps_used = 0L,
      attempts = 0L
    ))
  }

  null_residual_sample_1 <- observed_belief_sample_1 - cmd_fitted_belief_sample_1
  null_residual_sample_2 <- observed_belief_sample_2 - cmd_fitted_belief_sample_2

  wald_statistics <- numeric(0)
  cmd_statistics <- numeric(0)
  attempts <- 0L
  max_attempts <- max(bootstrap_reps, bootstrap_reps * max_attempt_multiplier)
  last_progress_rep <- 0L

  while ((length(wald_statistics) < bootstrap_reps ||
          length(cmd_statistics) < bootstrap_reps) &&
         attempts < max_attempts) {
    attempts <- attempts + 1L

    weights_sample_1 <- tabulate(
      sample.int(
        nrow(score_input_sample_1$score_matrix),
        size = nrow(score_input_sample_1$score_matrix),
        replace = TRUE
      ),
      nbins = nrow(score_input_sample_1$score_matrix)
    )
    weights_sample_2 <- tabulate(
      sample.int(
        nrow(score_input_sample_2$score_matrix),
        size = nrow(score_input_sample_2$score_matrix),
        replace = TRUE
      ),
      nbins = nrow(score_input_sample_2$score_matrix)
    )

    bootstrap_result_sample_1 <- compute_weighted_firm_mean_result(
      score_input_sample_1, weights_sample_1
    )
    bootstrap_result_sample_2 <- compute_weighted_firm_mean_result(
      score_input_sample_2, weights_sample_2
    )
    if (is.null(bootstrap_result_sample_1) || is.null(bootstrap_result_sample_2)) next

    if (length(wald_statistics) < bootstrap_reps) {
      bootstrap_wald_difference <-
        (bootstrap_result_sample_1$firm_estimates - observed_belief_sample_1) -
        (bootstrap_result_sample_2$firm_estimates - observed_belief_sample_2)
      bootstrap_wald_statistic <- compute_wald_statistic(
        bootstrap_wald_difference,
        bootstrap_result_sample_1$robust_covariance_matrix +
          bootstrap_result_sample_2$robust_covariance_matrix
      )
      if (is.finite(bootstrap_wald_statistic)) {
        wald_statistics <- c(wald_statistics, bootstrap_wald_statistic)
      }
    }

    if (length(cmd_statistics) < bootstrap_reps) {
      bootstrap_cmd_belief_sample_1 <-
        bootstrap_result_sample_1$firm_estimates - null_residual_sample_1
      bootstrap_cmd_belief_sample_2 <-
        bootstrap_result_sample_2$firm_estimates - null_residual_sample_2
      bootstrap_cmd_fit <- compute_minimum_distance_fit(
        belief_sample_1 = bootstrap_cmd_belief_sample_1,
        belief_sample_2 = bootstrap_cmd_belief_sample_2,
        robust_covariance_sample_1 = bootstrap_result_sample_1$robust_covariance_matrix,
        robust_covariance_sample_2 = bootstrap_result_sample_2$robust_covariance_matrix
      )
      if (!is.null(bootstrap_cmd_fit) && is.finite(bootstrap_cmd_fit$statistic)) {
        cmd_statistics <- c(cmd_statistics, bootstrap_cmd_fit$statistic)
      }
    }

    usable_reps <- min(length(wald_statistics), length(cmd_statistics))
    should_print_progress <- progress_interval > 0 &&
      usable_reps > last_progress_rep &&
      (usable_reps %% progress_interval == 0 || usable_reps == bootstrap_reps)
    if (should_print_progress) {
      message(
        "🎃 Bootstrap progress",
        if (nzchar(progress_label)) paste0(" [", progress_label, "]") else "",
        ": usable draw ", usable_reps, "/", bootstrap_reps,
        " (attempt ", attempts, ")"
      )
      last_progress_rep <- usable_reps
    }
  }

  if (length(wald_statistics) < bootstrap_reps ||
      length(cmd_statistics) < bootstrap_reps) {
    warning(
      "Bootstrap completed with fewer usable draws than requested for ",
      sample_1, " vs ", sample_2, " / ", outcome, " / ", aggregation_method,
      ". Wald draws: ", length(wald_statistics),
      "; CMD draws: ", length(cmd_statistics),
      "; attempts: ", attempts,
      call. = FALSE
    )
  }

  list(
    wald_p_value = (1 + sum(wald_statistics >= observed_wald_statistic)) /
      (1 + length(wald_statistics)),
    cmd_p_value = (1 + sum(cmd_statistics >= observed_cmd_statistic)) /
      (1 + length(cmd_statistics)),
    wald_reps_used = length(wald_statistics),
    cmd_reps_used = length(cmd_statistics),
    attempts = attempts
  )
}
