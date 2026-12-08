# Compare non-anchor firm belief profiles for each anchor arm versus the other two pooled.

suppressPackageStartupMessages(library(dplyr))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript --vanilla code/2_analysis/run_anchor_cmd.R SURVEY_CSV OUTPUT_DIR", call. = FALSE)
}

analysis_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])))
source(file.path(analysis_dir, "create_wide_rankings.R"))
source(file.path(analysis_dir, "borda_score.R"))
source(file.path(analysis_dir, "cross_sample_cmd.R"))

bootstrap_reps <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_REPS", "499"))
bootstrap_seed <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_SEED", "123"))
max_attempt_multiplier <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_MAX_ATTEMPT_MULTIPLIER", "5"))
progress_interval <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_PROGRESS_INTERVAL", "25"))
workers <- as.integer(Sys.getenv("ANCHOR_CMD_WORKERS", "1"))
stopifnot(
  bootstrap_reps >= 0L, bootstrap_seed >= 0L, max_attempt_multiplier >= 1L,
  progress_interval >= 0L, workers >= 1L
)

survey_path <- normalizePath(args[1L], mustWork = TRUE)
output_dir <- args[2L]
survey_md5 <- unname(tools::md5sum(survey_path))
outcomes <- c("pooled_favor_white", "pooled_favor_male")
survey <- read.csv(survey_path, stringsAsFactors = FALSE)[c("resp_id", "firm_id", "firm", outcomes)]
anchor_names <- c(`38` = "Coca-Cola", `76` = "Home Depot", `90` = "KFC")
anchor_ids <- as.integer(names(anchor_names))
anchors <- survey[survey$firm_id %in% anchor_ids, c("resp_id", "firm_id", "firm")]
non_anchor_firms <- sort(setdiff(unique(survey$firm_id), anchor_ids))
stopifnot(
  !anyNA(survey[c("resp_id", "firm_id")]), !anyDuplicated(survey[c("resp_id", "firm_id")]),
  !anyDuplicated(anchors$resp_id), setequal(anchors$resp_id, survey$resp_id),
  setequal(anchors$firm_id, anchor_ids), all(anchors$firm == anchor_names[as.character(anchors$firm_id)]),
  length(non_anchor_firms) == 161L
)
anchor_by_respondent <- setNames(anchors$firm_id, as.character(anchors$resp_id))
anchor_counts <- table(factor(anchors$firm_id, levels = anchor_ids))
specifications <- expand.grid(
  outcome = outcomes, model = c("OLS_not_recentered", "Borda_not_recentered"),
  stringsAsFactors = FALSE
)

# Score the original ratings before splitting, retaining the full anchor set for
# the Borda helper. The returned matrices include only the firms used in CMD.
score_inputs <- lapply(seq_len(nrow(specifications)), function(index) {
  prepare_bootstrap_score_input(survey, specifications$outcome[index],
                                specifications$model[index], non_anchor_firms)
})

run_comparison <- function(index) {
  spec_index <- (index - 1L) %% nrow(specifications) + 1L
  arm_index <- (index - 1L) %/% nrow(specifications) + 1L
  outcome <- specifications$outcome[spec_index]
  model <- specifications$model[spec_index]
  anchor <- anchor_names[[arm_index]]
  other_anchors <- paste(anchor_names[-arm_index], collapse = " + ")
  label <- paste(anchor, "vs", other_anchors, "/", model, "/", outcome)
  seed <- bootstrap_seed + index - 1L
  set.seed(seed)

  full_scores <- score_inputs[[spec_index]]
  in_anchor_arm <- anchor_by_respondent[full_scores$respondent_ids] == anchor_ids[arm_index]
  inputs <- lapply(list(in_anchor_arm, !in_anchor_arm), function(keep) {
    list(
      respondent_ids = full_scores$respondent_ids[keep],
      score_matrix = full_scores$score_matrix[keep, , drop = FALSE],
      aggregation_weight_matrix = full_scores$aggregation_weight_matrix[keep, , drop = FALSE]
    )
  })
  observed <- lapply(inputs, function(input) {
    compute_weighted_firm_mean_result(input, rep(1, nrow(input$score_matrix)))
  })
  focus <- observed[[1L]]
  pooled <- observed[[2L]]
  fit <- compute_minimum_distance_fit(
    focus$firm_estimates, pooled$firm_estimates,
    focus$robust_covariance_matrix, pooled$robust_covariance_matrix
  )
  if (is.null(fit)) stop("CMD fit failed for ", label, call. = FALSE)

  bootstrap <- compute_bootstrap_null_p_values(
    score_input_sample_1 = inputs[[1L]], score_input_sample_2 = inputs[[2L]],
    sample_1 = anchor, sample_2 = other_anchors,
    outcome = outcome, aggregation_method = model,
    observed_belief_sample_1 = focus$firm_estimates,
    observed_belief_sample_2 = pooled$firm_estimates,
    observed_wald_statistic = compute_wald_statistic(
      focus$firm_estimates - pooled$firm_estimates,
      focus$robust_covariance_matrix + pooled$robust_covariance_matrix
    ),
    observed_cmd_statistic = fit$statistic,
    cmd_fitted_belief_sample_1 = fit$fitted_belief_sample_1,
    cmd_fitted_belief_sample_2 = fit$fitted_belief_sample_2,
    bootstrap_reps = bootstrap_reps, max_attempt_multiplier = max_attempt_multiplier,
    progress_label = label, progress_interval = progress_interval
  )
  if (bootstrap$cmd_reps_used < bootstrap_reps) {
    stop("CMD bootstrap did not reach the requested usable draws for ", label, call. = FALSE)
  }

  message(label, ": CMD = ", round(fit$statistic, 4L), ", bootstrap p = ", bootstrap$cmd_p_value)
  n_firms <- length(non_anchor_firms)
  data.frame(
    anchor = anchor, pooled_anchors = other_anchors, model = model, outcome = outcome,
    n_anchor_arm = as.integer(anchor_counts[arm_index]), n_pooled_arms = sum(anchor_counts[-arm_index]),
    n_anchor_scored = nrow(inputs[[1L]]$score_matrix), n_pooled_scored = nrow(inputs[[2L]]$score_matrix),
    n_firms = n_firms, cmd_df = n_firms - 2L, cmd_statistic = fit$statistic,
    cmd_intercept = fit$intercept, cmd_slope = fit$slope, cmd_bootstrap_p_value = bootstrap$cmd_p_value,
    cmd_chisq_p_value = pchisq(fit$statistic, n_firms - 2L, lower.tail = FALSE),
    bootstrap_draws = bootstrap$cmd_reps_used, bootstrap_attempts = bootstrap$attempts,
    bootstrap_seed = seed, survey_input = survey_path, survey_md5 = survey_md5
  )
}

indices <- seq_len(length(anchor_ids) * nrow(specifications))
if (workers > 1L && .Platform$OS.type != "windows") {
  results <- parallel::mclapply(indices, run_comparison, mc.cores = min(workers, length(indices)),
                                mc.set.seed = FALSE)
} else {
  results <- lapply(indices, run_comparison)
}
if (!all(vapply(results, is.data.frame, logical(1L)))) {
  stop("At least one anchor CMD comparison failed", call. = FALSE)
}

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(do.call(rbind, results), file.path(output_dir, "anchor_cmd_results.csv"), row.names = FALSE, na = "")
