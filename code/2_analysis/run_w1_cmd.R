# Compare firm belief profiles above and below a W1 or exposure score's median.

suppressPackageStartupMessages(library(dplyr))

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 3:4) {
  stop(
    "Usage: Rscript --vanilla code/2_analysis/run_w1_cmd.R SURVEY_CSV SCORE_CSV OUTPUT_DIR [raw|differenced|differenced_exposure|double_differenced_exposure]",
    call. = FALSE
  )
}
metric_labels <- c(
  raw = "Raw W1", differenced = "Differenced W1",
  differenced_exposure = "Differenced exposure", double_differenced_exposure = "Double-differenced exposure"
)
metric <- if (length(args) == 4L) match.arg(args[4L], names(metric_labels)) else "raw"
is_w1 <- metric %in% c("raw", "differenced")
metric_prefix <- if (is_w1) paste0(metric, "_w1") else metric
metric_label <- metric_labels[[metric]]
score_fields <- switch(
  metric,
  raw = "w1_choice_set_cz",
  differenced = c("w1_choice_set_cz", "w1_choice_set_average_cz", "differenced_w1"),
  metric
)
score_column <- tail(score_fields, 1L)
group_column <- paste0(metric_prefix, "_group")

analysis_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])))
source(file.path(analysis_dir, "create_wide_rankings.R"))
source(file.path(analysis_dir, "borda_score.R"))
source(file.path(analysis_dir, "cross_sample_cmd.R"))

bootstrap_reps <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_REPS", "499"))
bootstrap_seed <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_SEED", "123"))
max_attempt_multiplier <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_MAX_ATTEMPT_MULTIPLIER", "5"))
progress_interval <- as.integer(Sys.getenv("CROSS_SAMPLE_SIGNAL_CORR_BOOTSTRAP_PROGRESS_INTERVAL", "25"))
workers <- as.integer(Sys.getenv("W1_CMD_WORKERS", "1"))
stopifnot(
  bootstrap_reps >= 0L, bootstrap_seed >= 0L, max_attempt_multiplier >= 1L,
  progress_interval >= 0L, workers >= 1L
)

survey_path <- normalizePath(args[1L], mustWork = TRUE)
score_path <- normalizePath(args[2L], mustWork = TRUE)
output_dir <- args[3L]
outcomes <- c("pooled_favor_white", "pooled_favor_male")
survey <- read.csv(survey_path, stringsAsFactors = FALSE)[
  c("ResponseId", "resp_id", "sample", "firm_id", "firm", outcomes)
]
split <- read.csv(score_path, stringsAsFactors = FALSE)[
  c("ResponseId", "resp_id", "sample", "cz2020", "cz_mapping_status", score_fields)
]
survey_respondents <- unique(survey[c("ResponseId", "resp_id", "sample")])
matched <- match(split$ResponseId, survey_respondents$ResponseId)
stopifnot(
  !anyNA(split$ResponseId), !anyDuplicated(split$ResponseId),
  !anyDuplicated(survey_respondents$ResponseId),
  setequal(split$ResponseId, survey_respondents$ResponseId),
  all(split$resp_id == survey_respondents$resp_id[matched]),
  all(split$sample == survey_respondents$sample[matched])
)

score <- split[[score_column]]
has_score <- !is.na(score)
bounds <- switch(metric, raw = c(0, 1), double_differenced_exposure = c(-2, 2), c(-1, 1))
stopifnot(any(has_score), all(is.finite(score[has_score]) & between(score[has_score], bounds[1L], bounds[2L])))
stopifnot(all(has_score == (split$cz_mapping_status == "mapped")))
median_score <- median(score[has_score])
split[[group_column]] <- ifelse(score > median_score, "above_median", "below_or_at_median")
group_names <- c("above_median", "below_or_at_median")
group_sizes <- table(factor(split[[group_column]], levels = group_names))
stopifnot(all(group_sizes > 0L))
n_at_median <- sum(score[has_score] == median_score)

survey_groups <- split[[group_column]][match(survey$ResponseId, split$ResponseId)]
group_surveys <- lapply(group_names, function(group) survey[which(survey_groups == group), ])
firms <- sort(unique(survey$firm_id))
specifications <- expand.grid(
  outcome = outcomes, model = c("OLS_not_recentered", "Borda_not_recentered"),
  stringsAsFactors = FALSE
)
survey_md5 <- unname(tools::md5sum(survey_path))
score_md5 <- unname(tools::md5sum(score_path))

run_specification <- function(index) {
  outcome <- specifications$outcome[index]
  model <- specifications$model[index]
  label <- paste(metric_label, model, outcome, sep = " / ")
  set.seed(bootstrap_seed + index - 1L)
  score_inputs <- lapply(group_surveys, prepare_bootstrap_score_input,
                        outcome = outcome, aggregation_method = model, firm_id_vector = firms)
  observed <- lapply(score_inputs, function(input) {
    compute_weighted_firm_mean_result(input, rep(1, nrow(input$score_matrix)))
  })
  above <- observed[[1L]]
  below <- observed[[2L]]
  fit <- compute_minimum_distance_fit(
    above$firm_estimates, below$firm_estimates,
    above$robust_covariance_matrix, below$robust_covariance_matrix
  )
  if (is.null(fit)) stop("CMD fit failed for ", label, call. = FALSE)

  bootstrap <- compute_bootstrap_null_p_values(
    score_input_sample_1 = score_inputs[[1L]], score_input_sample_2 = score_inputs[[2L]],
    sample_1 = group_names[1L], sample_2 = group_names[2L],
    outcome = outcome, aggregation_method = model,
    observed_belief_sample_1 = above$firm_estimates,
    observed_belief_sample_2 = below$firm_estimates,
    observed_wald_statistic = compute_wald_statistic(
      above$firm_estimates - below$firm_estimates,
      above$robust_covariance_matrix + below$robust_covariance_matrix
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

  usable_respondents <- vapply(score_inputs, function(input) nrow(input$score_matrix), integer(1L))
  min_scores <- vapply(score_inputs, function(input) min(colSums(is.finite(input$score_matrix))), numeric(1L))
  degrees_of_freedom <- length(firms) - 2L
  result <- data.frame(
    model = model, outcome = outcome, score_median = median_score, n_at_median = n_at_median,
    n_without_score = sum(!has_score),
    n_above_median = as.integer(group_sizes[1L]), n_below_or_at_median = as.integer(group_sizes[2L]),
    n_above_scored = usable_respondents[1L], n_below_scored = usable_respondents[2L],
    min_firm_scores_above = min_scores[1L], min_firm_scores_below = min_scores[2L],
    n_firms = length(firms), cmd_df = degrees_of_freedom, cmd_statistic = fit$statistic,
    cmd_intercept = fit$intercept, cmd_slope = fit$slope,
    cmd_bootstrap_p_value = bootstrap$cmd_p_value,
    cmd_chisq_p_value = pchisq(fit$statistic, degrees_of_freedom, lower.tail = FALSE),
    bootstrap_draws = bootstrap$cmd_reps_used, bootstrap_attempts = bootstrap$attempts,
    bootstrap_seed = bootstrap_seed + index - 1L,
    survey_input = survey_path, survey_md5 = survey_md5, score_md5 = score_md5
  )
  names(result)[names(result) == "score_median"] <- paste0(metric_prefix, "_median")
  if (is_w1) {
    names(result)[match(c("n_without_score", "score_md5"), names(result))] <- c("n_without_w1", "w1_md5")
  }
  message(label, ": CMD = ", round(fit$statistic, 4L), ", bootstrap p = ", bootstrap$cmd_p_value)
  result
}

indices <- seq_len(nrow(specifications))
if (workers > 1L && .Platform$OS.type != "windows") {
  results <- parallel::mclapply(indices, run_specification, mc.cores = min(workers, length(indices)),
                                mc.set.seed = FALSE)
} else {
  results <- lapply(indices, run_specification)
}
if (!all(vapply(results, is.data.frame, logical(1L)))) {
  stop("At least one CMD specification failed", call. = FALSE)
}

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(split, file.path(output_dir, paste0(metric_prefix, "_cmd_split.csv")), row.names = FALSE, na = "")
write.csv(do.call(rbind, results), file.path(output_dir, paste0(metric_prefix, "_cmd_results.csv")), row.names = FALSE, na = "")
