# Compare firm belief profiles above and below a W1 metric's median.

suppressPackageStartupMessages(library(dplyr))

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 3:4) {
  stop("Usage: Rscript --vanilla code/2_analysis/run_w1_cmd.R SURVEY_CSV W1_CSV OUTPUT_DIR [raw|differenced]",
       call. = FALSE)
}
metric <- if (length(args) == 4L) match.arg(args[4L], c("raw", "differenced")) else "raw"
is_raw <- identical(metric, "raw")
metric_prefix <- paste0(metric, "_w1")
metric_label <- if (is_raw) "Raw W1" else "Differenced W1"
score_column <- if (is_raw) "w1_choice_set_cz" else "differenced_w1"
score_fields <- "w1_choice_set_cz"
if (!is_raw) score_fields <- c(score_fields, "w1_choice_set_average_cz", score_column)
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
w1_path <- normalizePath(args[2L], mustWork = TRUE)
output_dir <- args[3L]
outcomes <- c("pooled_favor_white", "pooled_favor_male")
survey <- read.csv(survey_path, stringsAsFactors = FALSE)[
  c("ResponseId", "resp_id", "sample", "firm_id", "firm", outcomes)
]
split <- read.csv(w1_path, stringsAsFactors = FALSE)[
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

w1 <- split[[score_column]]
has_w1 <- !is.na(w1)
lower_bound <- if (is_raw) 0 else -1
stopifnot(any(has_w1), all(is.finite(w1[has_w1]) & w1[has_w1] >= lower_bound & w1[has_w1] <= 1))
stopifnot(all(has_w1 == (split$cz_mapping_status == "mapped")))
median_w1 <- median(w1[has_w1])
split[[group_column]] <- ifelse(w1 > median_w1, "above_median", "below_or_at_median")
group_names <- c("above_median", "below_or_at_median")
group_sizes <- table(factor(split[[group_column]], levels = group_names))
stopifnot(all(group_sizes > 0L))
n_at_median <- sum(w1[has_w1] == median_w1)

survey_groups <- split[[group_column]][match(survey$ResponseId, split$ResponseId)]
group_surveys <- lapply(group_names, function(group) survey[which(survey_groups == group), ])
firms <- sort(unique(survey$firm_id))
specifications <- expand.grid(
  outcome = outcomes, model = c("OLS_not_recentered", "Borda_not_recentered"),
  stringsAsFactors = FALSE
)
survey_md5 <- unname(tools::md5sum(survey_path))
w1_md5 <- unname(tools::md5sum(w1_path))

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
    model = model, outcome = outcome, w1_median = median_w1, n_at_median = n_at_median,
    n_without_w1 = sum(!has_w1),
    n_above_median = as.integer(group_sizes[1L]), n_below_or_at_median = as.integer(group_sizes[2L]),
    n_above_scored = usable_respondents[1L], n_below_scored = usable_respondents[2L],
    min_firm_scores_above = min_scores[1L], min_firm_scores_below = min_scores[2L],
    n_firms = length(firms), cmd_df = degrees_of_freedom, cmd_statistic = fit$statistic,
    cmd_intercept = fit$intercept, cmd_slope = fit$slope,
    cmd_bootstrap_p_value = bootstrap$cmd_p_value,
    cmd_chisq_p_value = pchisq(fit$statistic, degrees_of_freedom, lower.tail = FALSE),
    bootstrap_draws = bootstrap$cmd_reps_used, bootstrap_attempts = bootstrap$attempts,
    bootstrap_seed = bootstrap_seed + index - 1L,
    survey_input = survey_path, survey_md5 = survey_md5, w1_md5 = w1_md5
  )
  names(result)[names(result) == "w1_median"] <- paste0(metric_prefix, "_median")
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
