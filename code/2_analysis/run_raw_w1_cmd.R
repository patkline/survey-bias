# Preserve the raw W1 entry point.
analysis_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])))
source(file.path(analysis_dir, "run_w1_cmd.R"))
