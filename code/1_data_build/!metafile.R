# ------------------------------------------------------------------------------
# Purpose: Metafile for data build
#
# Created: Nico Rotundo 2026-01-11
# ------------------------------------------------------------------------------

# Run globals
source("code/globals.R")

# ------------------------------------------------------------------------------
# Define wrapper for running Python scripts that stops metafile
# execution if the given script fails
# ------------------------------------------------------------------------------
# Define a helper function that runs one Python script
run_python_fail_fast <- function(script_path, script_args = character(0)) {

  # Run the script using the project's Python virtual environment
  status <- system2(python_venv_installation, args = c(shQuote(script_path), script_args))

  # Check if the script failed
  if (status != 0L) {
    # Stop immediately and show the exact script that failed
    stop(sprintf("🪦 Python script failed with exit status %s: %s", status, shQuote(script_path)), call. = FALSE)
  }

  # Return silently when the script succeeds
  invisible(status)
}

# ------------------------------------------------------------------------------
# Data build
# ------------------------------------------------------------------------------

# Clean raw Qualtrics data
run_python_fail_fast(file.path(build, "clean_raw_qualtrics_data.py"))

# Output firm-industry sic code mapping from aer paper replication package
run_python_fail_fast(file.path(build, "create_firm_industry_crosswalk_aer_replication_package.py"))

# Output firm-industry sic code mapping from RefUSA and aer paper replication package
run_python_fail_fast(file.path(build, "create_firm_industry_crosswalk_refusa.py"))

# Harmonize industry codes across data sources and creates final crosswalk of firms to industries for use in analysis
run_python_fail_fast(file.path(build, "create_firm_industry_crosswalk_industry_map.py"))

# Create final working datasets
source(file.path(build, "sample_prep.R"))

# Map survey ZIPs to CZs when the local crosswalk inputs are available
local({
  cz_output <- file.path(git_survey_bias_root, "output", "intermediate", "industry_representation")
  cz_inputs <- file.path(cz_output, "inputs")
  county_cz <- file.path(cz_inputs, "2020-commuting-zones.csv")
  hud_files <- file.path(cz_inputs, c("ZIP_COUNTY_122023.xlsx", "hud-zip-county-crosswalk_2026-06.csv"))
  zip_county <- hud_files[file.exists(hud_files)][1]

  if (file.exists(county_cz) && !is.na(zip_county)) {
    cz_args <- c(
      "--survey", shQuote(file.path(processed, "long_survey_final.csv")),
      "--county-cz", shQuote(county_cz),
      "--zip-county", shQuote(zip_county),
      "--out-dir", shQuote(cz_output)
    )
    hud_2023_total <- file.path(cz_inputs, "zip2county_master_xwalk_2010_2023_tot_ratio_one2few.csv")
    if (file.exists(hud_2023_total)) {
      cz_args <- c(cz_args, "--hud-2023-total", shQuote(hud_2023_total))
    }
    run_python_fail_fast(file.path(build, "run_zip_to_cz2020.py"), cz_args)

    # Build choice-set and CZ employment shares when the remaining inputs are present
    firm_naics3 <- file.path(processed, "firm_naics3.csv")
    qcew_annual <- file.path(cz_inputs, "2024_annual_singlefile.zip")
    if (all(file.exists(c(firm_naics3, qcew_annual)))) {
      shares_args <- c(
        "--survey", shQuote(file.path(processed, "long_survey_final.csv")),
        "--firm-naics3", shQuote(firm_naics3),
        "--respondent-cz", shQuote(file.path(cz_output, "respondent_cz2020.csv")),
        "--county-cz", shQuote(county_cz),
        "--qcew", shQuote(qcew_annual),
        "--out-dir", shQuote(cz_output)
      )
      run_python_fail_fast(file.path(build, "run_naics3_shares.py"), shares_args)
      run_python_fail_fast(
        file.path(build, "run_choice_set_cz_w1.py"), c("--shares-dir", shQuote(cz_output))
      )
    }
  }
})

# Build latest-filing EEO-1 Black and female shares for the matched firms
source(file.path(build, "build_eeo1_latest_firm_shares.R"))
