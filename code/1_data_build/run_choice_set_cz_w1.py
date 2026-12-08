"""Build W1 distances and differenced exposure scores from the existing NAICS3 shares."""

import argparse
from pathlib import Path

from choice_set_cz_w1 import (
    AVERAGE_CZ_FIELDS,
    CHOICE_IDENTIFIERS,
    COVERAGE,
    CZ_SHARE,
    DIFFERENCED_W1_FIELDS,
    EXPOSURE_FIELDS,
    W1_FIELDS,
    build_industry_representation_outputs,
)
from run_zip_to_cz2020 import csv_rows, write_csv


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--shares-dir", type=Path, required=True)
    directory = parser.parse_args().shares_dir
    distances, average_shares, differenced_distances, exposure = build_industry_representation_outputs(
        csv_rows(
            directory / "choice_set_naics3_shares.csv",
            ("ResponseId", *CHOICE_IDENTIFIERS, "naics3", "choice_set_share"),
        ),
        csv_rows(
            directory / "cz_naics3_employment_shares.csv",
            ("cz2020", "employment_year", "naics3", CZ_SHARE),
        ),
        csv_rows(
            directory / "cz_naics3_employment_coverage.csv",
            ("cz2020", "employment_year", COVERAGE),
        ),
    )
    write_csv(directory / "choice_set_cz_w1.csv", W1_FIELDS, distances)
    write_csv(directory / "respondent_average_cz_naics3_shares.csv", AVERAGE_CZ_FIELDS, average_shares)
    write_csv(directory / "choice_set_cz_differenced_w1.csv", DIFFERENCED_W1_FIELDS, differenced_distances)
    write_csv(directory / "choice_set_cz_exposure.csv", EXPOSURE_FIELDS, exposure)
    measured = sum("w1_choice_set_cz" in row for row in distances)
    print(f"{measured:,} W1 distances across {len(distances):,} respondents")


if __name__ == "__main__":
    main()
