"""Build the respondent-level W1 distance from the existing NAICS3 shares."""

import argparse
from pathlib import Path

from choice_set_cz_w1 import CHOICE_IDENTIFIERS, COVERAGE, CZ_SHARE, W1_FIELDS, build_w1_rows
from run_zip_to_cz2020 import csv_rows, write_csv


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--shares-dir", type=Path, required=True)
    directory = parser.parse_args().shares_dir
    distances = build_w1_rows(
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
    measured = sum("w1_choice_set_cz" in row for row in distances)
    print(f"{measured:,} W1 distances across {len(distances):,} respondents")


if __name__ == "__main__":
    main()
