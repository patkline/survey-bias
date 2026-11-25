"""Build respondent choice-set and local employment shares by NAICS3."""

import argparse
import csv
from collections import Counter
from io import TextIOWrapper
from operator import itemgetter
from pathlib import Path
from zipfile import ZipFile

from choice_set_naics3 import (
    CHOICE_SET_NAICS3_FIELDS,
    build_choice_set_naics3_shares,
    build_firm_naics3_lookup,
)
from cz_employment_naics3 import (
    CZ_COVERAGE_FIELDS,
    CZ_EMPLOYMENT_FIELDS,
    build_cz_employment_shares,
    qcew_areas_for_czs,
)
from run_zip_to_cz2020 import csv_rows, load_county_zones, write_csv


QCEW_YEAR = "2024"
QCEW_FIELDS = (
    "area_fips", "own_code", "industry_code", "agglvl_code", "size_code",
    "year", "qtr", "disclosure_code", "annual_avg_emplvl",
)
CHOICE_SET_FIELDS = CHOICE_SET_NAICS3_FIELDS + ("cz2020", "cz_mapping_status")


def read_qcew_rows(path, areas):
    member = f"{QCEW_YEAR}.annual.singlefile.csv"
    with ZipFile(path) as archive, archive.open(member) as source:
        reader = csv.reader(TextIOWrapper(source, encoding="utf-8-sig", newline=""))
        header = next(reader)
        missing = set(QCEW_FIELDS).difference(header)
        if missing:
            raise ValueError(f"{path}: missing QCEW columns {sorted(missing)}")
        field = itemgetter(*(header.index(name) for name in QCEW_FIELDS))
        area_column = header.index("area_fips")
        level_column = header.index("agglvl_code")
        for row in reader:
            if row[level_column] not in {"70", "75"} or row[area_column] not in areas:
                continue
            area, owner, code, level, size, year, period, disclosure, jobs = field(row)
            if (size, year, period) != ("0", QCEW_YEAR, "A"):
                raise ValueError(f"{path}: expected all-size annual {QCEW_YEAR} QCEW records")
            if level == "70" and (owner, code) != ("0", "10"):
                raise ValueError(f"{path}: unexpected county total record")
            if level == "75" and (owner not in {"1", "2", "3", "5"} or len(code) != 3 or not code.isascii() or not code.isdecimal()):
                raise ValueError(f"{path}: unexpected county NAICS3 record")
            if disclosure not in {"", "N"}:
                raise ValueError(f"{path}: unexpected QCEW disclosure code")
            employment = None if disclosure == "N" else int(jobs)
            if employment is not None and employment < 0:
                raise ValueError(f"{path}: negative employment")
            yield area, owner, code, employment


def read_respondent_czs(path):
    respondents = {}
    for row in csv_rows(path, ("ResponseId", "resp_id", "sample", "cz2020", "status")):
        response_id = row["ResponseId"]
        if not response_id or response_id in respondents:
            raise ValueError(f"{path}: missing or duplicate ResponseId")
        if bool(row["cz2020"]) != (row["status"] == "mapped"):
            raise ValueError(f"{path}: CZ code and mapping status disagree")
        respondents[response_id] = row
    return respondents


def add_respondent_czs(choice_rows, respondent_czs):
    if {row["ResponseId"] for row in choice_rows} != respondent_czs.keys():
        raise ValueError("Choice-set survey and CZ map must contain the same respondents")
    for row in choice_rows:
        cz = respondent_czs[row["ResponseId"]]
        if (row["resp_id"], row["sample"]) != (cz["resp_id"], cz["sample"]):
            raise ValueError("Choice-set survey and CZ map disagree on respondent ID or sample")
        row.update(cz2020=cz["cz2020"], cz_mapping_status=cz["status"])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--survey", type=Path, required=True)
    parser.add_argument("--firm-naics3", type=Path, required=True)
    parser.add_argument("--respondent-cz", type=Path, required=True)
    parser.add_argument("--county-cz", type=Path, required=True)
    parser.add_argument("--qcew", type=Path, required=True, help="BLS 2024 annual singlefile ZIP")
    parser.add_argument("--out-dir", type=Path, required=True)
    args = parser.parse_args()

    firm_naics3 = build_firm_naics3_lookup(csv_rows(args.firm_naics3, ("firm_name", "naics3")))
    survey_fields = ("ResponseId", "resp_id", "sample", "option_number", "firm_id", "firm")
    choice_rows = build_choice_set_naics3_shares(csv_rows(args.survey, survey_fields), firm_naics3)
    respondent_czs = read_respondent_czs(args.respondent_cz)
    add_respondent_czs(choice_rows, respondent_czs)

    home_czs = Counter(row["cz2020"] for row in respondent_czs.values() if row["cz2020"])
    if not home_czs:
        raise ValueError("No respondents have a mapped CZ")
    areas = qcew_areas_for_czs(load_county_zones(args.county_cz), set(home_czs))
    employment_rows, coverage_rows = build_cz_employment_shares(
        read_qcew_rows(args.qcew, areas), areas, QCEW_YEAR,
    )
    for row in coverage_rows:
        row["mapped_respondents"] = home_czs[row["cz2020"]]

    args.out_dir.mkdir(parents=True, exist_ok=True)
    write_csv(args.out_dir / "choice_set_naics3_shares.csv", CHOICE_SET_FIELDS, choice_rows)
    write_csv(args.out_dir / "cz_naics3_employment_shares.csv", CZ_EMPLOYMENT_FIELDS, employment_rows)
    write_csv(
        args.out_dir / "cz_naics3_employment_coverage.csv",
        CZ_COVERAGE_FIELDS + ("mapped_respondents",), coverage_rows,
    )
    print(f"{len(respondent_czs):,} respondent choice sets")
    print(f"{len(home_czs):,} CZ employment distributions for {sum(home_czs.values()):,} mapped respondents")


if __name__ == "__main__":
    main()
