"""Assign survey ZIPs to USDA 2020 commuting zones using HUD residential shares."""

import argparse
import csv
import re
from collections import Counter, defaultdict
from decimal import Decimal
from pathlib import Path


ZIP_OUTPUT_FIELDS = [
    "zipcode", "cz2020", "cz_name", "status", "assignment_basis", "n_residential_czs",
    "top_residential_share", "second_residential_share", "unmatched_residential_share",
]
TIE_TOLERANCE = Decimal("0.000000000001")
MISSING_ZIPS = {"", "na", "nan", "-1"}


def csv_rows(path, required_fields):
    with path.open(encoding="utf-8-sig", newline="") as source:
        reader = csv.DictReader(source)
        missing_fields = set(required_fields).difference(reader.fieldnames or [])
        if missing_fields:
            raise ValueError(f"{path}: missing columns {sorted(missing_fields)}")
        yield from reader


def hud_rows(path):
    fields = ("ZIP", "COUNTY", "RES_RATIO")
    if path.suffix.lower() != ".xlsx":
        for row in csv_rows(path, fields):
            yield row["ZIP"], row["COUNTY"], row["RES_RATIO"]
        return

    from openpyxl import load_workbook

    workbook = load_workbook(path, read_only=True, data_only=True)
    try:
        rows = workbook.worksheets[0].values
        header = next(rows, ())
        if not set(fields).issubset(header):
            raise ValueError(f"{path}: expected ZIP, COUNTY, and RES_RATIO columns")
        zip_column, county_column, share_column = (header.index(field) for field in fields)
        for row in rows:
            if row[zip_column] is not None:
                yield row[zip_column], row[county_column], row[share_column]
    finally:
        workbook.close()


def historical_hud_rows(path):
    for row in csv_rows(path, ("zip", "county", "year", "tot_ratio")):
        if row["year"] == "2023":
            yield row["zip"], row["county"], row["tot_ratio"]


def load_county_zones(path):
    counties = {}
    zone_names = {}
    for row in csv_rows(path, ("FIPStxt", "CZ2020", "CZName")):
        county = row["FIPStxt"].strip()
        zone = row["CZ2020"].strip()
        name = row["CZName"].strip()
        if not re.fullmatch(r"[0-9]{5}", county) or not zone or not name or county in counties:
            raise ValueError(f"{path}: invalid or duplicate county-to-CZ record")
        if zone_names.setdefault(zone, name) != name:
            raise ValueError(f"{path}: one CZ has multiple names")
        counties[county] = (zone, name)
    if not counties:
        raise ValueError(f"{path}: county-to-CZ crosswalk has no records")
    return counties


def five_digit_code(value):
    match = re.fullmatch(r"([0-9]{1,5})(?:[.]0+)?", str(value).strip())
    return match[1].zfill(5) if match is not None else ""


def survey_zip(value):
    value = value.strip()
    if value.lower() in MISSING_ZIPS:
        return "", "missing_zip"
    zipcode = five_digit_code(value)
    return (zipcode, "") if zipcode else (value, "invalid_zip")


def load_respondents(path):
    respondents = {}
    fields = ("ResponseId", "resp_id", "sample", "zipcode")
    for row in csv_rows(path, fields):
        respondent_id = row["ResponseId"]
        zipcode, status = survey_zip(row["zipcode"])
        respondent = (row["resp_id"], row["sample"], zipcode, status)
        if not respondent_id or respondents.setdefault(respondent_id, respondent) != respondent:
            raise ValueError(f"{path}: inconsistent respondent ID, sample, or ZIP across rows")
    if not respondents:
        raise ValueError(f"{path}: survey has no respondent rows")
    return respondents


def load_zip_shares(path, rows, zipcodes, county_zones):
    zip_shares = {}
    seen = set()
    for zip_value, county_value, share_value in rows:
        zipcode = five_digit_code(zip_value)
        if zipcode not in zipcodes:
            continue
        county = five_digit_code(county_value)
        if not county:
            raise ValueError(f"{path}: invalid county code for a survey ZIP")
        if (zipcode, county) in seen:
            raise ValueError(f"{path}: duplicate ZIP-county pair")
        seen.add((zipcode, county))
        share = Decimal(str(share_value).strip())
        if not share.is_finite() or not 0 <= share <= 1:
            raise ValueError(f"{path}: invalid address share")
        shares = zip_shares.setdefault(zipcode, defaultdict(Decimal))
        if share > 0:
            shares[county_zones.get(county)] += share
    return zip_shares


def assign_zip(shares):
    if shares is None:
        return {"status": "zip_not_in_hud"}
    unmapped_share = shares.get(None, Decimal(0))
    residential_total = sum(shares.values())
    if residential_total and abs(residential_total - 1) > Decimal("0.001"):
        raise ValueError("HUD address shares must sum to one within ZIP, up to rounding")

    ranked = sorted(
        ((share, zone) for zone, share in shares.items() if zone is not None),
        reverse=True,
    )
    result = {"n_residential_czs": len(ranked), "unmatched_residential_share": unmapped_share}
    top_share, top_zone = ranked[0] if ranked else (None, None)
    second_share = ranked[1][0] if len(ranked) > 1 else None
    result.update(top_residential_share=top_share, second_residential_share=second_share)
    if unmapped_share:
        result["status"] = "county_not_in_usda"
    elif top_zone is None:
        result["status"] = "no_residential_addresses"
    elif second_share is not None and top_share - second_share <= TIE_TOLERANCE:
        result["status"] = "tied_zones"
    else:
        result.update(
            status="mapped", assignment_basis="hud_residential",
            cz2020=top_zone[0], cz_name=top_zone[1],
        )
    return result


def apply_historical_fallback(path, assignments, county_zones):
    eligible = {
        zipcode for zipcode, result in assignments.items()
        if result["status"] in {"no_residential_addresses", "zip_not_in_hud"}
    }
    shares_by_zip = load_zip_shares(path, historical_hud_rows(path), eligible, county_zones)
    for zipcode, shares in shares_by_zip.items():
        # The historical file contains all-address shares. Use it only when the
        # full ZIP is in one known zone, so no ranking by those shares is needed.
        if len(shares) != 1 or None in shares or abs(sum(shares.values()) - 1) > Decimal("0.001"):
            continue
        zone, name = next(iter(shares))
        assignments[zipcode].update(
            status="mapped", assignment_basis="hud_2023_single_cz", cz2020=zone, cz_name=name,
        )


def write_csv(path, fields, rows):
    with path.open("w", encoding="utf-8", newline="") as destination:
        writer = csv.DictWriter(destination, fieldnames=fields)
        writer.writeheader()
        writer.writerows(rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--survey", type=Path, required=True, help="Analysis sample CSV")
    parser.add_argument("--zip-county", type=Path, required=True, help="HUD ZIP-to-county CSV or XLSX")
    parser.add_argument("--county-cz", type=Path, required=True, help="Final USDA 2020 CZ CSV")
    parser.add_argument("--hud-2023-total", type=Path, help="Harvard archived HUD historical one-to-few CSV")
    parser.add_argument("--out-dir", type=Path, required=True)
    args = parser.parse_args()

    respondents = load_respondents(args.survey)
    zipcodes = {zipcode for _, _, zipcode, status in respondents.values() if not status}
    county_zones = load_county_zones(args.county_cz)
    zip_shares = load_zip_shares(
        args.zip_county, hud_rows(args.zip_county), zipcodes, county_zones,
    )
    assignments = {zipcode: assign_zip(zip_shares.get(zipcode)) for zipcode in sorted(zipcodes)}
    if args.hud_2023_total:
        apply_historical_fallback(args.hud_2023_total, assignments, county_zones)
    respondent_rows = []
    for response_id, (resp_id, sample, zipcode, status) in respondents.items():
        assignment = {"status": status} if status else assignments[zipcode]
        respondent_rows.append({
            "ResponseId": response_id, "resp_id": resp_id, "sample": sample,
            "zipcode": zipcode, **assignment,
        })

    args.out_dir.mkdir(parents=True, exist_ok=True)
    write_csv(
        args.out_dir / "zip_to_cz2020.csv", ZIP_OUTPUT_FIELDS,
        ({"zipcode": zipcode, **assignment} for zipcode, assignment in assignments.items()),
    )
    write_csv(
        args.out_dir / "respondent_cz2020.csv", ["ResponseId", "resp_id", "sample", *ZIP_OUTPUT_FIELDS],
        respondent_rows,
    )
    print(f"{len(assignments):,} unique survey ZIPs")
    counts = Counter(
        (row["sample"], row.get("assignment_basis", row["status"])) for row in respondent_rows
    )
    for (sample, mapping_result), count in sorted(counts.items()):
        print(f"sample={sample} {mapping_result}: {count:,} respondents")


if __name__ == "__main__":
    main()
