"""Compare the five-firm industry mix with its home CZ's published industry mix."""

CHOICE_IDENTIFIERS = ("resp_id", "sample", "cz2020", "cz_mapping_status")
CZ_SHARE = "cz_share_of_published_naics3_employment"
COVERAGE = "published_naics3_fraction_of_total"
W1_FIELDS = (
    "ResponseId", *CHOICE_IDENTIFIERS, "employment_year", COVERAGE, "w1_choice_set_cz",
)


def group_distributions(rows, key, identifiers, share_field):
    groups = {}
    for row in rows:
        group = row[key]
        industry = row["naics3"]
        share = float(row[share_field])
        if not group or len(industry) != 3 or not industry.isascii() or not industry.isdecimal():
            raise ValueError(f"Invalid {key} or NAICS3 in {share_field} rows")
        if not 0 <= share <= 1:
            raise ValueError(f"{share_field} must be between zero and one")

        metadata = tuple(row[field] for field in identifiers)
        group_metadata, shares = groups.setdefault(group, (metadata, {}))
        if metadata != group_metadata or industry in shares:
            raise ValueError(f"Inconsistent identifiers or duplicate NAICS3 within {key}")
        shares[industry] = share

    if not groups or any(abs(sum(shares.values()) - 1) > 1e-9 for _, shares in groups.values()):
        raise ValueError(f"{share_field} must sum to one within each {key}")
    return groups


def categorical_w1(choice_shares, cz_shares):
    # With unit cost between distinct industries, only common mass stays in place.
    overlap = sum(min(share, cz_shares.get(industry, 0)) for industry, share in choice_shares.items())
    return max(0.0, 1.0 - overlap)


def build_w1_rows(choice_rows, cz_rows, coverage_rows):
    choice_sets = group_distributions(choice_rows, "ResponseId", CHOICE_IDENTIFIERS, "choice_set_share")
    cz_distributions = group_distributions(cz_rows, "cz2020", ("employment_year",), CZ_SHARE)
    coverage_by_cz = {}
    for row in coverage_rows:
        zone = row["cz2020"]
        fraction = float(row[COVERAGE])
        if zone in coverage_by_cz or not 0 < fraction < float("inf"):
            raise ValueError("Duplicate CZ or invalid publication coverage")
        coverage_by_cz[zone] = (row["employment_year"], fraction)
    if coverage_by_cz.keys() != cz_distributions.keys():
        raise ValueError("CZ distribution and coverage files contain different CZs")

    result = []
    for response_id, (metadata, choice_shares) in sorted(choice_sets.items()):
        row = {"ResponseId": response_id, **dict(zip(CHOICE_IDENTIFIERS, metadata))}
        zone = row["cz2020"]
        if bool(zone) != (row["cz_mapping_status"] == "mapped"):
            raise ValueError("CZ code and mapping status disagree for a choice set")
        if zone:
            if zone not in cz_distributions:
                raise ValueError(f"No employment distribution for mapped CZ {zone}")
            (year,), cz_shares = cz_distributions[zone]
            coverage_year, fraction = coverage_by_cz[zone]
            if year != coverage_year:
                raise ValueError(f"CZ {zone} has inconsistent employment years")
            row.update(
                employment_year=year,
                published_naics3_fraction_of_total=fraction,
                w1_choice_set_cz=categorical_w1(choice_shares, cz_shares),
            )
        result.append(row)
    return result
