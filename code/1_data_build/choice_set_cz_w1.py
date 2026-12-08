"""Compare the five-firm industry mix with its home CZ's published industry mix."""

CHOICE_IDENTIFIERS = ("resp_id", "sample", "cz2020", "cz_mapping_status")
CZ_SHARE = "cz_share_of_published_naics3_employment"
COVERAGE = "published_naics3_fraction_of_total"
SCORE_IDENTIFIERS = ("ResponseId", *CHOICE_IDENTIFIERS, "employment_year", COVERAGE)
W1_FIELDS = (*SCORE_IDENTIFIERS, "w1_choice_set_cz")
AVERAGE_CZ_W1 = "w1_choice_set_average_cz"
DIFFERENCED_W1 = "differenced_w1"
DIFFERENCED_W1_FIELDS = (*W1_FIELDS, AVERAGE_CZ_W1, DIFFERENCED_W1)
AVERAGE_CZ_FIELDS = ("naics3", "respondent_average_cz_share", "n_mapped_respondents")
EXPOSURE_FIELDS = (*SCORE_IDENTIFIERS, "differenced_exposure", "double_differenced_exposure")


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


def build_home_w1_rows(choice_sets, cz_distributions, coverage_rows):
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


def respondent_average_cz(home_distances, cz_distributions):
    counts = {}
    for row in home_distances:
        zone = row["cz2020"]
        if zone:
            counts[zone] = counts.get(zone, 0) + 1
    n_mapped = sum(counts.values())
    if not n_mapped:
        raise ValueError("A respondent-average CZ distribution requires mapped respondents")

    weighted_shares = {}
    for zone, count in sorted(counts.items()):
        _, shares = cz_distributions[zone]
        for industry, share in shares.items():
            weighted_shares[industry] = weighted_shares.get(industry, 0) + count * share
    return {industry: mass / n_mapped for industry, mass in weighted_shares.items()}, n_mapped


def build_exposure_rows(home_distances, choice_sets, cz_distributions, average_cz_shares, n_mapped):
    choice_totals = {}
    for row in home_distances:
        if row["cz2020"]:
            _, shares = choice_sets[row["ResponseId"]]
            for industry, share in shares.items():
                choice_totals[industry] = choice_totals.get(industry, 0) + share
    average_choice_shares = {industry: total / n_mapped for industry, total in choice_totals.items()}

    # The average choice set's differential exposure is common to everyone in a CZ.
    local_gaps = {}
    average_choice_exposure = {}
    for zone, (_, shares) in cz_distributions.items():
        gaps = {
            industry: shares.get(industry, 0) - average_cz_shares.get(industry, 0)
            for industry in average_choice_shares
        }
        local_gaps[zone] = gaps
        average_choice_exposure[zone] = sum(
            share * gaps[industry] for industry, share in average_choice_shares.items()
        )

    result = []
    for home_row in home_distances:
        row = {field: home_row[field] for field in SCORE_IDENTIFIERS if field in home_row}
        zone = row["cz2020"]
        if zone:
            _, choice_shares = choice_sets[row["ResponseId"]]
            exposure = sum(share * local_gaps[zone][industry] for industry, share in choice_shares.items())
            row.update(
                differenced_exposure=exposure,
                double_differenced_exposure=exposure - average_choice_exposure[zone],
            )
        result.append(row)
    return result


def build_industry_representation_outputs(choice_rows, cz_rows, coverage_rows):
    choice_sets = group_distributions(choice_rows, "ResponseId", CHOICE_IDENTIFIERS, "choice_set_share")
    cz_distributions = group_distributions(cz_rows, "cz2020", ("employment_year",), CZ_SHARE)
    home_distances = build_home_w1_rows(choice_sets, cz_distributions, coverage_rows)
    average_shares, n_mapped = respondent_average_cz(home_distances, cz_distributions)
    average_rows = [
        {"naics3": industry, "respondent_average_cz_share": share, "n_mapped_respondents": n_mapped}
        for industry, share in sorted(average_shares.items())
    ]

    differenced_distances = []
    for row in home_distances:
        _, choice_shares = choice_sets[row["ResponseId"]]
        benchmark_distance = categorical_w1(choice_shares, average_shares)
        adjusted = {**row, AVERAGE_CZ_W1: benchmark_distance}
        if "w1_choice_set_cz" in row:
            adjusted[DIFFERENCED_W1] = row["w1_choice_set_cz"] - benchmark_distance
        differenced_distances.append(adjusted)
    exposure_rows = build_exposure_rows(home_distances, choice_sets, cz_distributions, average_shares, n_mapped)
    return home_distances, average_rows, differenced_distances, exposure_rows
