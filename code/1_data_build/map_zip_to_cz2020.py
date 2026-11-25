"""Assign survey ZIPs to USDA 2020 commuting zones from validated address shares."""

# Treat totals within 0.001 of one as rounding and top shares within 1e-12 as tied.
SHARE_SUM_SCALE = 1_000
TIE_SCALE = 1_000_000_000_000


def sum_zip_shares_by_cz(rows, county_zones):
    zip_shares = {}
    for zipcode, county, share in rows:
        shares = zip_shares.setdefault(zipcode, {})
        if share > 0:
            zone = county_zones.get(county)
            shares[zone] = shares.get(zone, 0) + share
    return zip_shares


def assign_zip(shares):
    if shares is None:
        return {"status": "zip_not_in_hud"}
    unmapped_share = shares.get(None, 0)
    residential_total = sum(shares.values())
    if residential_total and abs(residential_total - 1) * SHARE_SUM_SCALE > 1:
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
    elif second_share is not None and (top_share - second_share) * TIE_SCALE <= 1:
        result["status"] = "tied_zones"
    else:
        result.update(
            status="mapped", assignment_basis="hud_residential",
            cz2020=top_zone[0], cz_name=top_zone[1],
        )
    return result


def assign_residential_zips(zipcodes, rows, county_zones):
    zip_shares = sum_zip_shares_by_cz(rows, county_zones)
    return {zipcode: assign_zip(zip_shares.get(zipcode)) for zipcode in sorted(zipcodes)}


def historical_fallback_zipcodes(assignments):
    return {
        zipcode for zipcode, result in assignments.items()
        if result["status"] in {"no_residential_addresses", "zip_not_in_hud"}
    }


def apply_historical_fallback(assignments, rows, county_zones):
    shares_by_zip = sum_zip_shares_by_cz(rows, county_zones)
    for zipcode, shares in shares_by_zip.items():
        # All reported address weight must fall in one known zone.
        if len(shares) != 1 or None in shares or abs(sum(shares.values()) - 1) * SHARE_SUM_SCALE > 1:
            continue
        zone, name = next(iter(shares))
        assignments[zipcode].update(
            status="mapped", assignment_basis="hud_2023_single_cz", cz2020=zone, cz_name=name,
        )


if __name__ == "__main__":
    raise SystemExit("Run run_zip_to_cz2020.py to build the ZIP and respondent CZ files.")
