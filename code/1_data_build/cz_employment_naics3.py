"""Aggregate published NAICS3 employment to the USDA commuting zones."""

CZ_EMPLOYMENT_FIELDS = (
    "cz2020", "cz_name", "employment_year", "naics3", "published_naics3_employment",
    "cz_share_of_total_covered_employment", "cz_share_of_published_naics3_employment",
    "suppressed_county_ownership_cells",
)
CZ_COVERAGE_FIELDS = (
    "cz2020", "cz_name", "employment_year", "qcew_area_count", "total_covered_employment",
    "published_naics3_employment", "published_naics3_fraction_of_total",
    "unallocated_employment", "unallocated_fraction_of_total",
    "suppressed_naics3_county_ownership_cells",
)


def qcew_areas_for_czs(county_zones, home_czs):
    areas = {county: zone for county, zone in county_zones.items() if zone[0] in home_czs}
    if {zone for zone, _ in areas.values()} != home_czs:
        raise ValueError("At least one respondent CZ is missing from the USDA crosswalk")

    # BLS publishes Maui and Kalawao together under Maui's area code.
    if "15005" in areas:
        if areas["15005"] != areas.get("15009"):
            raise ValueError("BLS combines Maui and Kalawao, which must be in the same CZ")
        del areas["15005"]
    return areas


def build_cz_employment_shares(rows, areas, year):
    county_totals = {}
    jobs_by_cz = {}
    suppressed_by_cz = {}
    seen = set()
    for area, owner, code, employment in rows:
        key = (area, owner, code)
        if key in seen:
            raise ValueError("QCEW county, ownership, and industry record appears more than once")
        seen.add(key)
        if owner == "0":
            if employment is None:
                raise ValueError(f"QCEW total covered employment is suppressed for area {area}")
            county_totals[area] = employment
        elif code != "999":  # Exclude QCEW's unclassified activity from the NAICS3 distribution.
            zone = areas[area][0]
            if employment is None:
                suppressed = suppressed_by_cz.setdefault(zone, {})
                suppressed[code] = suppressed.get(code, 0) + 1
            else:
                jobs = jobs_by_cz.setdefault(zone, {})
                jobs[code] = jobs.get(code, 0) + employment

    missing = sorted(areas.keys() - county_totals.keys())
    if missing:
        raise ValueError(f"QCEW total covered employment is missing for areas {', '.join(missing)}")

    covered_by_cz = {}
    area_counts = {}
    zone_names = {}
    for area, (zone, name) in areas.items():
        covered_by_cz[zone] = covered_by_cz.get(zone, 0) + county_totals[area]
        area_counts[zone] = area_counts.get(zone, 0) + 1
        zone_names[zone] = name

    shares = []
    coverage = []
    for zone, name in sorted(zone_names.items(), key=lambda item: int(item[0])):
        jobs = jobs_by_cz.get(zone, {})
        suppressed = suppressed_by_cz.get(zone, {})
        covered = covered_by_cz[zone]
        published = sum(jobs.values())
        if covered <= 0 or published <= 0:
            raise ValueError(f"CZ {zone} has no covered employment or no published NAICS3 employment")

        identifiers = {"cz2020": zone, "cz_name": name, "employment_year": year}
        for code, employment in sorted(jobs.items()):
            if employment > 0:
                shares.append({
                    **identifiers, "naics3": code, "published_naics3_employment": employment,
                    "cz_share_of_total_covered_employment": employment / covered,
                    "cz_share_of_published_naics3_employment": employment / published,
                    "suppressed_county_ownership_cells": suppressed.get(code, 0),
                })
        coverage.append({
            **identifiers, "qcew_area_count": area_counts[zone], "total_covered_employment": covered,
            "published_naics3_employment": published, "published_naics3_fraction_of_total": published / covered,
            "unallocated_employment": covered - published, "unallocated_fraction_of_total": (covered - published) / covered,
            "suppressed_naics3_county_ownership_cells": sum(suppressed.values()),
        })
    return shares, coverage
