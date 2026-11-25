"""Count the industries of the five firms shown to each survey respondent."""

CHOICE_SET_NAICS3_FIELDS = (
    "ResponseId", "resp_id", "sample", "naics3", "firm_count", "choice_set_share",
)
CHOICE_SET_SLOTS = {"1", "2", "3", "4", "5"}


def build_firm_naics3_lookup(rows):
    """Validate the firm crosswalk and key its three-digit NAICS codes by firm name."""
    lookup = {}
    for row in rows:
        firm = (row["firm_name"] or "").strip()
        code = str(row["naics3"]).strip()
        if not firm or len(code) != 3 or not code.isascii() or not code.isdecimal():
            raise ValueError("Firm NAICS3 crosswalk has a blank name or invalid industry code")
        if firm in lookup:
            raise ValueError(f"Firm NAICS3 crosswalk has multiple rows for {firm!r}")
        lookup[firm] = code
    if not lookup:
        raise ValueError("Firm NAICS3 crosswalk has no firms")
    return lookup


def build_choice_set_naics3_shares(survey_rows, firm_naics3):
    """Return one row per respondent and industry shown, independent of ratings."""
    respondents = {}
    response_ids = {}
    firm_ids = {}
    firm_names = {}
    for row in survey_rows:
        response_id = row["ResponseId"]
        resp_id = row["resp_id"]
        sample = row["sample"]
        slot = str(row["option_number"]).strip()
        firm_id = row["firm_id"]
        firm = (row["firm"] or "").strip()
        keys = (response_id, resp_id, sample, firm_id, firm)
        if None in keys or "" in keys or slot not in CHOICE_SET_SLOTS:
            raise ValueError("Survey row has a missing respondent, sample, or firm, or an invalid slot")
        if response_ids.setdefault(resp_id, response_id) != response_id:
            raise ValueError("Survey resp_id refers to more than one ResponseId")
        if firm_ids.setdefault(firm, firm_id) != firm_id or firm_names.setdefault(firm_id, firm) != firm:
            raise ValueError(f"Survey firm ID and name disagree for {firm!r}")
        if firm not in firm_naics3:
            raise ValueError(f"Survey firm {firm!r} is missing from the NAICS3 crosswalk")

        previous_resp_id, previous_sample, slots = respondents.setdefault(response_id, (resp_id, sample, {}))
        if (previous_resp_id, previous_sample) != (resp_id, sample):
            raise ValueError("Survey resp_id or sample varies within a respondent's choice set")
        if slot in slots:
            raise ValueError("Survey has more than one row for a respondent's choice-set slot")
        slots[slot] = firm

    if not respondents:
        raise ValueError("Survey has no choice sets")
    result = []
    for response_id, (resp_id, sample, slots) in sorted(respondents.items()):
        if slots.keys() != CHOICE_SET_SLOTS or len(set(slots.values())) != len(CHOICE_SET_SLOTS):
            raise ValueError("Each respondent's choice set must contain five slots and five distinct firms")

        counts = {}
        for firm in slots.values():
            code = firm_naics3[firm]
            counts[code] = counts.get(code, 0) + 1
        for code, count in sorted(counts.items()):
            result.append({
                "ResponseId": response_id,
                "resp_id": resp_id,
                "sample": sample,
                "naics3": code,
                "firm_count": count,
                "choice_set_share": count / len(CHOICE_SET_SLOTS),
            })
    return result
