import csv
from pathlib import Path

DESKTOP = Path(r"C:/Users/FR/Desktop")
FILE_EID = DESKTOP / "5_chemicalscleaned.csv"
FILE_MAP = DESKTOP / "fundingrule.csv"
OUTPUT = DESKTOP / "matched_funder.csv"
OUTPUT_CLEANED = DESKTOP / "6_fundercleaned.csv"

NOT_FOUND = "NOT_FOUND"
EMPTY_FUNDING_DETAILS = "EMPTY_FUNDING_DETAILS"

FUNDER_INFO_COLS = ["funder_abbr", "funder_area", "funder_num"]


def detect_encoding(path):
    for enc in ("utf-8-sig", "utf-8", "gb18030", "gbk", "cp1252", "latin1"):
        try:
            with open(path, "r", encoding=enc, newline="") as f:
                f.read(4096)
            return enc
        except UnicodeDecodeError:
            continue
    return "latin1"


def read_csv_dicts(path):
    enc = detect_encoding(path)
    with open(path, "r", encoding=enc, newline="") as f:
        reader = csv.reader(f)
        fieldnames = next(reader, [])
        rows = []
        for values in reader:
            if len(values) > len(fieldnames):
                raise ValueError(f"Too many fields in {path}, line {reader.line_num}")
            values += [""] * (len(fieldnames) - len(values))
            rows.append(dict(zip(fieldnames, values)))
    return rows, fieldnames, enc


def normalize_text(x):
    if x is None:
        return ""
    return " ".join(str(x).strip().split())


def split_funding_details(value):
    value = normalize_text(value)

    if value == "":
        return []

    return [
        normalize_text(item)
        for item in value.split(";")
        if normalize_text(item)
    ]


def main():
    rows_eid, fields_eid, enc_eid = read_csv_dicts(FILE_EID)
    rows_map, fields_map, enc_map = read_csv_dicts(FILE_MAP)

    required_eid_cols = {"EID", "Funding Details"}
    required_map_cols = {"Funding_Details", "Funder_full_name"}

    missing_eid = required_eid_cols - set(fields_eid)
    missing_map = required_map_cols - set(fields_map)

    if missing_eid:
        raise ValueError(f"5_chemicalscleaned.csv missing columns: {missing_eid}")

    if missing_map:
        raise ValueError(f"fundingclean.csv missing columns: {missing_map}")

    # Map each funding detail to one or more standardized funders.
    funding_to_records = {}
    seen_records = set()

    for r in rows_map:
        key = normalize_text(r.get("Funding_Details"))
        funder = normalize_text(r.get("Funder_full_name"))

        if not key or not funder:
            continue

        rec = {
            "Matched_Funding_Details": normalize_text(r.get("Funding_Details")),
            "Funder_full_name": funder,
        }

        for col in FUNDER_INFO_COLS:
            rec[col] = normalize_text(r.get(col)) if col in fields_map else ""

        sig = (
            key,
            rec["Matched_Funding_Details"],
            rec["Funder_full_name"],
            rec["funder_abbr"],
            rec["funder_area"],
            rec["funder_num"],
        )

        if sig not in seen_records:
            funding_to_records.setdefault(key, []).append(rec)
            seen_records.add(sig)

    output_rows = []
    cleaned_rows = []
    modified_rows = 0

    for row in rows_eid:
        eid = normalize_text(row.get("EID"))
        original_funding_details = normalize_text(row.get("Funding Details"))
        cleaned_row = row.copy()
        cleaned_terms = []
        seen_cleaned_terms = set()

        def add_cleaned_term(term):
            if term and term not in seen_cleaned_terms:
                cleaned_terms.append(term)
                seen_cleaned_terms.add(term)

        # Preserve records without funding information.
        if original_funding_details == "":
            output_rows.append({
                "EID": eid,
                "Funding Details": "",
                "Matched_Funding_Details": EMPTY_FUNDING_DETAILS,
                "Funder_full_name": EMPTY_FUNDING_DETAILS,
                "funder_abbr": "",
                "funder_area": "",
                "funder_num": "",
            })
            cleaned_row["Funding Details"] = ""
            cleaned_rows.append(cleaned_row)
            continue

        funding_items = split_funding_details(original_funding_details)

        # Deduplicate funders within each publication record.
        seen_funders_for_this_eid = set()
        seen_unmatched_for_this_eid = set()

        for funding_item in funding_items:
            key = normalize_text(funding_item)
            matched_records = funding_to_records.get(key, [])

            if matched_records:
                for rec in matched_records:
                    funder = rec["Funder_full_name"]
                    add_cleaned_term(funder)

                    if funder not in seen_funders_for_this_eid:
                        output_rows.append({
                            "EID": eid,

                            # Original funding details for this publication.
                            "Funding Details": original_funding_details,

                            # Matched entry in the mapping table.
                            "Matched_Funding_Details": rec["Matched_Funding_Details"],

                            # Standardized funder information.
                            "Funder_full_name": rec["Funder_full_name"],
                            "funder_abbr": rec["funder_abbr"],
                            "funder_area": rec["funder_area"],
                            "funder_num": rec["funder_num"],
                        })

                        seen_funders_for_this_eid.add(funder)

            else:
                # Keep unmatched funding details in the cleaned dataset.
                add_cleaned_term(funding_item)
                if key not in seen_unmatched_for_this_eid:
                    output_rows.append({
                        "EID": eid,
                        "Funding Details": original_funding_details,
                        "Matched_Funding_Details": funding_item,
                        "Funder_full_name": NOT_FOUND,
                        "funder_abbr": "",
                        "funder_area": "",
                        "funder_num": "",
                    })

                    seen_unmatched_for_this_eid.add(key)

        # Replace only the Funding Details column, preserving row order.
        cleaned_row["Funding Details"] = "; ".join(cleaned_terms)
        cleaned_rows.append(cleaned_row)
        modified_rows += int(cleaned_row["Funding Details"] != row.get("Funding Details", ""))

    output_cols = [
        "EID",
        "Funding Details",
        "Matched_Funding_Details",
        "Funder_full_name",
        "funder_abbr",
        "funder_area",
        "funder_num",
    ]

    with open(OUTPUT, "w", encoding="utf-8", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=output_cols)
        writer.writeheader()
        writer.writerows(output_rows)

    assert len(cleaned_rows) == len(rows_eid)

    with open(OUTPUT_CLEANED, "w", encoding="utf-8", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=fields_eid)
        writer.writeheader()
        writer.writerows(cleaned_rows)

if __name__ == "__main__":
    main()