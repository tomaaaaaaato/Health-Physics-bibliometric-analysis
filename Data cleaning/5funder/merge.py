import csv
from collections import defaultdict
from pathlib import Path

DESKTOP = Path(r"C:/Users/FR/Desktop")
FILE_EID = DESKTOP / "5_chemicalscleaned.csv"
FILE_MAP = DESKTOP / "fundingrule.csv"
OUTPUT = DESKTOP / "matched_funder.csv"
OUTPUT_CLEANED = DESKTOP / "6_fundercleaned.csv"
OUTPUT_FUNDER_LIST = DESKTOP / "funder_list.csv"

NOT_FOUND = "NOT_FOUND"
EMPTY_FUNDING_DETAILS = "EMPTY_FUNDING_DETAILS"


def detect_encoding(path):
    raw = path.read_bytes()
    for enc in ("utf-8-sig", "gb18030", "gbk", "cp1252", "latin1"):
        try:
            raw.decode(enc)
            return enc
        except UnicodeDecodeError:
            continue
    return "latin1"


def read_csv_dicts(path):
    with path.open(encoding=detect_encoding(path), newline="") as f:
        reader = csv.DictReader(f)
        fields = reader.fieldnames or []
        rows = []
        for row in reader:
            if None in row:
                raise ValueError(f"Too many fields in {path}, line {reader.line_num}")
            rows.append({key: value if value is not None else "" for key, value in row.items()})
    return rows, fields


def normalize_text(value):
    return " ".join(str(value or "").strip().split())


def split_funding_details(value):
    return [item for x in normalize_text(value).split(";")
            if (item := normalize_text(x))]


def build_mapping(rows):
    # Only use explicit Funding_Details -> Funder_full_name rules.
    exact = defaultdict(list)
    for row in rows:
        key = "; ".join(split_funding_details(row.get("Funding_Details")))
        names = split_funding_details(row.get("Funder_full_name"))
        if not key or not names:
            continue
        for name in names:
            if name not in exact[key]:
                exact[key].append(name)
    return dict(exact)


def iter_funding_items(value, exact):
    # Prefer longest explicit rules, including the rare rule containing ';'.
    parts = split_funding_details(value)
    max_parts = max((len(key.split(";")) for key in exact), default=1)
    i = 0
    while i < len(parts):
        for length in range(min(max_parts, len(parts) - i), 1, -1):
            key = "; ".join(parts[i:i + length])
            if key in exact:
                yield key
                i += length
                break
        else:
            yield parts[i]
            i += 1


def write_csv(path, fields, rows):
    with path.open("w", encoding="utf-8", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=fields)
        writer.writeheader()
        writer.writerows(rows)


def main():
    rows_eid, fields_eid = read_csv_dicts(FILE_EID)
    rows_map, fields_map = read_csv_dicts(FILE_MAP)
    for path, fields, required in (
        (FILE_EID, fields_eid, {"EID", "Funding Details"}),
        (FILE_MAP, fields_map, {"Funding_Details", "Funder_full_name"}),
    ):
        missing = required - set(fields)
        if missing:
            raise ValueError(f"{path.name} missing columns: {sorted(missing)}")

    exact = build_mapping(rows_map)
    output_rows = []
    cleaned_rows = []
    unmatched = set()
    all_funders = set()
    funder_list_records = set()
    modified_rows = 0

    for row in rows_eid:
        eid = normalize_text(row.get("EID"))
        original = normalize_text(row.get("Funding Details"))
        cleaned_row = row.copy()
        cleaned_terms = []
        seen_terms = set()
        seen_audit = set()

        def add_term(term):
            if term and term not in seen_terms:
                cleaned_terms.append(term)
                seen_terms.add(term)

        def add_audit(item, name):
            # Keep traceability for unmatched records; count matched funders
            # only once per publication row, even if several grants match.
            signature = (name, item if name == NOT_FOUND else "")
            if signature not in seen_audit:
                output_rows.append({
                    "EID": eid,
                    "Funding Details": original,
                    "Matched_Funding_Details": item,
                    "Funder_full_name": name,
                })
                seen_audit.add(signature)

        items = list(iter_funding_items(original, exact))
        if not items:
            add_audit(EMPTY_FUNDING_DETAILS, EMPTY_FUNDING_DETAILS)

        for item in items:
            names = exact.get(item)
            if names:
                for name in names:
                    add_term(name)
                    funder_list_records.add((item, name, "MATCHED"))
                    add_audit(item, name)
            else:
                # Preserve unmatched source text for manual review.
                add_term(item)
                add_audit(item, NOT_FOUND)
                unmatched.add(item)
                funder_list_records.add((item, item, NOT_FOUND))

        # Replace only the original Funding Details field with full names.
        # Preserve all other original fields, publication order and row count.
        cleaned_row["Funding Details"] = "; ".join(cleaned_terms)
        cleaned_rows.append(cleaned_row)
        # Collect unique funder names from the cleaned publication records.
        all_funders.update(cleaned_terms)
        modified_rows += int(cleaned_row["Funding Details"] != row.get("Funding Details", ""))

    assert len(cleaned_rows) == len(rows_eid)
    write_csv(OUTPUT, ["EID", "Funding Details", "Matched_Funding_Details", "Funder_full_name"], output_rows)
    write_csv(OUTPUT_CLEANED, fields_eid, cleaned_rows)
    # Keep every distinct original funding entry and its matching outcome.
    # Several original entries may map to the same standardized funder.
    write_csv(
        OUTPUT_FUNDER_LIST,
        ["Funding_Details", "Funder_full_name", "Match_status"],
        (
            {"Funding_Details": item, "Funder_full_name": name, "Match_status": status}
            for item, name, status in sorted(
                funder_list_records,
                key=lambda x: (x[1].casefold(), x[1], x[0].casefold(), x[0], x[2]),
            )
        ),
    )
    print(f"Unique original-to-funder records: {len(funder_list_records)}")
    print(f"Unique funders in cleaned dataset: {len(all_funders)}")
    print(f"Funder list: {OUTPUT_FUNDER_LIST}")
    print(f"Publications: {len(rows_eid)}")
    print(f"Modified rows: {modified_rows}")
    print(f"Unique unmatched funding details: {len(unmatched)}")
    print(f"Matching report: {OUTPUT}")
    print(f"Cleaned dataset: {OUTPUT_CLEANED}")


if __name__ == "__main__":
    main()
