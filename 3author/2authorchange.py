import pandas as pd
import re
import unicodedata
from decimal import Decimal, InvalidOperation
from collections import Counter


yuan_file = r"C:\Users\FR\Desktop\yuan1.csv"
author_file = r"C:\Users\FR\Desktop\author1.csv"

output_file = r"C:\Users\FR\Desktop\yuan_updated.csv"
unmatched_file = r"C:\Users\FR\Desktop\unmatched_author_changes.csv"
conflict_file = r"C:\Users\FR\Desktop\NAAS\mapping_conflicts.csv"
author_changecounts_file = r"C:\Users\FR\Desktop\author_changecounts.csv"


def clean_text(x):
  #retain special letters: ö, é, ß, ä
    if pd.isna(x):
        return ""

    x = str(x).strip()

    if x.lower() == "nan":
        return ""

    x = unicodedata.normalize("NFC", x)

    return x


def clean_id(x):
    #unify scientific notation
    x = clean_text(x)

    if x == "":
        return ""

    if re.fullmatch(r"\d+\.0+", x):
        x = x.split(".")[0]

    if re.search(r"[eE]", x):
        try:
            x = str(int(Decimal(x)))
        except (InvalidOperation, ValueError):
            pass

    return x.strip()


def normalize_name(name):
    name = clean_text(name)
    name = re.sub(r"\s+", " ", name)
    return name.strip().lower()


def make_key(name, author_id):
    return (normalize_name(name), clean_id(author_id))


def parse_author_item(item):
    item = clean_text(item)

    match = re.match(r"^(.*?)\s*\(([^()]*)\)\s*$", item)

    if not match:
        return None, None

    name = clean_text(match.group(1))
    author_id = clean_id(match.group(2))

    return name, author_id


yuan_df = pd.read_csv(
    yuan_file,
    encoding="utf-8-sig",
    dtype=str,
    keep_default_na=False
)

author_df = pd.read_csv(
    author_file,
    encoding="utf-8-sig",
    dtype=str,
    keep_default_na=False
)

# Remove leading and trailing spaces from column names
yuan_df.columns = yuan_df.columns.str.strip()
author_df.columns = author_df.columns.str.strip()


required_yuan_cols = ["Author_full_names"]
required_author_cols = ["author_name", "Author_ID", "namechange", "Idchange"]

for col in required_yuan_cols:
    if col not in yuan_df.columns:
        raise ValueError(f"yuan.csv Missing required columns：{col}")

for col in required_author_cols:
    if col not in author_df.columns:
        raise ValueError(f"author.csv Missing required columns：{col}")


replacement_map = {}
conflicts = []

for idx, row in author_df.iterrows():
    old_name = clean_text(row.get("author_name", ""))
    old_id = clean_id(row.get("Author_ID", ""))

    namechange = clean_text(row.get("namechange", ""))
    idchange = clean_id(row.get("Idchange", ""))

    if old_name == "" or old_id == "":
        continue

    if namechange == "" and idchange == "":
        continue

    key = make_key(old_name, old_id)

    new_name = namechange if namechange != "" else None
    new_id = idchange if idchange != "" else None

    new_value = {
        "old_name": old_name,
        "old_id": old_id,
        "new_name": new_name,
        "new_id": new_id,
        "source_row": idx + 2
    }

    if key not in replacement_map:
        replacement_map[key] = new_value
    else:
        previous = replacement_map[key]

        previous_new_name = previous["new_name"]
        previous_new_id = previous["new_id"]

        merged_new_name = previous_new_name if previous_new_name is not None else new_name
        merged_new_id = previous_new_id if previous_new_id is not None else new_id

        name_conflict = (
            previous_new_name is not None
            and new_name is not None
            and previous_new_name != new_name
        )

        id_conflict = (
            previous_new_id is not None
            and new_id is not None
            and previous_new_id != new_id
        )

        if name_conflict or id_conflict:
            conflicts.append({
                "author_name": old_name,
                "Author_ID": old_id,
                "previous_new_name": previous_new_name,
                "previous_new_id": previous_new_id,
                "current_new_name": new_name,
                "current_new_id": new_id,
                "previous_source_row": previous["source_row"],
                "current_source_row": idx + 2
            })
        else:
            replacement_map[key]["new_name"] = merged_new_name
            replacement_map[key]["new_id"] = merged_new_id


if conflicts:
    conflict_df = pd.DataFrame(conflicts)
    conflict_df.to_csv(conflict_file, index=False, encoding="utf-8-sig")

    raise ValueError(
        f"One `author_name` + `Author_ID` corresponds to multiple pairs"
        f"please check：{conflict_file}"
    )



# Replace Author_full_names in yuan.csv

change_logs = []
used_keys = set()


def update_author_full_names(author_full_names, row_index, eid_value=""):
    if pd.isna(author_full_names):
        original_author_full_names = ""
    else:
        original_author_full_names = str(author_full_names)

    author_full_names_clean = clean_text(author_full_names)

    if author_full_names_clean == "":
        return original_author_full_names, 0

    items = [x.strip() for x in author_full_names_clean.split(";") if x.strip()]

    if len(items) == 0:
        return original_author_full_names, 0

    updated_items = []
    replace_count = 0

    for item in items:
        old_name, old_id = parse_author_item(item)

        if old_name is None or old_id is None:
            updated_items.append(item)
            continue

        key = make_key(old_name, old_id)

        if key in replacement_map:
            change_info = replacement_map[key]

            final_name = (
                change_info["new_name"]
                if change_info["new_name"] is not None
                else old_name
            )

            final_id = (
                change_info["new_id"]
                if change_info["new_id"] is not None
                else old_id
            )

            new_item = f"{final_name} ({final_id})"

            updated_items.append(new_item)
            replace_count += 1
            used_keys.add(key)

            change_logs.append({
                "yuan_row": row_index + 2,
                "EID": eid_value,
                "old_item": item,
                "new_item": new_item,
                "old_name": old_name,
                "old_id": old_id,
                "new_name": final_name,
                "new_id": final_id
            })
        else:
            updated_items.append(item)

    if replace_count == 0:
        return original_author_full_names, 0

    return "; ".join(updated_items), replace_count


yuan_df["Author_full_names_original"] = yuan_df["Author_full_names"]

updated_author_full_names = []
replace_counts = []

for row_index, row in yuan_df.iterrows():
    eid_value = clean_text(row.get("EID", ""))

    updated_value, count = update_author_full_names(
        row["Author_full_names"],
        row_index=row_index,
        eid_value=eid_value
    )

    updated_author_full_names.append(updated_value)
    replace_counts.append(count)

yuan_df["Author_full_names"] = updated_author_full_names
yuan_df["Author_replace_count"] = replace_counts


unmatched_rows = []

for key, value in replacement_map.items():
    if key not in used_keys:
        unmatched_rows.append({
            "author_name": value["old_name"],
            "Author_ID": value["old_id"],
            "namechange": value["new_name"] if value["new_name"] is not None else "",
            "Idchange": value["new_id"] if value["new_id"] is not None else "",
            "author_csv_source_row": value["source_row"]
        })

unmatched_df = pd.DataFrame(unmatched_rows)


records = []

for _, row in yuan_df.iterrows():
    eid = clean_text(row.get("EID", ""))

    author_full_value = clean_text(row.get("Author_full_names", ""))

    if author_full_value == "":
        continue

    authors = [a.strip() for a in author_full_value.split(";") if a.strip()]

    for author in authors:
        author = unicodedata.normalize("NFC", author)
        match = re.search(r"\(([^()]*)\)\s*$", author)

        if match:
            author_id = clean_id(match.group(1).strip())
            author_name = clean_text(author[:match.start()].strip())
        else:
            author_id = ""
            author_name = clean_text(author.strip())

        records.append({
            "EID": eid,
            "author_name": author_name,
            "Author_ID": author_id
        })


author_changecounts_df = pd.DataFrame(records)

if len(author_changecounts_df) > 0:
    author_changecounts_df["author_name_count"] = (
        author_changecounts_df
        .groupby("author_name")["author_name"]
        .transform("count")
    )

    author_changecounts_df["Author_ID_count"] = (
        author_changecounts_df
        .groupby("Author_ID")["Author_ID"]
        .transform("count")
    )
else:
    author_changecounts_df = pd.DataFrame(
        columns=[
            "EID",
            "author_name",
            "Author_ID",
            "author_name_count",
            "Author_ID_count"
        ]
    )


yuan_df.to_csv(output_file, index=False, encoding="utf-8-sig")


unmatched_df.to_csv(unmatched_file, index=False, encoding="utf-8-sig")

author_changecounts_df.to_csv(
    author_changecounts_file,
    index=False,
    encoding="utf-8-sig"
)

