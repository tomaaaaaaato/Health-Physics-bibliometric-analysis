import pandas as pd
import re
from pathlib import Path

desktop = Path(r"C:/Users/FR/Desktop")

input_file = desktop / "4_authorcleaned.csv"
synonym_file = desktop / "synonyms.csv"
output_file = desktop / "5_chemicalscleaned.csv"

df = pd.read_csv(
    input_file,
    dtype=str,
    keep_default_na=False,
    skip_blank_lines=False,
    encoding="utf-8-sig"
)

syn_df = pd.read_csv(
    synonym_file,
    dtype=str,
    keep_default_na=False,
    encoding="utf-8-sig"
)

df.columns = df.columns.str.strip()
syn_df.columns = syn_df.columns.str.strip()

keyword_col = "Chemicals/CAS"


# Normalize whitespace, remove CAS numbers and trailing commas
def normalize_keyword(word):

    word = str(word).strip()
    word = re.sub(r"\s+", " ", word)

    # Remove CAS registry numbers at the end of each keyword
    word = re.sub(
        r"\s*,\s*\d{2,7}-\d{2}-\d\s*$",
        "",
        word
    )

    # Remove one or multiple trailing CAS registry numbers
    word = re.sub(
        r"(?:\s*,\s*\d{2,7}-\d{2}-\d)+\s*,?\s*$",
        "",
        word
    )

    # Remove trailing commas
    word = re.sub(r"[\s,]+$", "", word)

    # Standardize isotope notation
    word = re.sub(
        r"\b([A-Za-z]+)[ -]+(\d{1,3}(?:m\d*)?)\b",
        r"\1-\2",
        word,
        flags=re.IGNORECASE
    )

    return word.strip()

# Generate case-insensitive matching keys
def normalize_key(word):

    return normalize_keyword(word).lower()


# Capitalize each word while preserving isotope suffixes
def title_keyword(word):

    return re.sub(
        r"(?<![\w])[^\W\d_]+",
        lambda m: m.group().capitalize(),
        word.lower()
    )


# Build the synonym mapping
syn_map = {}

for _, row in syn_df.iterrows():

    standard = normalize_keyword(row["standard_keyword"])

    if not standard:
        continue

    synonyms = row["synonyms"].split(";")
    synonyms.append(standard)

    for synonym in synonyms:

        key = normalize_key(synonym)

        if not key:
            continue

        if key in syn_map:
            if normalize_key(syn_map[key]) != normalize_key(standard):
                raise ValueError(
                    f"Conflicting synonym: {synonym}\n"
                    f"Existing standard: {syn_map[key]}\n"
                    f"New standard: {standard}"
                )

        syn_map[key] = standard


# Replace synonyms and remove duplicates within each article
def clean_chemicals(value):

    if not str(value).strip():
        return ""

    words = str(value).split(";")

    cleaned_words = []
    seen = set()

    for word in words:

        word = normalize_keyword(word)

        if not word:
            continue

        key = normalize_key(word)

        # Replace synonyms with standard terms
        word = syn_map.get(key, word)

        word = normalize_keyword(word)

        # Remove duplicates regardless of capitalization
        key = normalize_key(word)

        if key not in seen:

            cleaned_words.append(title_keyword(word))
            seen.add(key)

    return "; ".join(cleaned_words)


original_rows = len(df)

df[keyword_col] = df[keyword_col].apply(clean_chemicals)

assert len(df) == original_rows

df.to_csv(
    output_file,
    index=False,
    encoding="utf-8"
)

# Count chemical frequencies after synonym replacement and deduplication
word_count = (
    df[keyword_col]
    .str.split(";")
    .explode()
    .str.strip()
)

word_count = word_count[
    word_count.notna() & (word_count != "")
]

word_count = (
    word_count.value_counts()
    .rename_axis("keyword")
    .reset_index(name="count")
)

word_count.to_csv(
    desktop / "word_count_final.csv",
    index=False,
    encoding="utf-8"
)

print("Unique chemicals:", len(word_count))
print("Total chemical frequency:", word_count["count"].sum())