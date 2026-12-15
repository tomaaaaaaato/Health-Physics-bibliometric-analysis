import pandas as pd
import re
from pathlib import Path

input_file = Path(r"C:/Users/FR/Desktop/4_authorcleaned1.csv")
output_file = input_file.parent / "4_authorcleaned.csv"

df = pd.read_csv(
    input_file,
    dtype=str,
    keep_default_na=False,
    skip_blank_lines=False,
    encoding="utf-8-sig"
)

df.columns = df.columns.str.strip()


# Convert a single author name to first-name-first format
def convert_author_name(author):

    author = author.strip()

    if not author:
        return ""

    # Extract and preserve the Scopus Author ID
    author_id = ""

    match = re.search(r"\s*\(\d+\)\s*$", author)

    if match:
        author_id = match.group().strip()
        author = author[:match.start()].strip()

    # Convert "Last Name, First Name" to "First Name Last Name"
    if "," in author:

        last_name, first_name = author.split(",", 1)

        last_name = last_name.strip()
        first_name = first_name.strip()

        author = f"{first_name} {last_name}"

    # Normalize whitespace
    author = re.sub(r"\s+", " ", author).strip()

    # Restore the Scopus Author ID
    if author_id:
        author = f"{author} {author_id}"

    return author


# Convert all authors within each article
def convert_authors(value):

    if pd.isna(value) or not str(value).strip():
        return ""

    authors = str(value).split(";")

    converted_authors = [
        convert_author_name(author)
        for author in authors
        if author.strip()
    ]

    return "; ".join(converted_authors)


# Apply the conversion to both author columns
columns = ["Authors", "Author_full_names"]

for col in columns:

    if col not in df.columns:
        raise ValueError(f"Missing column: {col}")

    df[col] = df[col].apply(convert_authors)


df.to_csv(
    output_file,
    index=False,
    encoding="utf-8"
)
