import pandas as pd
import re

file_path = r"C:\Users\FR\Desktop\yuan_updated.csv"
output_path = r"C:\Users\FR\Desktop\4_authorcleaned1.csv"

df = pd.read_csv(file_path, encoding="utf-8-sig", dtype=str)

# Remove leading and trailing spaces from column names
df.columns = df.columns.str.strip()

print(df.columns.tolist())

def extract_author_names(value):
    if pd.isna(value):
        return ""

    value = str(value).strip()

    # delete Scopus Author ID
    value = re.sub(r"\s*\(\d+\)(?=\s*;|$)", "", value)
    value = re.sub(r"\s*;\s*", "; ", value)

    return value.strip()

# create new author column
df["Authors"] = df["Author_full_names"].apply(extract_author_names)

df.to_csv(output_path, index=False, encoding="utf-8-sig")
