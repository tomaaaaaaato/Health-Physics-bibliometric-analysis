import pandas as pd
import re
import unicodedata

file_path = r"C:\Users\FR\Desktop\author.csv"

# 用 dtype=str 防止 EID 或 Author_ID 被自动转成数字格式
df = pd.read_csv(file_path, encoding="utf-8-sig", dtype=str)

# 去掉列名前后空格
df.columns = df.columns.str.strip()

print("Columns:", df.columns.tolist())

eid_col = "EID"
author_full_col = "Author_full_names"

records = []

for _, row in df.iterrows():
    eid = row[eid_col]
    author_full_value = row[author_full_col]

    if pd.isna(author_full_value):
        continue

    # 按分号拆分每个作者
    authors = [a.strip() for a in str(author_full_value).split(";") if a.strip()]

    for author in authors:
        # 保留特殊字符，例如 ö, é, ß, ä
        author = unicodedata.normalize("NFC", author)

        # 匹配最后一组括号中的 Author_ID
        match = re.search(r"\(([^()]*)\)\s*$", author)

        if match:
            author_id = match.group(1).strip()
            author_name = author[:match.start()].strip()
        else:
            author_id = ""
            author_name = author.strip()

        records.append({
            "EID": eid,
            "author_name": author_name,
            "Author_ID": author_id
        })

# 生成拆分后的表格，不去重
df_author = pd.DataFrame(records)

# 统计每个 author_name 出现的次数
df_author["author_name_count"] = (
    df_author.groupby("author_name")["author_name"].transform("count")
)

# 统计每个 Author_ID 出现的次数
df_author["Author_ID_count"] = (
    df_author.groupby("Author_ID")["Author_ID"].transform("count")
)

# 保存一个最终文件
df_author.to_csv(
    r"C:\Users\FR\Desktop\authors_count.csv",
    index=False,
    encoding="utf-8-sig"
)
