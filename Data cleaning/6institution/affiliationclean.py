import re
from pathlib import Path
from collections import Counter, defaultdict
import pandas as pd

desktop = Path(r'C:/Users/FR/Desktop')
input_file = desktop / '6_fundercleaned.csv'
output_file = desktop / '7_affiliationcleaned.csv'
comparison_file = desktop / 'affliationmatch.csv'
count_file = desktop / 'affliation_count_final.csv'
synonym_file = desktop / 'affiliation_synonyms.csv'
delete_file = desktop / 'delete_affiliations.csv'

INCLUDE = re.compile(r'University|Univ\.|Institute|Laborator(?:y|ies)|Lab\.|Commission|Company|Corporation|Hospital|Center|Centre|Bureau|Administration|Department of Energy|Agency|School|College of|Plant', re.I)
EXCLUDE = re.compile(r'^Department of(?!\s+Energy\b)| Department$|^Division of| Division$|^School of|^Graduate School of|^Postgraduate School of|^Vocational School of|^[0-9]+\s', re.I)
# Only explicitly recognized internal-unit suffixes may be stripped from a mapped name.
UNIT_SUFFIX = re.compile(r'\s+(?:School of|Department of|Division of|Faculty of|College of|Graduate School of)\s+.+$', re.I)

def normalize(value):
    value = re.sub(r'[‐‑‒–—−]', '-', str(value))
    value = ' '.join(value.split())
    value = re.sub(r'\s*,\s*', ', ', value)
    return re.sub(r'\s*-\s*', '-', value).strip()

def key(value):
    return normalize(value).casefold()

def read_csv(path):
    return pd.read_csv(path, dtype=str, keep_default_na=False,
                       skip_blank_lines=False, encoding='utf-8-sig')

def load_rules(syn_path, del_path):
    synonyms = read_csv(syn_path)
    deletions = read_csv(del_path)
    mapping = {}
    standards = {}
    # Detect conflicting mappings, including aliases that are also standard names.
    for _, row in synonyms.iterrows():
        standard = normalize(row['standard_affiliation'])
        if not standard:
            continue
        standard = standards.setdefault(key(standard), standard)
        for alias in [standard] + row['synonyms'].split(';'):
            k = key(alias)
            if not k:
                continue
            if k in mapping and key(mapping[k]) != key(standard):
                raise ValueError(f'Conflicting synonym: {alias}: {mapping[k]} / {standard}')
            mapping[k] = standard
    deleted = {key(v) for v in deletions['affiliation'] if key(v)}
    max_parts = max([k.count(',') + 1 for k in mapping.keys() | deleted] or [1])
    return mapping, standards, deleted, max_parts

def extract(value, mapping, deleted, max_parts):
    result = []
    for segment in str(value).split(';'):
        parts = [normalize(v) for v in segment.split(',')]
        i = 0
        while i < len(parts):
            if not parts[i]:
                i += 1
                continue
            # Longest exact match first protects names containing commas.
            matched = False
            for n in range(min(max_parts, len(parts)-i), 0, -1):
                candidate = ', '.join(parts[i:i+n])
                k = key(candidate)
                if k not in mapping and k not in deleted:
                    base = UNIT_SUFFIX.sub('', candidate)
                    if base != candidate and key(base) in mapping:
                        k = key(base)
                if k in deleted or k in mapping:
                    if k not in deleted:
                        standard = mapping[k]
                        if key(standard) not in deleted:
                            result.append(standard)
                    i += n
                    matched = True
                    break
            if matched:
                continue
            candidate = parts[i]
            if INCLUDE.search(candidate) and not EXCLUDE.search(candidate):
                result.append(candidate)
            i += 1
    return result

def main():
    mapping, standards, deleted, max_parts = load_rules(synonym_file, delete_file)
    df = read_csv(input_file)
    original = df['Affiliations'].copy()
    extracted = original.map(lambda v: extract(v, mapping, deleted, max_parts))
    # Prefer the standard spelling; otherwise use the most frequent observed spelling.
    spellings = defaultdict(Counter)
    for names in extracted:
        for name in names:
            spellings[key(name)][name] += 1
    preferred = {k: sorted(c, key=lambda x: (-c[x], x))[0] for k, c in spellings.items()}
    preferred.update(standards)
    df['Affiliations'] = extracted.map(lambda names: '; '.join(sorted({preferred[key(n)] for n in names}, key=str.casefold)))

    comparison = df[[c for c in ['EID', 'Year', 'Title'] if c in df.columns]].copy()
    comparison.insert(0, 'row_number', range(1, len(df)+1))
    comparison['Affiliations_original'] = original
    comparison['Affiliations_cleaned'] = df['Affiliations']
    comparison['is_modified'] = (original != df['Affiliations']).astype(int)

    # Full counting: one institution per publication, even for repeated EIDs.
    counts = Counter()
    seen = set()
    for i, value in df['Affiliations'].items():
        eid = df.at[i, 'EID'].strip() if 'EID' in df.columns else ''
        paper = ('EID', eid) if eid else ('row', i)
        for name in value.split('; '):
            if name and (paper, key(name)) not in seen:
                seen.add((paper, key(name)))
                counts[name] += 1
    frequency = pd.DataFrame(sorted(counts.items(), key=lambda x: (-x[1], x[0].casefold())), columns=['Institution', 'count'])
    df.to_csv(output_file, index=False, encoding='utf-8')
    comparison.to_csv(comparison_file, index=False, encoding='utf-8')
    frequency.to_csv(count_file, index=False, encoding='utf-8')
    print('Total rows:', len(df))
    print('Modified affiliation rows:', comparison['is_modified'].sum())
    print('Nonempty affiliations with no extracted institution:', ((original.str.strip() != '') & (df['Affiliations'] == '')).sum())
    print('Unique institutions:', len(frequency))
    print('Total institution-publication counts:', sum(counts.values()))

if __name__ == '__main__':
    main()
