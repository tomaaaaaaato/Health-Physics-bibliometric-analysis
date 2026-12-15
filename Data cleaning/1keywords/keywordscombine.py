import pandas as pd
import re
import html
import argparse
from collections import Counter
from pathlib import Path

# Map element symbols to their full English names.
elements = {
    "h": "Hydrogen", "he": "Helium", "li": "Lithium",
    "be": "Beryllium", "b": "Boron", "c": "Carbon",
    "n": "Nitrogen", "o": "Oxygen", "f": "Fluorine", "ne": "Neon",
    "na": "Sodium", "mg": "Magnesium", "al": "Aluminum",
    "si": "Silicon", "p": "Phosphorus", "s": "Sulfur", "cl": "Chlorine",
    "ar": "Argon", "k": "Potassium", "ca": "Calcium", "sc": "Scandium",
    "ti": "Titanium", "v": "Vanadium", "cr": "Chromium", "mn": "Manganese",
    "fe": "Iron", "co": "Cobalt", "ni": "Nickel", "cu": "Copper",
    "zn": "Zinc", "ga": "Gallium", "ge": "Germanium", "as": "Arsenic",
    "se": "Selenium", "br": "Bromine", "kr": "Krypton", "rb": "Rubidium",
    "sr": "Strontium", "y": "Yttrium", "zr": "Zirconium", "nb": "Niobium",
    "mo": "Molybdenum", "tc": "Technetium", "ru": "Ruthenium", "rh": "Rhodium",
    "pd": "Palladium", "ag": "Silver", "cd": "Cadmium", "in": "Indium",
    "sn": "Tin", "sb": "Antimony", "te": "Tellurium", "i": "Iodine",
    "xe": "Xenon", "cs": "Cesium", "ba": "Barium", "la": "Lanthanum",
    "ce": "Cerium", "pr": "Praseodymium", "nd": "Neodymium", "pm": "Promethium",
    "sm": "Samarium", "eu": "Europium", "gd": "Gadolinium", "tb": "Terbium",
    "dy": "Dysprosium", "ho": "Holmium", "er": "Erbium", "tm": "Thulium",
    "yb": "Ytterbium", "lu": "Lutetium", "hf": "Hafnium", "ta": "Tantalum",
    "w": "Tungsten", "re": "Rhenium", "os": "Osmium", "ir": "Iridium",
    "pt": "Platinum", "au": "Gold", "hg": "Mercury", "tl": "Thallium",
    "pb": "Lead", "bi": "Bismuth", "po": "Polonium", "at": "Astatine",
    "rn": "Radon", "fr": "Francium", "ra": "Radium", "ac": "Actinium",
    "th": "Thorium", "pa": "Protactinium", "u": "Uranium", "np": "Neptunium",
    "pu": "Plutonium", "am": "Americium", "cm": "Curium", "bk": "Berkelium",
    "cf": "Californium", "es": "Einsteinium", "fm": "Fermium", "md": "Mendelevium",
    "no": "Nobelium", "lr": "Lawrencium", "rf": "Rutherfordium", "db": "Dubnium",
    "sg": "Seaborgium", "bh": "Bohrium", "hs": "Hassium", "mt": "Meitnerium",
    "ds": "Darmstadtium", "rg": "Roentgenium", "cn": "Copernicium",
    "nh": "Nihonium", "fl": "Flerovium", "mc": "Moscovium", "lv": "Livermorium",
    "ts": "Tennessine", "og": "Oganesson"
}

element_map = elements.copy()
element_map.update({name.lower(): name for name in elements.values()})
element_map.update({"caesium": "Cesium", "aluminium": "Aluminum", "sulphur": "Sulfur"})

element_pattern = "|".join(re.escape(e) for e in sorted(element_map, key=len, reverse=True))
full_name_pattern = "|".join(re.escape(e) for e in sorted(set(n.lower() for n in elements.values()) | {"caesium", "aluminium", "sulphur"}, key=len, reverse=True))
mass = r"(\d{1,3}(?:m\d*)?)"


def clean_isotope(x):
    if pd.isna(x):
        return x

    x = html.unescape(str(x))
    x = re.sub(r"<sup\b[^>]*>", "<sup>", x, flags=re.I)
    x = re.sub(r"</sup\s*>", "</sup>", x, flags=re.I)

    # Correct known typographical errors.
    x = re.sub(r"<sup>\s*222\s*</sup>\s*Rni\s+ndoor\b", "Radon-222 indoor", x, flags=re.I)
    x = re.sub(r"<sup>\s*I37\s*</sup>(?=\s*Cs\b)", "<sup>137</sup>", x, flags=re.I)

    def mass_first(m):
        return f"{element_map[m.group(2).lower()]}-{m.group(1).lower()}"

    def element_first(m):
        return f"{element_map[m.group(1).lower()]}-{m.group(2).lower()}"

    # Normalize different superscript isotope notations.
    x = re.sub(rf"<sup>\s*{mass}\s*</sup>\s*({element_pattern})\b", mass_first, x, flags=re.I)
    x = re.sub(rf"\b({element_pattern})\s*<sup>\s*{mass}\s*</sup>", element_first, x, flags=re.I)
    x = re.sub(rf"\b{mass}\s*<sup>\s*({element_pattern})\s*</sup>", mass_first, x, flags=re.I)
    x = re.sub(rf"<sup>\s*{mass}\s*({element_pattern})\s*</sup>", mass_first, x, flags=re.I)
    x = re.sub(rf"<sup>\s*({element_pattern})\s*{mass}\s*</sup>", element_first, x, flags=re.I)

    # Normalize full element names followed by isotope mass numbers.
    x = re.sub(rf"\b({full_name_pattern})[\s\-–—‑]+{mass}\b", element_first, x, flags=re.I)
    return re.sub(r"\s+", " ", x).strip()


def split_keywords(value):
    return [w.strip() for w in str(value).split(";") if w.strip()]


def normalize_word(word):
    # Remove slash qualifiers after isotope conversion, preserving HTML closing tags.
    word = clean_isotope(word)
    return re.sub(r'(?<!<)/.*$', '', word).strip()


def title_keyword(word):
    # Capitalize each word while preserving mass-number suffixes such as 99m.
    return re.sub(r"(?<![\w])[^\W\d_]+", lambda m: m.group().capitalize(), word.lower())


def key(word):
    return word.casefold()


def load_rules(synonym_file, delete_file):
    syn = pd.read_csv(synonym_file, dtype=str, keep_default_na=False, encoding='utf-8-sig')
    deletion = pd.read_csv(delete_file, dtype=str, keep_default_na=False, encoding='utf-8-sig')
    delete = {key(normalize_word(w)) for w in deletion['keyword'] if normalize_word(w)}
    syn_map = {}
    conflicts = set()
    # Normalize dictionary entries using the same rules as input keywords.
    for _, row in syn.iterrows():
        standard = normalize_word(row['standard_keyword'])
        if not standard:
            continue
        for alias in [standard] + split_keywords(row['synonyms']):
            alias = key(normalize_word(alias))
            if not alias:
                continue
            if alias in syn_map and key(syn_map[alias]) != key(standard):
                conflicts.add(alias)
            syn_map.setdefault(alias, standard)
    if conflicts:
        print('Conflicting aliases (first mapping retained):', sorted(conflicts))
    return syn_map, delete


def clean_source(value):
    return '; '.join(w for w in map(normalize_word, split_keywords(value)) if w)


def clean_merged(values, syn_map, delete):
    # Delete unwanted terms before and after synonym replacement.
    unique = {}
    for value in values:
        for word in split_keywords(value):
            word = normalize_word(word)
            if not word or key(word) in delete:
                continue
            word = syn_map.get(key(word), word)
            if key(word) not in delete:
                unique.setdefault(key(word), word)
    return list(unique.values())


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--input', type=Path, default=Path(r'C:/Users/FR/Desktop/1_exlusion criteria.csv'))
    parser.add_argument('--synonyms', type=Path)
    parser.add_argument('--delete', type=Path)
    args = parser.parse_args()
    folder = args.input.parent
    syn_map, delete = load_rules(args.synonyms or folder / 'synonyms.csv', args.delete or folder / 'delete_keywords.csv')
    df = pd.read_csv(args.input, dtype=str, keep_default_na=False, skip_blank_lines=False, encoding='utf-8-sig')
    df.columns = df.columns.str.strip()
    rows = len(df)
    if {'Author Keywords', 'Index Keywords'}.issubset(df.columns):
        columns = ['Author Keywords', 'Index Keywords']
    else:
        columns = [c for c in df.columns if c.casefold() == 'keywords']
        if len(columns) != 1:
            raise ValueError('Expected Author Keywords and Index Keywords, or a single Keywords column.')
    # Clean source columns and merge terms within each article.
    for col in columns:
        df[col] = df[col].map(clean_source)
    articles = [clean_merged(values, syn_map, delete) for values in df[columns].itertuples(index=False, name=None)]
    # Standardize capitalization across articles and count each term once per article.
    display = {}
    counts = Counter()
    for words in articles:
        for word in words:
            k = key(word)
            display.setdefault(k, title_keyword(word))
            counts[k] += 1
    for col in columns:
        df[col] = df[col].map(lambda value: '; '.join(title_keyword(w) for w in split_keywords(value)))
    if len(columns) == 1 and columns[0] != 'Keywords':
        df = df.rename(columns={columns[0]: 'Keywords'})
    df['Keywords'] = ['; '.join(display[key(w)] for w in words) for words in articles]
    freq = pd.DataFrame([(display[k], n) for k, n in sorted(counts.items(), key=lambda item: (-item[1], item[0]))], columns=['keyword', 'count'])
    assert len(df) == rows
    assert not (set(counts) & delete)
    # Enforce title case after all synonym replacement and deduplication.
    for col in ['Author Keywords', 'Index Keywords', 'Keywords']:
        if col in df.columns:
            df[col] = df[col].map(lambda value: '; '.join(title_keyword(w) for w in split_keywords(value)))
    freq['keyword'] = freq['keyword'].map(title_keyword)
    df.to_csv(folder / '2_keywordscleaned.csv', index=False, encoding='utf-8')
    freq.to_csv(folder / 'word_count_final.csv', index=False, encoding='utf-8')
    print('Rows:', rows, '| Unique keywords:', len(counts), '| Total keyword occurrences:', sum(counts.values()))


if __name__ == '__main__':
    main()
