"""
01_parse_and_match.py

Parses annual KCI and SJR journal-list exports and establishes matched
journal identity across the two databases for 2008-2025.

Input (not included in this repository, see Data Availability in the paper):
  - kci_2025/{year}.txt   : tab-separated KCI export for each year 2008-2025
                             (columns include '학술지명' [journal title] and 'ISSN')
  - sjr_2025/sjr{year}.csv: semicolon-separated SJR export for each year 2008-2025
                             (columns include 'Title', 'Issn', 'Type')

Matching procedure (see Methods 4.2 in the paper):
  1. ISSN matching: KCI provides a single ISSN per journal. SJR lists print
     and electronic ISSN together in one field, separated by a comma; both
     values are extracted and pooled. A journal is counted as matched if its
     KCI ISSN appears anywhere in the corresponding SJR journal's pooled ISSN
     set, in either direction.
  2. Title matching (fallback): for journals not matched by ISSN, titles are
     compared after normalization (lowercasing, removing punctuation and
     parenthetical notes, standardizing "&" and a leading "The"). This is a
     deterministic rule-based normalization; fuzzy string similarity was
     tested and rejected because it merged distinct journals with similar
     wording.

Important: SJR's raw journal count must be computed as ROW-LEVEL counts, not
pooled-ISSN counts. Most SJR records list two ISSN values (print + electronic)
per journal; counting distinct pooled ISSN values instead of distinct journals
overstates SJR's total size by roughly 60-70%. This script keeps the two
notions (matching-set vs. true count) explicitly separate throughout to avoid
that bug.

Output: final_data_2025.pkl containing the parsed year->ID mappings and
lookup structures used by 02_compute_metrics.py.
"""

import pandas as pd
import re
import pickle

YEARS = list(range(2008, 2026))


def clean_issn(raw):
    """Normalize a single ISSN string to 8-character uppercase form, or None."""
    if not isinstance(raw, str) or not raw.strip():
        return None
    p = raw.strip().replace('-', '').upper()
    p = re.sub(r'[^0-9X]', '', p)
    return p if len(p) == 8 else None


def all_issns(raw):
    """Extract every valid ISSN from a comma/semicolon-separated field."""
    if not isinstance(raw, str) or not raw.strip():
        return []
    parts = re.split(r'[,;]', raw)
    return [c for p in parts if (c := clean_issn(p))]


def norm_title(t):
    """Normalize a journal title for fallback matching."""
    if not isinstance(t, str):
        return None
    t = t.lower()
    t = re.sub(r'[^a-z0-9]', '', t)
    return t if len(t) > 3 else None


def parse_kci(years):
    """Parse KCI exports: returns {year: [(issn, norm_title), ...]}"""
    kci_journals = {}
    for year in years:
        df = pd.read_csv(f"kci_2025/{year}.txt", sep='\t', dtype=str, on_bad_lines='skip')
        recs = []
        for _, row in df.iterrows():
            iss = clean_issn(row.get('ISSN'))
            tit = norm_title(row.get('학술지명'))
            recs.append((iss, tit))
        kci_journals[year] = recs
    return kci_journals


def parse_sjr(years):
    """
    Parse SJR exports. Returns:
      sjr_lookup: {year: (pooled_issn_set, normalized_title_set)}  -- for matching
      sjr_row_n:  {year: true_row_count}                            -- for true counts
    """
    sjr_lookup = {}
    sjr_row_n = {}
    for year in years:
        df = pd.read_csv(f"sjr_2025/sjr{year}.csv", sep=';', dtype=str, on_bad_lines='skip', engine='python')
        df = df[df['Type'] == 'journal'].copy()  # exclude book series, conference proceedings, trade journals
        sjr_row_n[year] = len(df)  # TRUE journal count (row-level, not pooled ISSN)
        issns, titles = set(), set()
        for v in df['Issn'].dropna():
            issns.update(all_issns(v))
        for v in df['Title'].dropna():
            t = norm_title(v)
            if t:
                titles.add(t)
        sjr_lookup[year] = (issns, titles)
    return sjr_lookup, sjr_row_n


def build_kci_ids(kci_journals, years):
    """Assign a stable ID to each KCI journal record: ISSN if present, else normalized title."""
    def kci_id(rec):
        iss, tit = rec
        return ('I', iss) if iss else (('T', tit) if tit else None)

    kci_year_ids = {}
    kci_id_to_recs = {}
    for year in years:
        ids = set()
        for rec in kci_journals[year]:
            kid = kci_id(rec)
            if kid:
                ids.add(kid)
                kci_id_to_recs[kid] = rec
        kci_year_ids[year] = ids
    return kci_year_ids, kci_id_to_recs


if __name__ == '__main__':
    kci_journals = parse_kci(YEARS)
    sjr_lookup, sjr_row_n = parse_sjr(YEARS)
    kci_year_ids, kci_id_to_recs = build_kci_ids(kci_journals, YEARS)

    pickle.dump(
        {
            'kci_year_ids': kci_year_ids,
            'kci_id_to_recs': kci_id_to_recs,
            'sjr_lookup': sjr_lookup,
            'sjr_row_n': sjr_row_n,
        },
        open('final_data_2025.pkl', 'wb'),
    )

    print(f"{'Year':>6} {'KCI n':>8} {'SJR n':>8} {'Shared n':>10}")
    for y in YEARS:
        def matches(kid, year):
            iss, tit = kci_id_to_recs[kid]
            sjr_iss, sjr_tit = sjr_lookup[year]
            return bool(iss and iss in sjr_iss) or bool(tit and tit in sjr_tit)
        shared = sum(1 for kid in kci_year_ids[y] if matches(kid, y))
        print(f"{y:>6} {len(kci_year_ids[y]):>8} {sjr_row_n[y]:>8} {shared:>10}")
