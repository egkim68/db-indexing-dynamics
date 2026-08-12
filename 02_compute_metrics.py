"""
02_compute_metrics.py

Computes all bibliometric metrics reported in the paper (Section 3) from the
matched journal identities produced by 01_parse_and_match.py.

Requires: final_data_2025.pkl (output of 01_parse_and_match.py)

Produces the following CSVs, all indexed by year:
  final_jsi_2025.csv            JSI (same-year), raw KCI/SJR/shared counts
  final_wjs_both_2025.csv       WJS(t, t+1) for KCI and SJR
  final_cross_jsi_2025.csv      JSI(kci_year, sjr_year) for every year pair -> DDYG
  final_ddicr_2025.csv          DDICR, KCI-only journals gaining SJR indexing (1-year)
  final_ddicr_reverse_2025.csv  DDICR, SJR-only journals gaining KCI indexing (1-year)
  final_del_kci_2025.csv        KCI delisting rate
  final_del_sjr_2025.csv        SJR delisting rate
  final_del_shared_2025.csv     Co-indexed (shared) set delisting rate
  final_ddli_{2,3,5}_2025.csv   Dual-Database Longevity Index at 2/3/5-year windows
  final_pairwise_kci_2025.csv   Pairwise Jaccard similarity, every KCI year pair
  final_pairwise_sjr_2025.csv   Pairwise Jaccard similarity, every SJR year pair
  final_pairwise_shared_2025.csv Pairwise Jaccard similarity, co-indexed set year pairs

See Section 3 (Mathematical Formulation of Metrics) in the paper for full
definitions of JSI, WJS, DDYG, DDICR, delisting rate, and DDLI.
"""

import pickle
import csv
import numpy as np
import pandas as pd

YEARS = list(range(2008, 2026))


def load_data(path='final_data_2025.pkl'):
    return pickle.load(open(path, 'rb'))


def matches(kid, year, kci_id_to_recs, sjr_lookup):
    iss, tit = kci_id_to_recs[kid]
    sjr_iss, sjr_tit = sjr_lookup[year]
    return bool(iss and iss in sjr_iss) or bool(tit and tit in sjr_tit)


def jaccard(a, b):
    if not a and not b:
        return np.nan
    return len(a & b) / len(a | b)


def compute_jsi_same_year(kci_year_ids, kci_id_to_recs, sjr_lookup, sjr_row_n):
    """Same-year JSI(t) = |KCI(t) ∩ SJR(t)| / |KCI(t) ∪ SJR(t)|"""
    rows = []
    for y in YEARS:
        kci_ids = kci_year_ids[y]
        kci_n = len(kci_ids)
        sjr_n = sjr_row_n[y]
        shared = sum(1 for kid in kci_ids if matches(kid, y, kci_id_to_recs, sjr_lookup))
        union = kci_n + sjr_n - shared
        jsi = shared / union if union else np.nan
        rows.append((y, kci_n, sjr_n, shared, jsi))
    return pd.DataFrame(rows, columns=['year', 'kci_n', 'sjr_n', 'shared_n', 'jsi'])


def compute_wjs_lag1(kci_year_ids, sjr_lookup):
    """WJS(t, t+1) for each database, the consecutive-year retention rate."""
    rows = []
    for y in YEARS[:-1]:
        wjs_kci = jaccard(kci_year_ids[y], kci_year_ids[y + 1])
        wjs_sjr = jaccard(sjr_lookup[y][0], sjr_lookup[y + 1][0])
        rows.append((y, wjs_kci, wjs_sjr))
    return pd.DataFrame(rows, columns=['year', 'wjs_kci', 'wjs_sjr'])


def compute_cross_jsi(kci_year_ids, kci_id_to_recs, sjr_lookup, sjr_row_n):
    """JSI(kci_year, sjr_year) for every pair -- the basis for DDYG (Figure 5b)."""
    rows = []
    for t1 in YEARS:
        kci_ids = kci_year_ids[t1]
        kci_n = len(kci_ids)
        for t2 in YEARS:
            shared = sum(1 for kid in kci_ids if matches(kid, t2, kci_id_to_recs, sjr_lookup))
            union = kci_n + sjr_row_n[t2] - shared
            jsi = shared / union if union else np.nan
            rows.append((t1, t2, jsi))
    return pd.DataFrame(rows, columns=['kci_year', 'sjr_year', 'jsi'])


def compute_ddicr(kci_year_ids, kci_id_to_recs, sjr_lookup):
    """DDICR(KCI->SJR, 1-year): rate at which KCI-only journals gain SJR indexing within a year."""
    rows = []
    for y in YEARS:
        if y + 1 not in YEARS:
            continue
        base = [kid for kid in kci_year_ids[y] if not matches(kid, y, kci_id_to_recs, sjr_lookup)]
        if not base:
            rows.append((y, np.nan))
            continue
        gained = sum(1 for kid in base
                     if kid in kci_year_ids.get(y + 1, set()) and matches(kid, y + 1, kci_id_to_recs, sjr_lookup))
        rows.append((y, gained / len(base)))
    return pd.DataFrame(rows, columns=['year', 'ddicr_kci_to_sjr'])


def compute_ddicr_reverse(kci_year_ids, kci_id_to_recs, sjr_lookup):
    """DDICR(SJR->KCI, 1-year): rate at which SJR-only journals gain KCI indexing within a year."""
    kci_issn_by_year = {}
    for y in YEARS:
        s = set()
        for kid in kci_year_ids[y]:
            iss, tit = kci_id_to_recs[kid]
            if iss:
                s.add(iss)
        kci_issn_by_year[y] = s

    rows = []
    for y in YEARS[:-1]:
        sjr_issns, _ = sjr_lookup[y]
        sjr_only = sjr_issns - kci_issn_by_year[y]
        if not sjr_only:
            rows.append((y, np.nan))
            continue
        kci_issns_next = kci_issn_by_year[y + 1]
        gained = sum(1 for iss in sjr_only if iss in kci_issns_next)
        rows.append((y, gained / len(sjr_only)))
    return pd.DataFrame(rows, columns=['year', 'ddicr_sjr_to_kci'])


def compute_delisting(year_sets):
    """Delisting(t) = |X(t-1) \\ X(t)| / |X(t-1)|, generic for any set of year->set."""
    rows = []
    for y in YEARS[1:]:
        prev, cur = year_sets.get(y - 1), year_sets.get(y)
        if prev is None or cur is None or not prev:
            rows.append((y, np.nan))
            continue
        removed = prev - cur
        rows.append((y, len(removed) / len(prev)))
    return pd.DataFrame(rows, columns=['year', 'delisting_rate'])


def compute_ddli(n, kci_year_ids, kci_id_to_recs, sjr_lookup):
    """DDLI(n, t): proportion of co-indexed journals at t that remain co-indexed at t+n."""
    rows = []
    for y in YEARS:
        if y + n not in YEARS:
            continue
        base = [kid for kid in kci_year_ids[y] if matches(kid, y, kci_id_to_recs, sjr_lookup)]
        if not base:
            rows.append((y, np.nan))
            continue
        persisted = sum(1 for kid in base
                         if kid in kci_year_ids.get(y + n, set()) and matches(kid, y + n, kci_id_to_recs, sjr_lookup))
        rows.append((y, persisted / len(base)))
    return pd.DataFrame(rows, columns=['year', f'ddli_{n}'])


def compute_pairwise(year_sets, label):
    """Pairwise Jaccard similarity for every pair of years, for a given set of yearly ID sets."""
    rows = []
    for y1 in YEARS:
        for y2 in YEARS:
            rows.append((y1, y2, jaccard(year_sets[y1], year_sets[y2])))
    return pd.DataFrame(rows, columns=['year1', 'year2', 'jaccard'])


if __name__ == '__main__':
    d = load_data()
    kci_year_ids = d['kci_year_ids']
    kci_id_to_recs = d['kci_id_to_recs']
    sjr_lookup = d['sjr_lookup']
    sjr_row_n = d['sjr_row_n']

    compute_jsi_same_year(kci_year_ids, kci_id_to_recs, sjr_lookup, sjr_row_n).to_csv('final_jsi_2025.csv', index=False)
    compute_wjs_lag1(kci_year_ids, sjr_lookup).to_csv('final_wjs_both_2025.csv', index=False)
    compute_cross_jsi(kci_year_ids, kci_id_to_recs, sjr_lookup, sjr_row_n).to_csv('final_cross_jsi_2025.csv', index=False)
    compute_ddicr(kci_year_ids, kci_id_to_recs, sjr_lookup).to_csv('final_ddicr_2025.csv', index=False)
    compute_ddicr_reverse(kci_year_ids, kci_id_to_recs, sjr_lookup).to_csv('final_ddicr_reverse_2025.csv', index=False)

    sjr_issn_sets = {y: sjr_lookup[y][0] for y in YEARS}
    compute_delisting(kci_year_ids).rename(columns={'delisting_rate': 'del_kci'}).to_csv('final_del_kci_2025.csv', index=False)
    compute_delisting(sjr_issn_sets).rename(columns={'delisting_rate': 'del_sjr'}).to_csv('final_del_sjr_2025.csv', index=False)

    shared_sets = {y: {kid for kid in kci_year_ids[y] if matches(kid, y, kci_id_to_recs, sjr_lookup)} for y in YEARS}
    compute_delisting(shared_sets).rename(columns={'delisting_rate': 'del_shared'}).to_csv('final_del_shared_2025.csv', index=False)

    for n in [2, 3, 5]:
        compute_ddli(n, kci_year_ids, kci_id_to_recs, sjr_lookup).to_csv(f'final_ddli_{n}_2025.csv', index=False)

    compute_pairwise(kci_year_ids, 'kci').to_csv('final_pairwise_kci_2025.csv', index=False)
    compute_pairwise(sjr_issn_sets, 'sjr').to_csv('final_pairwise_sjr_2025.csv', index=False)
    compute_pairwise(shared_sets, 'shared').to_csv('final_pairwise_shared_2025.csv', index=False)

    print("All metric CSVs written.")
