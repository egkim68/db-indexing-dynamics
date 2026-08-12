# Dual-Database Journal Indexing: KCI and SJR (2008-2025)

Analysis pipeline for the paper *"Detecting Stability Periods in Dual-Database
Journal Indexing: A Pairwise Analysis Framework, with an Application to KCI and SJR."*

## Structure

```
scripts/
  01_parse_and_match.py     KCI/SJR journal matching (ISSN + title fallback)
  02_compute_metrics.py     JSI, WJS, DDYG, DDICR, delisting, DDLI
  03_statistical_tests.R    All statistical tests in the Results section
  04_generate_figures.R     All 7 figures

data/       14 metric CSVs (year-level, no individual journal records)
figures/    7 final figures
```

## Usage

```
python 01_parse_and_match.py      # requires raw KCI/SJR exports (see below)
python 02_compute_metrics.py
Rscript 03_statistical_tests.R
Rscript 04_generate_figures.R
```

The CSVs in `data/` are already the output of steps 1-2, so steps 3-4 can be run
directly without re-parsing raw data.

## Data

- SJR: publicly available at https://www.scimagojr.com/journalrank.php
- KCI: obtained from https://www.kci.go.kr under its access terms; raw records
  are not redistributed here. The aggregate CSVs in `data/` contain no
  individual journal-level records.

## Requirements

Python 3.9+ (`pandas`, `numpy`) · R 4.x (`readr`, `dplyr`, `tidyr`, `ggplot2`, `gridExtra`)
