# From Cabinet to Top Office

Ministerial Portfolios and Leadership Accession across Political Regimes

Melvin Ongaro, University of Geneva. Research paper, November 2026.

## About

Which ministerial portfolios are most likely to lead to national leadership, and does regime type change the answer? The paper follows 33,768 ministers who entered cabinet between 1966 and 2010 in 171 countries and estimates the chance that each of them becomes a national leader within 15 years. It uses WhoGov version 4.0, compares Finance, Defence, Foreign Affairs and Interior with all other medium-prestige portfolios, and reports regime differences both in percentage points and in risk ratios.

Holders of the four high-prestige portfolios reach the top more often than holders of other medium-prestige portfolios, in autocracies and in democracies. Defence is the strongest pathway in autocracies on both scales and shows no detectable advantage in democracies. Finance and Foreign Affairs have larger advantages in democracies in percentage points, but not in risk ratios. All results are associations and do not identify causal effects.

## Repository contents

```
.
├── README.md
├── LICENSE
├── CITATION.cff
├── code/
│   └── whogov_portfolio_analysis.R   all data preparation, models, robustness checks, tables and figures
├── data/
│   └── README.md                     where to get WhoGov and what to name the files
├── output/
│   ├── figures/                      Figure_1 to Figure_4, Figure_A1, Figure_A2 (PNG)
│   ├── tables/                       Table_1, Table_2, Table_A1 to Table_A4 (CSV)
│   ├── supporting/                   unrounded values, sample audits, robustness results, internal checks (CSV)
│   ├── output_index.csv              what each output file is and where the paper uses it
│   └── session_info.txt              R and package versions of the run that produced these files
└── paper/
    └── Ongaro_cabinet_top_office.pdf the paper
```

## Data

The WhoGov files are not included in this repository. WhoGov version 4.0 (Nyrup and Bramwell 2020) is available from the project page:

https://www.sv.uio.no/isv/english/research/projects/getgov/whogov-4.0/

Download the two files below and save them in `data/` under these names:

- `WhoGov_within_V4.0.xlsx` (individual level, one row per member-year, about 31 MB)
- `WhoGov_crosssectional_V4.0.xlsx` (country-year level, about 2 MB)

The script also accepts `WhoGov_within_V4_0.xlsx` and `WhoGov_crosssectional_V4_0.xlsx`. See `data/README.md` for details.

## Replication

1. Put the two WhoGov files in `data/`.
2. Install R. The files in `output/` were produced with R 4.5.3 on Windows 11 (see `output/session_info.txt`).
3. From the repository root, in a UTF-8 locale, run:

```
LANG=C.UTF-8 Rscript code/whogov_portfolio_analysis.R
```

The script takes a few minutes. It installs any missing packages (data.table, readxl, sandwich, ggplot2, patchwork, ragg, systemfonts), rebuilds every table and figure in `output/`, overwriting the files already there, and stops with an error if one of its internal checks (Section 14 of the script) fails. The random seed is fixed.

Two slow checks that the paper does not report, a simulation of the coefficients and a leave-one-country-out run, are switched off by default (`RUN_SIMCHECK` and `RUN_LOO` at the top of Section 0). Their files appear in `output/supporting/` only if you turn them on.

## Use of a language model

I used Claude (Anthropic) to help write the R code. I made the analytical decisions and I am responsible for the code, its outputs and the paper.

## Citation

Ongaro, Melvin (2026). *From Cabinet to Top Office: Ministerial Portfolios and Leadership Accession across Political Regimes*. Research paper, University of Geneva.

If you use the data, please also cite:

- Nyrup, Jacob, and Stuart Bramwell (2020). Who Governs? A New Global Dataset on Members of Cabinets. *American Political Science Review* 114(4): 1366-1374. https://doi.org/10.1017/S0003055420000490

## License

The code is released under the MIT License (see `LICENSE`). The paper, figures and tables are copyright 2026 Melvin Ongaro, all rights reserved. The WhoGov data belong to their authors and are subject to their terms.
