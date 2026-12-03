# Competing with skilled immigrants
Repository for the article ["Competing with skilled immigrants"](https://eig.org/competing-with-skilled-immigrants/) by Adam Ozimek and Jiaxin He, published on December 3, 2026. This is a review of George Borjas, [The Labor Market Impact of Temporary High-Skill Immigration Programs](https://www.nber.org/papers/w36014), NBER Working Paper 36014 (November 2026). For any questions, please contact research@eig.org.

## Run it

You need R (version 4.6.0 was used) and these packages:

```r
install.packages(c("here", "dplyr", "tidyr", "readr", "stringr", "fixest",
                   "ipumsr", "arrow", "jsonlite", "readxl", "fredr",
                   "ggplot2", "patchwork", "ragg", "png", "scales",
                   "systemfonts"))
```

Package versions used: here 1.0.2, dplyr 1.2.1, tidyr 1.3.2, readr 2.2.0, stringr 1.6.0,
fixest 0.14.1, ipumsr 0.10.0, arrow 25.0.0, jsonlite 2.0.0, readxl 1.5.0, fredr 2.1.0,
ggplot2 4.0.3, patchwork 1.3.2, ragg 1.5.2, png 0.1.9, scales 1.4.0, systemfonts 1.3.2.

**Before the first run, get the files too large for GitHub:**
1. From [Google Drive](https://drive.google.com/drive/folders/1oZ7oNWMSTQH28R9at2KMd28Cg_4m_-Sq?usp=drive_link), download:
   - `usa_00114.dat.zip` (the ACS extract) into `data/raw/ACS/`;
   - `acs_college_age21_50_v3.rds` and `acs_college_age21_50_v3.parquet` into `data/processed/`.
2. Unzip the 26 IPEDS files in place. The code reads the `.csv` files and stops, naming any that are missing:

   ```bash
   cd "data/raw/IPEDS/Full Files" && unzip -o '*.csv.zip' -x '__MACOSX/*'
   ```

With `acs_college_age21_50_v3` in place, script 01 does not rebuild it. It still reads `usa_00114.dat` to build the three smaller ACS caches if they are not in `data/processed/`.

Then, from this folder:

```bash
Rscript code/run_all.R
```

- **What it does:** runs the seven scripts in order, each in a fresh R session.
- **How long it takes:** about 18 minutes, 11 of them in script 06's bootstraps. If files in `data/processed/` are missing, script 01 rebuilds them from `data/raw/` first, which takes about 22 minutes in all because it reads the 10 GB ACS extract several times.
- **Running one script:** each script also runs on its own, for example `Rscript "code/03 Did Average Wages Fall.R"`, once script 01 has run, because script 01 builds the files the others read. Scripts 06 and 07 also need script 02 to have run.
- **Running some scripts:** set the others to `FALSE` at the top of `code/run_all.R`.

## The data

| Data | Source | Saved as |
|---|---|---|
| American Community Survey (ACS), 1-year samples 2009–2019 and 2021–2024, all persons | IPUMS USA (usa.ipums.org) | `data/raw/ACS/usa_00114.dat` (about 10 GB; on Google Drive, not in the repository) and `usa_00114.xml` |
| IPEDS Completions files, 2000–2025 (one per year, the revised `_rv_` file where one exists; 2025 is read but no estimate uses it) | NCES IPEDS Data Center, Complete Data Files | `data/raw/IPEDS/Full Files/` (26 files named `c2012_a_rv_data_stata.csv` and so on, listed in script 01; stored zipped as `.csv.zip`, unzip before running) |
| Crosswalk from CIP codes to ACS fields of degree | U.S. Census Bureau | `data/raw/CIP/crosswalk_handout.xlsx` |
| 2010 National Survey of College Graduates, public use | NSF NCSES | `data/raw/NSCG/pcg10/EPCG10.DAT` and `LAYOUTPCG10.TXT` |
| CPI-U (CPIAUCNS) and chained CPI-U (SUUR0000SA0), annual averages | FRED | `data/processed/cpi_u_annual_fred.csv`, `c_cpi_u_annual_fred.csv` |

**Codebooks kept with the data** (not read by the code): the IPEDS Completions dictionaries (`c2000_a.html` to `c2025_a.xlsx` in `Full Files/`, and two in `dictionaries/`), the NSCG 2010 codebook and README (`NSCG/pcg10/`), and the Census Bureau's ACS top-code tables (`ACS/acs_topcodes_2009.xls` to `_2024.xls`).

**ACS variables in the IPUMS extract:**

> YEAR, SERIAL, PERNUM, PERWT, STATEFIP, MET2023, SPLOC, RELATE, SEX, AGE, MARST, BPL, BPLD,
> CITIZEN, YRIMMIG, YRSUSA1, SCHOOL, EDUC, EDUCD, DEGFIELD, DEGFIELDD, EMPSTAT, CLASSWKR,
> CLASSWKRD, OCC2010, OCCSOC, IND1990, INDNAICS, WKSWORK2, UHRSWORK, WORKEDYR, INCWAGE, MIGRATE1,
> MIGPLAC1, MIGMET23, PWSTATE2, PWMET13, PWMET23, TRANWORK, QCITIZEN, QYRIMM, QDEGFIELD,
> QUHRSWOR, QWKSWORK2, QINCWAGE, CITIZEN_SP

**The CPI files.**
- Script 01 downloads them from FRED only if they are missing. That needs a free FRED API key saved in `~/.Renviron` as `FRED_API_KEY=your_key`.
- With the files in place, nothing is downloaded.

**What script 01 builds in `data/processed/` the first time:**
- `acs_college_age21_50_v3`: every college graduate aged 21–50, 6,009,396 people. Both copies are on Google Drive (too large for GitHub).
- Three smaller caches from the ACS extract.
- The IPEDS degree counts.
- The supply-shock panel the other scripts read, and the cell-year earnings effects (a checkpoint).

Each file is saved twice, as `.rds` (for R) and as `.parquet`.

---

## What each script does

| Script | Draft section | Output folder (`output/tables/`) |
|---|---|---|
| `01 Replicate Borjas.R` | The basic approach: Borjas's sample, cells, supply shock, instruments, and Table 4 (rows A1, A2, B1, B2, and Panel D, which adds nonprofit and university employers) | `01_replicate_borjas/` |
| `02 Empirical Problems.R` | Empirical Problems: who is in his sample, age-earnings profiles, the earnings cap, imputed earnings, the corrections table (main table, Appendix Tables 1 and 2) | `02_empirical_problems/` |
| `03 Did Average Wages Fall.R` | Did average wages actually fall?: wage trends by exposure group (Borjas's Figure 1B and with corrections; Appendix 1 charts) | `03_average_wages/` |
| `04 What Do High-Skilled Immigrants Do.R` | What do high-skilled immigrants do?: earnings in the most exposed cells, native employment growth (our preferred sample) | `04_high_skilled_immigrants/` |
| `05 Two-Step vs One-Stage Regression.R` | The basic approach: two-step vs one-step regression | `05_two_step_vs_one_stage/` |
| `06 Bootstrap Comparison.R` | Appendix 3: the 128-combination specification curves with Borjas's bootstrap and with one that re-estimates the full regression (four charts) | `06_bootstrap/`; charts in `output/figures/06_bootstrap/` |
| `07 Specification Curve.R` | Specification curves: Borjas's OLS coefficient for all 128 on/off combinations of seven corrections, 60 and 30 cells, and two charts | `07_specification_curve/`; charts in `output/figures/07_specification_curve/` |

**Inside each script:**
- Each script opens with a short description and a map of its sections.
- Every sample rule is explained in a comment where it is applied.
- Checks (`stopifnot`) stop the run if a sample size or a replicated value drifts. For example, script 01 checks Borjas's sample sizes and script 02 checks that column 1 of the corrections table equals script 01's Table 4.

### Key definitions

These follow Borjas unless marked.

**Wage sample:**
- Native-born citizens aged 21–50 with at least a bachelor's degree.
- Wage and salary workers at private for-profit employers.
- Earning $10,000–$590,000 a year in 2025 dollars (CPI-U).
- ACS 2012–2024; there is no 2020 1-year file.
- 1,981,006 people in 60 cells; 1,840,425 in the 30 bachelor's and master's cells.

**Extended wage sample (Borjas's Table 4, Panel D):** the wage sample, plus natives at private nonprofits and at colleges and universities, public ones included (1990 industry code 850). It has 2,538,216 people in 60 cells and 2,318,278 in 30 cells; the paper gives 2.54 and 2.32 million.

**Our preferred sample (marked: not Borjas's).** We use this for our own analysis, as opposed to replications of Borjas or corrections to his models:
- the computer/IT master's facts (script 02, section 5, step 4);
- everything in script 04: native growth, the growth facts, and the ten-most-exposed-cells table.

Its rules:
- Native-born citizens aged 21–50 with at least a bachelor's degree, working in the 50 states or DC (or with no place of work).
- Wage and salary workers at private for-profit employers.
- Employed in the survey week (EMPSTAT 1).
- Not enrolled in school.
- Earning at least $10,000 a year in 2025 dollars (CPI-U), with no upper earnings limit.
- Census-imputed earnings are kept.

The comparison groups ("all college graduates" and "all workers" at every education level) use the same rules. Borjas's own sample is used, on purpose, for the facts that describe it: the enrollment and weeks-worked shares, mean age by exposure group, the cap's share, the age-earnings profiles, and the imputation gap.

**Cells:** 4 degree levels (bachelor's, master's, professional, doctorate) × 15 fields of degree. The 30-cell version keeps bachelor's and master's only.

**Supply shock:** likely temporary foreign high-skill workers in a cell and year, divided by the cell's native wage and salary workers in 2010. "Likely temporary" means foreign-born non-citizens who:
- arrived at 18 or older, within the past 10 years;
- are not enrolled in school;
- are not married to a U.S. citizen.

**Exposure groups:** cells split into thirds by the 2012–2024 rise in the shock (20 cells each in the 60-cell version).

**Regression (two steps):**
1. Log earnings on a male indicator and fixed effects for age, metro of work, and cell × year, with person weights.
2. The cell-year effects on the shock, with year × degree, year × field, and cell fixed effects, weighted by summed person weights, standard errors clustered by cell.

The instruments are the IPEDS and ACS shift-share instruments described in the paper.

**Corrections table columns** (`02_empirical_problems/06_table_estimates.csv`, column
`column`):
1. Baseline (Borjas).
2. Current workers: drop people not employed in the survey week or enrolled in school.
3. Add nonprofit and government workers. This shows Borjas's sample choice and is not part of the combined corrections.
4. Age × degree fixed effects in place of age.
5. Drop imputed ("allocated") earnings.
6. No $590,000 upper earnings filter.
7. All corrections: columns 2, 4, 5 and 6 combined.
8. All corrections as controls instead of sample changes: full sample, no upper filter, with age × degree, weeks worked, enrolled × degree, and imputed × degree.

**Specification curve (script 07).**
- Seven corrections, each switched on or off, give 128 combinations:
  1. drop people not employed in the survey week;
  2. drop people enrolled in school;
  3. add nonprofit and government workers;
  4. drop allocated wages;
  5. no $590,000 cap;
  6. age × degree effects;
  7. drop the computer/IT cells from the second step.
- With all seven off, the model is Borjas's.
- Each estimate is OLS with the same two steps and clustering as above, and a 95 percent interval from the clustered standard errors.
- Seven of the combinations are columns 1–7 of the corrections table. The script stops if they differ from script 02's estimates.
- Results:

  | Of the 127 combinations with at least one correction | Negative, p < 0.05 | Not significant | Positive, p < 0.05 |
  |---|---|---|---|
  | 60 cells | 2 | 124 | 1 |
  | 30 cells | 21 | 102 | 4 |

  Source: `07_specification_curve/02_result_counts.csv`; every estimate is in `01_specification_estimates.csv`.

**Specification curves with bootstrap inference (script 06).**
- These are the same 128 combinations, with p-values and 95 percent intervals from the wild cluster bootstrap instead of conventional clustered standard errors.
- The bootstrap is the one in script 01: null imposed, Webb weights, 9,999 draws, clustered by cell. It comes in two versions:
  - **Borjas's method:** the fixed effects are removed once, before the draws. This version closely reproduces his published p-values.
  - **Re-estimated:** the fixed effects are removed again in every draw, as a bootstrap of the full regression does.
- Intervals are the estimate plus or minus the 95th percentile of the bootstrap |t| times the cluster-robust standard error.
- The script stops if Borjas's model (no correction) does not match script 01's coefficient and p-values.
- Results:

  | Model and bootstrap | Borjas's model, p | Of 127 corrected: negative, p < 0.05 | not significant | positive, p < 0.05 |
  |---|---|---|---|---|
  | 60 cells, Borjas's method | 0.091 | 0 | 124 | 3 |
  | 60 cells, re-estimated | 0.166 | 0 | 127 | 0 |
  | 30 cells, Borjas's method | 0.029 | 2 | 116 | 9 |
  | 30 cells, re-estimated | 0.116 | 0 | 127 | 0 |

  Source: `06_bootstrap/04_specification_bootstrap_counts.csv`; every estimate, p-value, and interval is in `03_specification_bootstrap.csv`.

### How close the replication of Borjas is

Source: `01_replicate_borjas/02_table4_vs_paper.csv`.

| Estimate | Match with the paper |
|---|---|
| Sample sizes | Exact |
| OLS coefficients (Table 4, rows A1, A2, B1, B2, D1, D2) | Exact to three decimals (−0.090 in 60 cells, −0.143 in 30 cells; Panel D −0.084 and −0.137) |
| ACS-instrument coefficients | Within 0.003 |
| IPEDS-instrument coefficients | Within 0.009–0.021 (for example −0.156 vs −0.169 in 30 cells) |
| Bootstrap p-values | Computed his way (`bootstrap_p_residualized` vs `paper_p`): OLS and ACS-instrument p-values are within 0.007 of his; IPEDS-instrument p-values are higher by up to 0.043, because our IPEDS coefficients are smaller |
