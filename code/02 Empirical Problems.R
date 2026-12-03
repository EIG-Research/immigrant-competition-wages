# 02 Empirical Problems -- the draft's section "Empirical Problems" and its
#   Appendix Tables 1 and 2: who is in Borjas's wage sample, age-earnings
#   profiles, the eight-column table of corrections (OLS and both IVs, 60 and
#   30 cells, with and without the computer/IT cells), the $590,000 cap, and
#   imputed earnings
# Author - Jiaxin He

rm(list = ls())
options(scipen = 999)
set.seed(42)

# Section map
#   1-2   Packages and paths
#   3     ACS people, the paper's 60 cells, and the shock and instruments
#         saved by "01 Replicate Borjas.R" (run that script first)
#   4     Native wage sample of the NBER version
#   5     Facts cited in the draft (sample shares, mean age, share dropped
#         by the $590,000 cap, master's in computer/IT)
#   6     Age-earnings profiles, bachelor's vs graduate degrees
#   7     The eight-column table on the paper's two-step model
#   8     Imputation gap by the earnings level of the cell
#   9     Datawrapper files: six tables and three charts
# Outputs go to output/tables/02_empirical_problems/.

################################################################################
###                             1. Load packages                             ###
################################################################################

# 1) Attach the packages this script uses
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(fixest)

################################################################################
###                               2. Set paths                               ###
################################################################################

# 1) Stop unless this script sits at this path inside the project
here::i_am("code/02 Empirical Problems.R")

path_processed <- here::here("data", "processed")
path_replication_tables <- here::here("output", "tables",
                                      "01_replicate_borjas")
path_tables <- here::here("output", "tables", "02_empirical_problems")
dir.create(path_tables, recursive = TRUE, showWarnings = FALSE)

################################################################################
###          3. ACS people, cells, shock, and instruments                    ###
################################################################################

# 1) College graduates aged 21-50 and CPI-U annual averages
acs <- readRDS(file.path(path_processed, "acs_college_age21_50_v3.rds")) |>
  filter(YEAR >= 2012L)
cpi_u_annual <- read_csv(
  file.path(path_processed, "cpi_u_annual_fred.csv"),
  col_types = cols(YEAR = col_integer(), cpi_u = col_double())
) |>
  mutate(to_2025_dollars = cpi_u[YEAR == 2025L] / cpi_u)

# 2) The paper's 15 fields and 60 cells (4 education levels x 15 fields),
#    built as in "01 Replicate Borjas.R", Section 5
field_names <- c(
  "01 Computer/IT/Data Science", "02 Electrical/Computer Eng.",
  "03 Mechanical/Industrial Eng.", "04 Civil/Architectural Eng.",
  "05 Chemical/Biomedical/Materials Eng.", "06 Other/General Eng.",
  "07 Mathematics/Statistics", "08 Physical Sciences",
  "09 Biology/Life Sciences", "10 Health/Medical",
  "11 Business/Finance/Accounting", "12 Economics",
  "13 Social Sci./Psych./Policy/Law", "14 Humanities/Comm./Educ./Design",
  "15 Agriculture/Environment/Other"
)
acs <- acs |>
  mutate(
    education_level = case_when(
      EDUCD == 101L ~ "1 Bachelors",
      EDUCD == 114L ~ "2 Masters",
      EDUCD == 115L ~ "3 Professional",
      EDUCD == 116L ~ "4 Doctorate"
    ),
    field_number = case_when(
      DEGFIELD == 21L | DEGFIELDD %in% c(4005L, 4009L, 6212L) ~ 1L,
      DEGFIELDD %in% c(2407L, 2408L, 2502L) ~ 2L,
      DEGFIELDD %in% c(2412L, 2414L, 2503L, 2504L) ~ 3L,
      DEGFIELD %in% c(14L, 56L) | DEGFIELDD %in% c(2403L, 2406L, 2410L) ~ 4L,
      DEGFIELDD %in% c(2402L, 2404L, 2405L, 2411L, 2413L, 2415L, 2416L,
                       2418L, 2419L, 5008L) ~ 5L,
      DEGFIELD %in% c(57L, 58L, 59L) |
        DEGFIELDD %in% c(2400L, 2401L, 2409L, 2417L, 2499L, 2500L, 2501L,
                         2599L) ~ 6L,
      DEGFIELD == 37L ~ 7L,
      DEGFIELD %in% c(50L, 51L) | DEGFIELDD == 4008L ~ 8L,
      (DEGFIELD == 36L & DEGFIELDD != 3607L) | DEGFIELDD == 4003L ~ 9L,
      DEGFIELD == 61L | DEGFIELDD %in% c(1107L, 3607L, 4002L) ~ 10L,
      DEGFIELD == 62L ~ 11L,
      DEGFIELDD == 5501L ~ 12L,
      DEGFIELD %in% c(32L, 52L, 53L, 54L, 55L) |
        DEGFIELDD %in% c(4006L, 4007L) ~ 13L,
      DEGFIELD %in% c(15L, 19L, 20L, 23L, 26L, 29L, 33L, 34L, 35L, 41L, 48L,
                      49L, 60L, 64L) |
        DEGFIELDD %in% c(4000L, 4001L) ~ 14L,
      DEGFIELD %in% c(11L, 13L, 22L, 38L) ~ 15L
    ),
    field_name = field_names[field_number],
    cell_id = paste(education_level, field_name, sep = " | ")
  )
stopifnot(!anyNA(acs$field_number))

# 3) Shock and the two instruments by cell and year, and the exposure
#    groups, as saved by script 01
cell_year_panel <- readRDS(file.path(path_processed,
                                     "nber_shock_panels.rds")) |>
  filter(definition == "Baseline", YEAR >= 2012L) |>
  select(cell_id, YEAR, education_level, field_number, shock,
         ipeds_instrument, acs_instrument)
exposure_groups <- read_csv(
  file.path(path_replication_tables,
            "01_cells_shock_and_exposure_groups.csv"),
  col_types = cols(cell_id = col_character(),
                   exposure_group_60 = col_character(),
                   exposure_group_30 = col_character(),
                   .default = col_guess())
) |>
  select(cell_id, exposure_group_60, exposure_group_30)
stopifnot(nrow(cell_year_panel) == 60L * 12L, nrow(exposure_groups) == 60L)

################################################################################
###                4. Native wage sample of the NBER version                 ###
################################################################################

# 1) Natives (CITIZEN 0-1), 2012-2024, wage and salary workers at private
#    for-profit firms (class of worker of the current or most recent job),
#    with annual earnings between $10,000 and $590,000 in 2025 dollars
#    (CPI-U). No employment or enrollment condition. The baseline is the 30
#    bachelor's and master's cells.
#    - enrolled: attending school (SCHOOL 2)
#    - allocated: earnings imputed by the Census Bureau (QINCWAGE not 0)
#    - place of work in the 50 states or DC (PWSTATE2 below 72); people
#      with no place of work are kept (replication guide, section 4)
#    - work location: metro of work, else state of work, else state of
#      residence, the last two in one code space (guide section 8)
#    The sample is first built for three employer types, private for-profit
#    (CLASSWKRD 22), private nonprofit (23), and federal, state, and local
#    government (25, 27, 28; the extract has no armed forces, 26), without
#    the $590,000 ceiling (wage_sample_all_employers, for column 3 of the
#    corrections table). wage_sample_no_cap keeps the for-profit workers
#    (for the draft's no-upper-filter columns and the cap chart);
#    wage_sample then applies the ceiling.
acs <- acs |>
  left_join(select(cpi_u_annual, YEAR, to_2025_dollars), by = "YEAR",
            relationship = "many-to-one") |>
  mutate(earnings_real = if_else(INCWAGE > 0L & INCWAGE < 999998L,
                                 as.numeric(INCWAGE), NA_real_) *
           to_2025_dollars)
wage_sample_all_employers <- acs |>
  filter(CITIZEN %in% c(0L, 1L), CLASSWKRD %in% c(22L, 23L, 25L, 27L, 28L),
         PWSTATE2 < 72L,
         !is.na(earnings_real), earnings_real >= 10000) |>
  left_join(exposure_groups, by = "cell_id", relationship = "many-to-one") |>
  transmute(
    YEAR, PERWT, AGE, education_level, field_name, field_number, cell_id,
    exposure_group_60, exposure_group_30, WKSWORK2, UHRSWORK, OCC2010,
    CLASSWKRD, earnings_real, above_cap_flag = earnings_real > 590000,
    cell_year = paste(cell_id, YEAR, sep = " @ "),
    baseline_flag = EDUCD %in% c(101L, 114L),
    work_location = case_when(
      !is.na(PWMET23) & PWMET23 > 0L ~ paste("metro", PWMET23),
      PWSTATE2 > 0L ~ paste("state", PWSTATE2),
      .default = paste("state", STATEFIP)
    ),
    log_earnings = log(earnings_real),
    male_flag = SEX == 1L,
    employed_flag = EMPSTAT == 1L,
    enrolled = as.integer(SCHOOL == 2L),
    allocated = as.integer(QINCWAGE != 0L)
  )
wage_sample_no_cap <- filter(wage_sample_all_employers, CLASSWKRD == 22L)
wage_sample <- filter(wage_sample_no_cap, !above_cap_flag)
# Same counts as the paper (Table 3) and script 01; without the cap the
# sample has 2,009,520 people. With nonprofit and government workers and
# the cap, 3,281,333 people (60 cells)
stopifnot(nrow(wage_sample) == 1981006L,
          sum(wage_sample$baseline_flag) == 1840425L,
          nrow(wage_sample_no_cap) == 2009520L,
          sum(!wage_sample_all_employers$above_cap_flag) == 3281333L)
# Checkpoint for "07 Specification Curve.R", which switches each sample
# rule on and off: the sample with all three employer types, no ceiling
specification_sample <- wage_sample_all_employers |>
  select(YEAR, PERWT, AGE, education_level, field_number, cell_id,
         cell_year, baseline_flag, work_location, log_earnings, male_flag,
         employed_flag, enrolled, allocated, above_cap_flag, CLASSWKRD)
saveRDS(specification_sample,
        file.path(path_processed, "nber_specification_sample.rds"))
arrow::write_parquet(
  specification_sample,
  file.path(path_processed, "nber_specification_sample.parquet")
)
rm(specification_sample)

# 2) Our preferred sample, for the draft's facts on master's degree
#    holders in computer/IT (Section 5, step 4), 2012 and 2024. The same
#    rules as script 04: natives (CITIZEN 0-1) aged 21-50 in private
#    for-profit wage and salary jobs (CLASSWKRD 22), employed in the survey
#    week (EMPSTAT 1: at work, or with a job but not at work), not enrolled
#    in school (SCHOOL not 2), with a place of work in the 50 states or DC
#    or none (PWSTATE2 below 72), earning at least $10,000 in 2025 dollars
#    (CPI-U), with no upper earnings limit. Census-imputed earnings are kept.
preferred_natives_2012_2024 <- acs |>
  filter(CITIZEN %in% c(0L, 1L), YEAR %in% c(2012L, 2024L),
         CLASSWKRD == 22L, EMPSTAT == 1L, SCHOOL != 2L, PWSTATE2 < 72L,
         !is.na(earnings_real), earnings_real >= 10000) |>
  transmute(YEAR, PERWT, earnings_real,
            computer_masters_flag = cell_id ==
              "2 Masters | 01 Computer/IT/Data Science")
rm(acs)
invisible(gc())

# 3) The same preferred sample at every education level in 2024 (the
#    "median worker" comparison; natives aged 21-50, file cached by script
#    01)
preferred_all_workers_2024 <- readRDS(
  file.path(path_processed, "acs_all_education_2024_age21_50_v2.rds")
) |>
  filter(CITIZEN %in% c(0L, 1L), CLASSWKRD == 22L, EMPSTAT == 1L,
         SCHOOL != 2L, PWSTATE2 < 72L, INCWAGE > 0L, INCWAGE < 999998L) |>
  transmute(PERWT,
            earnings_real = INCWAGE *
              cpi_u_annual$to_2025_dollars[cpi_u_annual$YEAR == 2024L]) |>
  filter(earnings_real >= 10000)

################################################################################
###                     5. Facts cited in the draft                          ###
################################################################################

# 1) Shares of the wage sample, weighted (draft, 60 cells: 8.1 percent
#    enrolled; 3.2 percent worked half or fewer of the weeks = WKSWORK2
#    codes 1-2, 26 weeks or fewer)
sample_shares <- bind_rows(
  mutate(wage_sample, cells = "60 cells"),
  wage_sample |>
    filter(baseline_flag) |>
    mutate(cells = "30 cells (baseline)")
) |>
  group_by(cells) |>
  summarise(
    pct_enrolled = 100 * weighted.mean(enrolled == 1L, PERWT),
    pct_worked_26_weeks_or_less = 100 * weighted.mean(WKSWORK2 <= 2L, PERWT),
    pct_not_employed_last_week = 100 * weighted.mean(!employed_flag, PERWT),
    pct_earnings_imputed = 100 * weighted.mean(allocated == 1L, PERWT),
    people = n(),
    .groups = "drop"
  )
write_csv(sample_shares, file.path(path_tables, "01_sample_shares.csv"))

# 2) Mean age by exposure group and degree, 2012 and 2024 (draft, 60
#    cells: the high-exposure group's mean age fell 2.2 years and the low
#    group's 0.3; in the high group bachelor's holders became 3.5 years
#    younger and master's holders 1.9). Groups of 10 among the 30 baseline
#    cells; groups of 20 among all 60.
mean_age <- bind_rows(
  wage_sample |>
    filter(baseline_flag) |>
    transmute(cells = "30 cells (baseline)",
              exposure_group = exposure_group_30, education_level, YEAR,
              AGE, PERWT),
  wage_sample |>
    transmute(cells = "60 cells", exposure_group = exposure_group_60,
              education_level, YEAR, AGE, PERWT)
) |>
  filter(YEAR %in% c(2012L, 2024L))
mean_age <- bind_rows(mean_age,
                      mutate(mean_age, education_level = "All degrees")) |>
  group_by(cells, exposure_group, education_level, YEAR) |>
  summarise(mean_age = weighted.mean(AGE, PERWT), people = n(),
            .groups = "drop") |>
  pivot_wider(names_from = YEAR, values_from = c(mean_age, people)) |>
  mutate(change_2012_2024 = mean_age_2024 - mean_age_2012)
write_csv(mean_age, file.path(path_tables, "02_mean_age_by_group.csv"))

# 3) Share of each exposure group's sample (before the cap) that the
#    $590,000 cap drops, by year, weighted (draft and its chart, 60 cells:
#    0.4 to 0.7 percent in 2012; 2.6 percent high vs 1.1 percent low in
#    2024)
cap_removed_share <- bind_rows(
  wage_sample_no_cap |>
    transmute(cells = "60 cells", exposure_group = exposure_group_60,
              YEAR, PERWT, above_cap_flag),
  wage_sample_no_cap |>
    filter(baseline_flag) |>
    transmute(cells = "30 cells (baseline)",
              exposure_group = exposure_group_30, YEAR, PERWT,
              above_cap_flag)
) |>
  group_by(cells, exposure_group, YEAR) |>
  summarise(pct_removed = 100 * weighted.mean(above_cap_flag, PERWT),
            people_removed = sum(above_cap_flag), people = n(),
            .groups = "drop")
write_csv(cap_removed_share,
          file.path(path_tables, "03_cap_removed_share_by_group_year.csv"))

# 4) Master's degree holders in computer/IT, preferred sample (draft
#    p. 7: the 2024 median salary, how far it sits above the median college
#    graduate and the median worker at every education level, and the
#    2012-2024 growth in native workers; the growth figure must equal the
#    one script 04 computes). Weighted medians in 2025 dollars: sort by
#    earnings, then take the first person at or above half the weight.
computer_masters_facts <- bind_rows(
  preferred_natives_2012_2024 |>
    filter(computer_masters_flag) |>
    mutate(group = "Master's in computer/IT"),
  preferred_natives_2012_2024 |>
    mutate(group = "All college graduates"),
  preferred_all_workers_2024 |>
    mutate(YEAR = 2024L, group = "All workers")
) |>
  arrange(earnings_real) |>
  group_by(group, YEAR) |>
  summarise(
    median_earnings = earnings_real[cumsum(PERWT) >= sum(PERWT) / 2][1L],
    mean_earnings = weighted.mean(earnings_real, PERWT),
    workers_weighted = sum(PERWT),
    people = n(),
    .groups = "drop"
  ) |>
  group_by(YEAR) |>
  mutate(
    computer_masters_median_vs_group_pct = 100 *
      (median_earnings[group == "Master's in computer/IT"] /
         median_earnings - 1)
  ) |>
  group_by(group) |>
  mutate(
    # All workers exist for 2024 only
    growth_2012_2024_pct = if (n() == 2L) {
      100 * (workers_weighted[YEAR == 2024L] /
               workers_weighted[YEAR == 2012L] - 1)
    } else {
      NA_real_
    }
  ) |>
  ungroup()
write_csv(computer_masters_facts,
          file.path(path_tables, "04_computer_masters_facts.csv"))

################################################################################
###        6. Age-earnings profiles, bachelor's vs graduate degrees          ###
################################################################################

# 1) Log earnings on a male indicator and one set of single-year age
#    dummies per degree group (age 30 omitted), with the paper's other fixed
#    effects (work location, year x education, year x field, cell). Two
#    samples: all 60 cells (graduate = master's, professional, doctorate,
#    as in the draft) and the 30 baseline cells (graduate = master's).
profile_results <- list()
for (profile_sample in c("60 cells", "30 cells (baseline)")) {
  profile_data <- wage_sample |>
    filter(profile_sample == "60 cells" | baseline_flag) |>
    mutate(degree_group = if_else(education_level == "1 Bachelors",
                                  "Bachelor's degree", "Graduate degree"))
  profile_model <- feols(
    log_earnings ~ male_flag + i(AGE, degree_group, ref = 30) |
      work_location + YEAR^education_level + YEAR^field_name + cell_id,
    data = profile_data, weights = ~PERWT, cluster = ~cell_id, notes = FALSE
  )
  # Graduate minus bachelor's at each age, with p-values
  difference_model <- feols(
    log_earnings ~ male_flag + i(AGE, ref = 30) +
      i(AGE, degree_group, ref = 30, ref2 = "Bachelor's degree") |
      work_location + YEAR^education_level + YEAR^field_name + cell_id,
    data = profile_data, weights = ~PERWT, cluster = ~cell_id, notes = FALSE
  )
  profile_differences <- as_tibble(coeftable(difference_model),
                                   rownames = "term") |>
    filter(str_detect(term, "degree_group")) |>
    transmute(AGE = as.integer(str_extract(term, "(?<=AGE::)[0-9]+")),
              degree_group = "Graduate degree",
              graduate_minus_bachelors = Estimate,
              difference_p_value = `Pr(>|t|)`)
  profile_results[[profile_sample]] <-
    as_tibble(coeftable(profile_model), rownames = "term") |>
    filter(str_starts(term, "AGE::")) |>
    transmute(
      sample = profile_sample,
      degree_group = str_extract(term, "(Bachelor's|Graduate) degree$"),
      AGE = as.integer(str_extract(term, "(?<=AGE::)[0-9]+")),
      estimate = Estimate, std_error = `Std. Error`,
      pct_vs_age_30 = 100 * (exp(estimate) - 1)
    ) |>
    left_join(profile_differences, by = c("AGE", "degree_group"),
              relationship = "one-to-one")
}
age_profiles <- bind_rows(profile_results)
write_csv(age_profiles, file.path(path_tables, "05_age_profiles.csv"),
          na = "")
rm(profile_data, profile_model, difference_model)

################################################################################
###         7. The eight-column table on the paper's two-step model          ###
################################################################################

# 1) The draft's eight columns, in the order the draft discusses them, as
#    changes to the sample or to the first step (paper equation 1a: log
#    earnings on a male indicator, age, work location, and cell-year fixed
#    effects, PERWT weights). Every column keeps the $10,000 floor.
#    (1) Baseline
#    (2) Current workers: drop people not employed in the survey week
#        (EMPSTAT not 1) or enrolled in school
#    (3) Add nonprofit and government workers to the baseline. It shows
#        Borjas's sample choice and is not part of the combined
#        corrections in columns 7 and 8, which keep for-profit workers only
#    (4) Age x education level fixed effects in place of age
#    (5) Drop people whose earnings the Census Bureau imputed
#    (6) No upper earnings filter: keep earnings above $590,000
#    (7) All corrections: current workers, drop imputed, no upper filter,
#        age x education level
#    (8) All corrections as controls instead of sample changes: full
#        sample, no upper filter, with age x education level, weeks-worked
#        categories, enrolled x education level, imputed x education level
table_columns <- tribble(
  ~column, ~label, ~keep, ~first_step_effects,
  1L, "Baseline", "capped", "AGE",
  2L, "Current workers", "capped_current", "AGE",
  3L, "Add nonprofit and government workers", "capped_all_employers", "AGE",
  4L, "Age x degree fixed effects", "capped", "AGE^education_level",
  5L, "Drop allocated wages", "capped_reported", "AGE",
  6L, "No upper earnings filter", "no_cap", "AGE",
  7L, "All corrections", "no_cap_current_reported", "AGE^education_level",
  8L, "All corrections as controls", "no_cap",
  paste("AGE^education_level + WKSWORK2 + enrolled^education_level",
        "+ allocated^education_level")
)
current_mask <- wage_sample_no_cap$employed_flag &
  wage_sample_no_cap$enrolled == 0L
reported_mask <- wage_sample_no_cap$allocated == 0L
capped_mask <- !wage_sample_no_cap$above_cap_flag
keep_masks <- list(
  capped = capped_mask,
  capped_current = capped_mask & current_mask,
  capped_reported = capped_mask & reported_mask,
  no_cap = rep(TRUE, nrow(wage_sample_no_cap)),
  no_cap_current_reported = current_mask & reported_mask
)

# 2) For each column and each set of cells (30 baseline, all 60):
#    a) first step on the column's sample -> cell-year effects
#    b) second step (equation 1b) in three panels: all cells; the
#       computer/IT cells (field 01, every degree level in the set) dropped
#       from the second step only (the draft's tables); and only the
#       master's computer/IT cell dropped (the draft's text: "If you
#       exclude them, Borjas's own 60-cell model becomes insignificant").
#       The effects on the shock with year-education, year-field, and cell
#       fixed effects, weighted by the cell-year's sum of PERWT, clustered
#       by cell; OLS and IV with the IPEDS and ACS instruments; standard
#       errors with the paper's convention (fixed effects not counted in the
#       small-sample factor). p-values are conventional.
estimators <- c("OLS" = "shock", "IPEDS shift-share IV" = "ipeds_instrument",
                "ACS shift-share IV" = "acs_instrument")
panels <- c("All cells", "Computer/IT cells dropped",
            "Master's computer/IT cell dropped")

table_estimates <- list()
for (cells in c("30 cells (baseline)", "60 cells")) {
  for (column_row in seq_len(nrow(table_columns))) {
    column_spec <- table_columns[column_row, ]
    # Column 3 draws on the sample with all three employer types; the
    # other columns on for-profit workers
    column_data <- if (column_spec$keep == "capped_all_employers") {
      filter(wage_sample_all_employers, !above_cap_flag,
             cells == "60 cells" | baseline_flag)
    } else {
      wage_sample_no_cap[
        keep_masks[[column_spec$keep]] &
          (cells == "60 cells" | wage_sample_no_cap$baseline_flag),
      ]
    }

    # a) First step
    first_step_model <- feols(
      as.formula(paste("log_earnings ~ male_flag |",
                       column_spec$first_step_effects,
                       "+ work_location + cell_year")),
      data = column_data, weights = ~PERWT, notes = FALSE
    )
    first_step_effects <- fixef(first_step_model)$cell_year
    cell_year_data_all <- column_data |>
      group_by(cell_id, YEAR, cell_year) |>
      summarise(weight = sum(PERWT), people = n(), .groups = "drop") |>
      mutate(cell_year_effect = unname(first_step_effects[cell_year])) |>
      inner_join(cell_year_panel, by = c("cell_id", "YEAR"),
                 relationship = "one-to-one", unmatched = c("error", "drop")) |>
      mutate(education_year = paste(education_level, YEAR),
             field_year = paste(field_number, YEAR)) |>
      arrange(cell_id, YEAR)
    stopifnot(!anyNA(cell_year_data_all$cell_year_effect))

    # b) Second step, panel by panel
    for (panel in panels) {
      cell_year_data <- if (panel == "All cells") {
        cell_year_data_all
      } else if (panel == "Computer/IT cells dropped") {
        filter(cell_year_data_all, field_number != 1L)
      } else {
        filter(cell_year_data_all,
               cell_id != "2 Masters | 01 Computer/IT/Data Science")
      }
      for (estimator in names(estimators)) {
        second_step_model <- if (estimator == "OLS") {
          feols(cell_year_effect ~ shock | education_year + field_year +
                  cell_id,
                data = cell_year_data, weights = ~weight,
                cluster = ~cell_id, ssc = ssc(fixef.K = "none"),
                notes = FALSE)
        } else {
          feols(as.formula(paste(
            "cell_year_effect ~ 1 | education_year + field_year + cell_id |",
            "shock ~", estimators[[estimator]]
          )),
          data = cell_year_data, weights = ~weight, cluster = ~cell_id,
          ssc = ssc(fixef.K = "none"), notes = FALSE)
        }
        table_estimates[[length(table_estimates) + 1L]] <- tibble(
          cells = cells, panel = panel, column = column_spec$column,
          label = column_spec$label, estimator = estimator,
          estimate = coef(second_step_model)[[1]],
          std_error = se(second_step_model)[[1]],
          p_value = pvalue(second_step_model)[[1]],
          first_stage_f = if (estimator == "OLS") {
            NA_real_
          } else {
            fitstat(second_step_model, "ivwald")[[1]]$stat
          },
          cells_in_second_step = n_distinct(cell_year_data$cell_id),
          people = sum(cell_year_data$people)
        )
      }
    }
    message("Done: ", cells, ", column ", column_spec$column)
  }
}
rm(column_data, first_step_model, wage_sample_all_employers)

# 3) Change from the baseline column (percent), within cells, panel, and
#    estimator
table_estimates <- bind_rows(table_estimates) |>
  group_by(cells, panel, estimator) |>
  mutate(pct_change_from_baseline =
           100 * (estimate / estimate[column == 1L] - 1)) |>
  ungroup()
write_csv(table_estimates, file.path(path_tables, "06_table_estimates.csv"))

# 4) Check: column 1 equals script 01's Table 4 rows B1 and A1
replication_estimates <- read_csv(
  file.path(path_replication_tables, "02_table4_vs_paper.csv"),
  col_types = cols(table_row = col_character(), estimator = col_character(),
                   .default = col_double())
) |>
  filter(str_detect(table_row, "Table 4 (A1|B1)")) |>
  mutate(cells = if_else(str_detect(table_row, "B1"), "30 cells (baseline)",
                         "60 cells")) |>
  select(cells, estimator, replication_estimate = estimate)
column1_check <- table_estimates |>
  filter(column == 1L, panel == "All cells") |>
  left_join(replication_estimates, by = c("cells", "estimator"),
            relationship = "one-to-one", unmatched = "error")
stopifnot(max(abs(column1_check$estimate -
                    column1_check$replication_estimate)) < 1e-6)

################################################################################
###          8. Imputation gap by the earnings level of the cell             ###
################################################################################

# 1) Rank the 60 cells by the average log earnings of natives who reported
#    their earnings and split them into ten groups of six cells
#    (1 = lowest earning)
cell_earnings_rank <- wage_sample |>
  filter(allocated == 0L) |>
  group_by(cell_id) |>
  summarise(mean_log_reported = weighted.mean(log_earnings, PERWT),
            .groups = "drop") |>
  mutate(cell_decile = ntile(mean_log_reported, 10L))
stopifnot(nrow(cell_earnings_rank) == 60L)
wage_sample <- wage_sample |>
  left_join(cell_earnings_rank, by = "cell_id", relationship = "many-to-one")

# 2) Gap in log earnings between people with imputed and reported earnings
#    in each decile, comparing people in the same cell and year and holding
#    fixed what the Census Bureau matches donors on (occupation by year,
#    sex, age, weeks, hours). Standard errors clustered by cell.
decile_gap_model <- feols(
  log_earnings ~ i(cell_decile, allocated) | cell_id^YEAR + OCC2010^YEAR +
    AGE + male_flag + WKSWORK2 + UHRSWORK,
  data = wage_sample, weights = ~PERWT, cluster = ~cell_id, notes = FALSE
)
decile_gaps <- as_tibble(coeftable(decile_gap_model), rownames = "term") |>
  transmute(cell_decile = as.integer(str_extract(term, "(?<=::)[0-9]+")),
            gap_log = Estimate, std_error = `Std. Error`,
            p_value = `Pr(>|t|)`, gap_pct = 100 * (exp(gap_log) - 1))
stopifnot(identical(decile_gaps$cell_decile, 1L:10L))

# 3) Each decile's cells, baseline cells, high-exposure cells, and
#    imputation rate
decile_table <- wage_sample |>
  group_by(cell_decile) |>
  summarise(
    cells = n_distinct(cell_id),
    baseline_cells = n_distinct(cell_id[baseline_flag]),
    high_exposure_cells = n_distinct(cell_id[exposure_group_60 == "3 High"]),
    pct_earnings_imputed = 100 * weighted.mean(allocated == 1L, PERWT),
    .groups = "drop"
  ) |>
  left_join(decile_gaps, by = "cell_decile", relationship = "one-to-one")
write_csv(decile_table,
          file.path(path_tables, "07_imputation_gap_by_cell_decile.csv"))

################################################################################
###          9. Datawrapper files: six tables and three charts               ###
################################################################################

# Six tables and three charts, each a CSV plus a JSON of settings. Chart
# text is AI-drafted for the author's review (EIG policy allows AI-drafted
# chart titles, subtitles, and notes). Nothing is published.
path_datawrapper <- file.path(path_tables, "datawrapper")
dir.create(path_datawrapper, showWarnings = FALSE)
# High-contrast series colors (Okabe-Ito colorblind-safe set)
color_vermillion <- "#D55E00"
color_blue <- "#0072B2"
color_black <- "#000000"
source_line <- paste("Author's analysis of U.S. Census Bureau American",
                     "Community Survey data from IPUMS USA, 2012–2024.")
bound_line_style <- list(width = "style3", directLabel = FALSE)

# 1) The eight-column table in the draft's layout, one file per set of cells
#    and estimator: 60 cells OLS (the draft's main table), 30 cells OLS
#    (Appendix Table 1), and the two IVs for each set (Appendix Table 2).
#    Coefficients with conventional p-values in parentheses below, for all
#    cells and with the computer/IT cells dropped; Datawrapper tables read
#    markdown.
check <- "✓"
# Titles are AI-drafted from the results in 06_table_estimates.csv
# (re-check them if the estimates change); the 60-cell OLS title is the
# author's.
table_files <- tribble(
  ~cells, ~estimator, ~file_stem, ~paper_value, ~title,
  "60 cells", "OLS", "table_60_cells_ols", "−0.090",
  paste("Borjas's wage effect weakens under every alternative sample and",
        "vanishes without computer/IT"),
  "30 cells (baseline)", "OLS", "table_30_cells_ols", "−0.143",
  paste("In the 30-cell model, Borjas's wage effect shrinks under each",
        "correction and loses significance when they are combined"),
  "60 cells", "IPEDS shift-share IV", "table_60_cells_ipeds_iv", "−0.132",
  paste("With the IPEDS instrument, the 60-cell wage effect loses",
        "significance under every correction except age × degree effects",
        "and removing the earnings cap"),
  "60 cells", "ACS shift-share IV", "table_60_cells_acs_iv", "−0.108",
  paste("With the ACS instrument, the 60-cell wage effect is significant",
        "only at the 10 percent level and loses significance under every",
        "correction"),
  "30 cells (baseline)", "IPEDS shift-share IV", "table_30_cells_ipeds_iv",
  "−0.169",
  paste("With the IPEDS instrument, the 30-cell wage effect shrinks under",
        "each correction and loses significance when they are combined"),
  "30 cells (baseline)", "ACS shift-share IV", "table_30_cells_acs_iv",
  "−0.185",
  paste("With the ACS instrument, the 30-cell wage effect shrinks under",
        "each correction and loses significance when they are combined")
)
# Every title says the combined corrections (columns 7 and 8, all cells)
# are not significant at 5 percent
stopifnot(all(table_estimates$p_value[table_estimates$panel == "All cells" &
                                        table_estimates$column >= 7L] >=
                0.05))
# One sentence on the instrument for the IV tables (Borjas 2026, Section
# III)
instrument_notes <- c(
  "OLS" = "",
  "IPEDS shift-share IV" = paste0(
    " The IPEDS instrument allocates the national number of degrees ",
    "awarded to nonresident aliens in the six most recent graduating ",
    "classes to cells by each cell's 2000–2004 share, scaled by the cell's ",
    "estimated stay rate and divided by its 2010 native workers."
  ),
  "ACS shift-share IV" = paste0(
    " The ACS instrument allocates each birth country's likely temporary ",
    "workers outside the cell to cells by 2009–2011 shares and divides by ",
    "the cell's 2010 native workers."
  )
)
for (table_row in seq_len(nrow(table_files))) {
  table_spec <- table_files[table_row, ]
  rows_all <- table_estimates |>
    filter(cells == table_spec$cells, estimator == table_spec$estimator,
           panel == "All cells") |>
    arrange(column)
  rows_dropped <- table_estimates |>
    filter(cells == table_spec$cells, estimator == table_spec$estimator,
           panel == "Computer/IT cells dropped") |>
    arrange(column)
  stopifnot(nrow(rows_all) == 8L, nrow(rows_dropped) == 8L)
  # Coefficients to three decimals (adding 0 turns -0 into 0), true minus
  # signs, and p-values in parentheses
  coefficient_text_all <- str_replace(
    sprintf("%.3f", round(rows_all$estimate, 3L) + 0), "^-", "−"
  )
  coefficient_text_dropped <- str_replace(
    sprintf("%.3f", round(rows_dropped$estimate, 3L) + 0), "^-", "−"
  )
  p_value_text_all <- if_else(
    rows_all$p_value < 0.001, "(<0.001)",
    paste0("(", sprintf("%.3f", rows_all$p_value), ")")
  )
  p_value_text_dropped <- if_else(
    rows_dropped$p_value < 0.001, "(<0.001)",
    paste0("(", sprintf("%.3f", rows_dropped$p_value), ")")
  )
  cells_all <- rows_all$cells_in_second_step[1L]
  cells_dropped <- rows_dropped$cells_in_second_step[1L]
  first_stage_rows <- if (table_spec$estimator == "OLS") {
    NULL
  } else {
    rbind(
      c("First-stage F, all cells",
        sprintf("%.1f", rows_all$first_stage_f)),
      c("First-stage F, computer/IT dropped",
        sprintf("%.1f", rows_dropped$first_stage_f))
    )
  }
  table_datawrapper <- rbind(
    c(paste0("_All ", cells_all, " cells_"), rep("", 8L)),
    c("**Supply shock**", coefficient_text_all),
    c("p-value", p_value_text_all),
    c(paste0("_Computer/IT field dropped (", cells_dropped, " cells)_"),
      rep("", 8L)),
    c("**Supply shock**", coefficient_text_dropped),
    c("p-value", p_value_text_dropped),
    c("_Observations dropped_", rep("", 8L)),
    c("Not employed last week", "", check, "", "", "", "", check, ""),
    c("Enrolled in school", "", check, "", "", "", "", check, ""),
    c("Nonprofit and government workers", check, check, "", check, check,
      check, check, check),
    c("Allocated wages", "", "", "", "", check, "", check, ""),
    c("Earnings above $590,000", check, check, check, check, check, "", "",
      ""),
    c("_Controls added_", rep("", 8L)),
    c("Weeks worked (6 categories)", "", "", "", "", "", "", "", check),
    c("Enrolled in school × degree level", "", "", "", "", "", "", "",
      check),
    c("Wage allocated × degree level", "", "", "", "", "", "", "", check),
    c("Age fixed effects", "Age", "Age", "Age", "Age × degree", "Age", "Age",
      "Age × degree", "Age × degree"),
    first_stage_rows,
    c("**Observations**", format(rows_all$people, big.mark = ",")),
    c("**Observations, computer/IT dropped**",
      format(rows_dropped$people, big.mark = ","))
  )
  colnames(table_datawrapper) <- c(
    "", "Baseline (1)", "Current workers (2)",
    "Add nonprofit and government workers (3)",
    "Age × degree fixed effects (4)", "Drop allocated wages (5)",
    "No upper earnings filter (6)", "All corrections (7)",
    "All corrections as controls (8)"
  )
  write_csv(as_tibble(table_datawrapper, .name_repair = "minimal"),
            file.path(path_datawrapper,
                      paste0(table_spec$file_stem, ".csv")),
            na = "")
  cells_number <- if_else(table_spec$cells == "60 cells", "60", "30")
  degree_text <- if_else(table_spec$cells == "60 cells",
                         "with at least a bachelor's degree",
                         "with a bachelor's or master's degree")
  paper_row <- if_else(table_spec$cells == "60 cells", "Panel A, row 1",
                       "Panel B, row 1")
  # Column 1 against the published coefficient (the IPEDS instrument is
  # not reproduced exactly; see 01 Replicate Borjas.R)
  replication_text <- if (coefficient_text_all[1L] ==
                            table_spec$paper_value) {
    paste0("Column 1 reproduces the published coefficient (",
           table_spec$paper_value, ").")
  } else {
    paste0("Borjas reports ", table_spec$paper_value, " for column 1; ",
           "this replication gives ", coefficient_text_all[1L], ".")
  }
  estimator_text <- if_else(
    table_spec$estimator == "OLS", "OLS",
    paste0(str_remove(table_spec$estimator, " shift-share IV"),
           " shift-share instrumental-variables")
  )
  jsonlite::write_json(
    list(
      figure_key = paste0("empirical_problems_", table_spec$file_stem),
      chart_type = "tables",
      data_file = paste0(table_spec$file_stem, ".csv"),
      title = table_spec$title,
      description = paste0(
        "Coefficient on the supply shock of temporary high-skill workers ",
        "in regressions of native college graduates' log real annual ",
        "earnings, 2012–2024",
        if_else(table_spec$estimator == "OLS", "",
                paste0(" (", estimator_text, ")")),
        ", with p-values in parentheses"
      ),
      notes = paste0(
        "Note: All columns follow the ", cells_number, "-cell ",
        estimator_text, " specification in Borjas (2026), Table 4, ",
        paper_row, ", except for the changes marked: native private ",
        "for-profit wage and salary workers ages 21–50 ", degree_text,
        ", earning $10,000–$590,000 (2025 dollars), ACS 2012–2024 ",
        "excluding 2020. Two-step estimator: log earnings are first ",
        "regressed on a male indicator and fixed effects for age, metro ",
        "area of work, and degree level × field × year, with person ",
        "weights; the cell-year effects are then regressed on the supply ",
        "shock with year × degree level, year × field, and degree level × ",
        "field fixed effects, weighted by the cell-year's summed person ",
        "weights. The supply shock is likely temporary foreign high-skill ",
        "workers in a degree level × field cell and year divided by the ",
        "cell's native wage and salary employment in 2010.",
        instrument_notes[[table_spec$estimator]], " Column 3 adds ",
        "native wage and salary workers at private nonprofits and in ",
        "federal, state, and local government to the baseline; it is not ",
        "part of the combined corrections in columns 7 and 8. Column 7 ",
        "combines columns 2, 4, 5, and 6; column 8 enters the same ",
        "corrections as first-step controls on the full sample instead. ",
        "The second panel drops the ",
        cells_all - cells_dropped, " computer/IT cells (all degree levels) ",
        "from the second step. p-values use standard errors clustered by ",
        "cell. ", replication_text
      ),
      source_name = paste("IPUMS, 2012–2024 1-year American Community",
                          "Survey microdata. Borjas, NBER Working Paper",
                          "36014 (2026)."),
      source_url = "https://usa.ipums.org/usa/",
      text_status = "AI-drafted for author review",
      values_source = paste0(
        "output/tables/02_empirical_problems/06_table_estimates.csv (",
        table_spec$cells, ", ", table_spec$estimator, ")"
      ),
      published = FALSE
    ),
    file.path(path_datawrapper, paste0(table_spec$file_stem, ".json")),
    auto_unbox = TRUE, pretty = TRUE
  )
}

# 2) Age-earnings profiles, bachelor's vs graduate degrees, all 60 cells:
#    percent difference from age 30 with 95 percent bounds, ages 23-50
#    (few graduate degree holders at 21-22). Percent = 100 * (exp(log
#    points) - 1), applied to the estimate and to each bound. The bounds
#    are shaded with custom-area-fills and drawn thin and unlabeled.
profile_chart <- age_profiles |>
  filter(sample == "60 cells") |>
  select(degree_group, AGE, estimate, std_error) |>
  bind_rows(tibble(degree_group = c("Bachelor's degree", "Graduate degree"),
                   AGE = 30L, estimate = 0, std_error = 0)) |>
  filter(AGE >= 23L) |>
  mutate(pct_estimate = 100 * (exp(estimate) - 1),
         pct_low = 100 * (exp(estimate - 1.96 * std_error) - 1),
         pct_high = 100 * (exp(estimate + 1.96 * std_error) - 1)) |>
  arrange(degree_group, AGE)
bachelors_profile <- filter(profile_chart,
                            degree_group == "Bachelor's degree")
graduate_profile <- filter(profile_chart, degree_group == "Graduate degree")
stopifnot(identical(bachelors_profile$AGE, graduate_profile$AGE),
          nrow(bachelors_profile) == 28L)
write_csv(
  tibble(
    Age = bachelors_profile$AGE,
    `Bachelor's degree` = round(bachelors_profile$pct_estimate, 1L),
    `Bachelor's, lower bound` = round(bachelors_profile$pct_low, 1L),
    `Bachelor's, upper bound` = round(bachelors_profile$pct_high, 1L),
    `Graduate degree` = round(graduate_profile$pct_estimate, 1L),
    `Graduate, lower bound` = round(graduate_profile$pct_low, 1L),
    `Graduate, upper bound` = round(graduate_profile$pct_high, 1L)
  ),
  file.path(path_datawrapper, "age_profiles_bachelors_graduate.csv")
)
# Axis in steps of 10 points, as in the draft's chart
profile_y_range <- c(10 * floor(min(profile_chart$pct_low) / 10),
                     10 * ceiling(max(profile_chart$pct_high) / 10))
jsonlite::write_json(
  list(
    figure_key = "empirical_problems_age_profiles_bachelors_graduate",
    chart_type = "d3-lines",
    data_file = "age_profiles_bachelors_graduate.csv",
    title = paste("Earnings rise more steeply with age for graduate degree",
                  "holders than for bachelor's degree holders"),
    description = paste("Percent difference in real annual earnings from",
                        "age 30, by highest degree, with 95% confidence",
                        "intervals"),
    notes = paste(
      "Note: The native wage sample of Borjas (2026): private for-profit",
      "wage and salary workers ages 21–50 with at least a bachelor's",
      "degree, earning $10,000 to $590,000 (2025 dollars), ACS 2012–2024",
      "excluding 2020. Log earnings regressed on age dummies for each",
      "degree group, a male indicator, and fixed effects for metro area",
      "of work, year × degree level, year × field, and degree level ×",
      "field, with person weights; standard errors clustered by the 60",
      "cells. Estimates are converted from log points to percent; ages",
      "21–22 are not shown. Graduate degrees are master's, professional,",
      "and doctoral degrees."
    ),
    source_name = source_line,
    text_status = "AI-drafted for author review",
    visualize = list(
      `custom-colors` = list(
        `Bachelor's degree` = color_blue,
        `Bachelor's, lower bound` = color_blue,
        `Bachelor's, upper bound` = color_blue,
        `Graduate degree` = color_vermillion,
        `Graduate, lower bound` = color_vermillion,
        `Graduate, upper bound` = color_vermillion
      ),
      `custom-area-fills` = list(
        list(from = "Bachelor's, lower bound",
             to = "Bachelor's, upper bound", color = color_blue,
             opacity = 0.2),
        list(from = "Graduate, lower bound", to = "Graduate, upper bound",
             color = color_vermillion, opacity = 0.2)
      ),
      lines = list(`Bachelor's, lower bound` = bound_line_style,
                   `Bachelor's, upper bound` = bound_line_style,
                   `Graduate, lower bound` = bound_line_style,
                   `Graduate, upper bound` = bound_line_style),
      `custom-range-y` = paste(profile_y_range, collapse = ","),
      `custom-ticks-y` = paste(seq(profile_y_range[1L], profile_y_range[2L],
                                   by = 10), collapse = ","),
      `y-grid-format` = "0",
      `number-format` = "0.0",
      `label-colors` = TRUE
    ),
    published = FALSE
  ),
  file.path(path_datawrapper, "age_profiles_bachelors_graduate.json"),
  auto_unbox = TRUE, pretty = TRUE
)

# 3) Imputation gap by the earnings decile of the cell (60 cells, six per
#    decile): the gap in percent with its 95 percent bounds
imputation_chart <- decile_gaps |>
  mutate(pct_low = 100 * (exp(gap_log - 1.96 * std_error) - 1),
         pct_high = 100 * (exp(gap_log + 1.96 * std_error) - 1))
write_csv(
  tibble(`Earnings decile of cell` = imputation_chart$cell_decile,
         `Imputed minus reported` = round(imputation_chart$gap_pct, 1L),
         `Lower bound` = round(imputation_chart$pct_low, 1L),
         `Upper bound` = round(imputation_chart$pct_high, 1L)),
  file.path(path_datawrapper, "imputation_gap_by_cell_decile.csv")
)
imputation_y_range <- c(10 * floor(min(imputation_chart$pct_low) / 10),
                        10 * ceiling(max(imputation_chart$pct_high) / 10))
jsonlite::write_json(
  list(
    figure_key = "empirical_problems_imputation_gap_by_cell_decile",
    chart_type = "d3-lines",
    data_file = "imputation_gap_by_cell_decile.csv",
    title = "Imputation understates earnings more in higher-earning cells",
    description = paste(
      "Percent difference between imputed and reported annual earnings of",
      "comparable workers, by earnings decile of the degree-by-field cell,",
      "with 95% confidence intervals"
    ),
    notes = paste(
      "Note: The native wage sample of Borjas (2026), ACS 2012–2024",
      "excluding 2020. Its 60 degree-by-field cells are ranked by average",
      "reported earnings and split into tenths of six cells. Workers with",
      "imputed and reported earnings are compared within the same cell",
      "and year, holding fixed what the Census Bureau matches donors on",
      "(occupation, sex, age, weeks, and hours worked), with person",
      "weights; standard errors clustered by cell."
    ),
    source_name = source_line,
    text_status = "AI-drafted for author review",
    visualize = list(
      `custom-colors` = list(`Imputed minus reported` = color_blue,
                             `Lower bound` = color_blue,
                             `Upper bound` = color_blue),
      `custom-area-fills` = list(
        list(from = "Lower bound", to = "Upper bound", color = color_blue,
             opacity = 0.2)
      ),
      lines = list(`Lower bound` = bound_line_style,
                   `Upper bound` = bound_line_style),
      `custom-range-y` = paste(imputation_y_range, collapse = ","),
      `custom-ticks-y` = paste(seq(imputation_y_range[1L],
                                   imputation_y_range[2L], by = 10),
                               collapse = ","),
      `y-grid-format` = "0",
      `number-format` = "0.0",
      `label-colors` = TRUE
    ),
    published = FALSE
  ),
  file.path(path_datawrapper, "imputation_gap_by_cell_decile.json"),
  auto_unbox = TRUE, pretty = TRUE
)

# 4) Share of each exposure group's sample dropped by the $590,000
#    ceiling, by year, 60 cells (the draft's chart)
for (cells_choice in "60 cells") {
  cells_number <- if_else(cells_choice == "60 cells", "60", "30")
  group_size <- if_else(cells_choice == "60 cells", "20", "10")
  cap_chart <- cap_removed_share |>
    filter(cells == cells_choice) |>
    mutate(series = recode(exposure_group, "1 Low" = "Low exposure",
                           "2 Medium" = "Medium exposure",
                           "3 High" = "High exposure"),
           pct_removed = round(pct_removed, 1L)) |>
    select(Year = YEAR, series, pct_removed) |>
    pivot_wider(names_from = series, values_from = pct_removed) |>
    select(Year, `High exposure`, `Medium exposure`, `Low exposure`) |>
    arrange(Year)
  stopifnot(nrow(cap_chart) == 12L, !anyNA(cap_chart))
  cap_file <- paste0("cap_removed_share_", cells_number, "_cells")
  write_csv(cap_chart, file.path(path_datawrapper, paste0(cap_file, ".csv")))
  cap_y_max <- 0.5 * ceiling(max(select(cap_chart, -Year)) / 0.5)
  jsonlite::write_json(
    list(
      figure_key = paste0("empirical_problems_", cap_file),
      chart_type = "d3-lines",
      data_file = paste0(cap_file, ".csv"),
      title = paste("Borjas's earnings cap removes more high earners in",
                    "later years, and far more in the high-exposure group"),
      description = paste("Share of each exposure group's native wage",
                          "sample dropped by the $590,000 real earnings",
                          "cap, by year"),
      notes = paste0(
        "Note: Native private for-profit wage and salary workers ages ",
        "21–50 ",
        if_else(cells_choice == "60 cells",
                "with at least a bachelor's degree",
                "with a bachelor's or master's degree"),
        ", earning at least $10,000 (2025 dollars, CPI-U), with person ",
        "weights. The cap is the paper's upper bound on annual earnings, ",
        "$590,000 in 2025 dollars, which the paper describes as about the ",
        "99th percentile in 2022–2024. The paper's ", cells_number,
        " education-by-field cells are split into three groups of ",
        group_size, " by the 2012–2024 rise in temporary workers per ",
        "native. There is no 2020 one-year ACS."
      ),
      source_name = paste("IPUMS, 2012–2024 1-year American Community",
                          "Survey microdata."),
      source_url = "https://usa.ipums.org/usa/",
      text_status = "AI-drafted for author review",
      visualize = list(
        `custom-colors` = list(`High exposure` = color_vermillion,
                               `Medium exposure` = color_blue,
                               `Low exposure` = color_black),
        `custom-range-y` = paste(c(0, cap_y_max), collapse = ","),
        `custom-ticks-y` = paste(seq(0, cap_y_max, by = 0.5),
                                 collapse = ","),
        `y-grid-format` = "0.0",
        `number-format` = "0.0",
        `label-colors` = TRUE
      ),
      values_source = paste0(
        "output/tables/02_empirical_problems/",
        "03_cap_removed_share_by_group_year.csv (", cells_choice, ")"
      ),
      published = FALSE
    ),
    file.path(path_datawrapper, paste0(cap_file, ".json")),
    auto_unbox = TRUE, pretty = TRUE
  )
}

message("Done. Tables are in ", path_tables,
        "; Datawrapper files in its datawrapper folder")
