# 05 Two-Step vs One-Stage Regression -- the draft's statement that
#   Borjas's two-step regression (equations 1a and 1b) gives nearly the
#   same coefficient as a one-step, person-level regression with the same
#   variables and fixed effects
# Author - Jiaxin He

rm(list = ls())
options(scipen = 999)
set.seed(42)

# Section map
#   1-2   Packages and paths
#   3     The paper's native wage sample and cell-year shock
#   4     Two-step and one-stage estimates, for each estimator and cell set
#
# The two models (paper notation: w = earnings, X = male indicator, age
# fixed effects, and work-location fixed effects; pi = the shock):
#   A  Two-step (the paper). (1a) log w on X and cell-year fixed effects,
#      person weights -> one effect per cell-year. (1b) those effects on pi
#      with year-education, year-field, and cell fixed effects, weighted by
#      each cell-year's summed person weights, clustered by cell.
#   B  One stage. log w on pi, X, and the (1b) fixed effects, all at the
#      person level, person weights, clustered by cell.
# Standard errors use the paper's convention (fixed effects not counted in
# the small-sample factor); both levels cluster by the same cells.
# Inputs: the ACS checkpoint, CPI-U, and the shock panel and Table 4 of
# "01 Replicate Borjas.R". Output: output/tables/05_two_step_vs_one_stage/.

################################################################################
###                             1. Load packages                             ###
################################################################################

# 1) Attach the packages this script uses
library(dplyr)
library(readr)
library(stringr)
library(fixest)

################################################################################
###                               2. Set paths                               ###
################################################################################

# 1) Stop unless this script sits at this path inside the project
here::i_am("code/05 Two-Step vs One-Stage Regression.R")

path_processed <- here::here("data", "processed")
path_replication_tables <- here::here("output", "tables",
                                      "01_replicate_borjas")
path_tables <- here::here("output", "tables", "05_two_step_vs_one_stage")
dir.create(path_tables, recursive = TRUE, showWarnings = FALSE)

################################################################################
###        3. The paper's native wage sample and cell-year shock             ###
################################################################################

# 1) College graduates aged 21-50, 2012-2024, and the CPI-U factor
acs <- readRDS(file.path(path_processed, "acs_college_age21_50_v3.rds")) |>
  filter(YEAR >= 2012L)
cpi_u_annual <- read_csv(
  file.path(path_processed, "cpi_u_annual_fred.csv"),
  col_types = cols(YEAR = col_integer(), cpi_u = col_double())
) |>
  mutate(to_2025_dollars = cpi_u[YEAR == 2025L] / cpi_u)

# 2) The paper's 60 cells, as in "01 Replicate Borjas.R", Section 5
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
    cell_id = paste(education_level, field_names[field_number], sep = " | ")
  )
stopifnot(!anyNA(acs$field_number))

# 3) The paper's native wage sample (natives in private for-profit wage and
#    salary jobs, place of work in the U.S. or none, $10,000 to $590,000 in
#    2025 dollars), with the shock and instruments of its cell-year
cell_year_panel <- readRDS(file.path(path_processed,
                                     "nber_shock_panels.rds")) |>
  filter(definition == "Baseline", YEAR >= 2012L) |>
  select(cell_id, YEAR, shock, ipeds_instrument, acs_instrument)
wage_sample <- acs |>
  left_join(select(cpi_u_annual, YEAR, to_2025_dollars), by = "YEAR",
            relationship = "many-to-one") |>
  mutate(earnings_real = if_else(INCWAGE > 0L & INCWAGE < 999998L,
                                 as.numeric(INCWAGE), NA_real_) *
           to_2025_dollars) |>
  filter(CITIZEN %in% c(0L, 1L), CLASSWKRD == 22L, PWSTATE2 < 72L,
         !is.na(earnings_real), earnings_real >= 10000,
         earnings_real <= 590000) |>
  transmute(
    YEAR, PERWT, AGE, cell_id,
    cell_year = paste(cell_id, YEAR, sep = " @ "),
    education_year = paste(education_level, YEAR),
    field_year = paste(field_number, YEAR),
    baseline_flag = EDUCD %in% c(101L, 114L),
    work_location = case_when(
      !is.na(PWMET23) & PWMET23 > 0L ~ paste("metro", PWMET23),
      PWSTATE2 > 0L ~ paste("state", PWSTATE2),
      .default = paste("state", STATEFIP)
    ),
    log_earnings = log(earnings_real),
    male_flag = SEX == 1L
  ) |>
  inner_join(cell_year_panel, by = c("cell_id", "YEAR"),
             relationship = "many-to-one", unmatched = c("error", "drop"))
rm(acs)
invisible(gc())
stopifnot(nrow(wage_sample) == 1981006L,
          sum(wage_sample$baseline_flag) == 1840425L)

################################################################################
###   4. Two-step and one-stage estimates, for each estimator and cell set   ###
################################################################################

# 1) For each set of cells and each way of estimating the shock's effect
#    (OLS, and IV with the IPEDS or ACS instrument), models A and B
shock_estimators <- c("OLS" = "shock",
                      "IPEDS shift-share IV" = "ipeds_instrument",
                      "ACS shift-share IV" = "acs_instrument")
results <- list()
for (cells in c("30 cells (baseline)", "60 cells")) {
  model_data <- filter(wage_sample, cells == "60 cells" | baseline_flag)

  # Step (1a): the cell-year effects, net of X
  first_step <- feols(
    log_earnings ~ male_flag | AGE + work_location + cell_year,
    data = model_data, weights = ~PERWT, notes = FALSE
  )
  cell_year_effects <- fixef(first_step)$cell_year
  cell_year_data <- model_data |>
    group_by(cell_id, YEAR, cell_year, education_year, field_year, shock,
             ipeds_instrument, acs_instrument) |>
    summarise(weight = sum(PERWT), .groups = "drop") |>
    mutate(effect = unname(cell_year_effects[cell_year]))

  for (estimator in names(shock_estimators)) {
    # The right-hand side for the shock: OLS, or IV with an instrument
    shock_part <- if (estimator == "OLS") {
      "| education_year + field_year + cell_id"
    } else {
      paste("| education_year + field_year + cell_id | shock ~",
            shock_estimators[[estimator]])
    }
    shock_term <- if (estimator == "OLS") "shock" else "1"
    shock_name <- if (estimator == "OLS") "shock" else "fit_shock"

    # A) Two-step: step (1b) on the cell-year effects
    two_step_model <- feols(
      as.formula(paste("effect ~", shock_term, shock_part)),
      data = cell_year_data, weights = ~weight, cluster = ~cell_id,
      ssc = ssc(fixef.K = "none"), notes = FALSE
    )
    # B) One stage: everything at the person level
    one_stage_model <- feols(
      as.formula(paste("log_earnings ~", shock_term,
                       "+ male_flag | AGE + work_location +",
                       str_remove(shock_part, "^\\| "))),
      data = model_data, weights = ~PERWT, cluster = ~cell_id,
      ssc = ssc(fixef.K = "none"), notes = FALSE
    )
    for (model_name in c("A Two-step (paper)", "B One stage")) {
      fitted_model <- if (model_name == "A Two-step (paper)") {
        two_step_model
      } else {
        one_stage_model
      }
      results[[length(results) + 1L]] <- tibble(
        cells = cells, estimator = estimator, model = model_name,
        observations = nobs(fitted_model),
        estimate = coef(fitted_model)[[shock_name]],
        std_error = se(fitted_model)[[shock_name]],
        p_value = pvalue(fitted_model)[[shock_name]]
      )
    }
  }
  message("Done: ", cells)
}
results <- bind_rows(results) |>
  group_by(cells, estimator) |>
  mutate(difference_from_two_step =
           estimate - estimate[model == "A Two-step (paper)"]) |>
  ungroup()
write_csv(results, file.path(path_tables, "01_two_step_vs_one_stage.csv"))

# 2) Check: model A reproduces script 01's Table 4 rows B1 and A1
replication_estimates <- read_csv(
  file.path(path_replication_tables, "02_table4_vs_paper.csv"),
  col_types = cols(table_row = col_character(), estimator = col_character(),
                   .default = col_double())
) |>
  filter(str_detect(table_row, "Table 4 (A1|B1)")) |>
  transmute(cells = if_else(str_detect(table_row, "B1"),
                            "30 cells (baseline)", "60 cells"),
            estimator, replication_estimate = estimate)
check_a <- results |>
  filter(model == "A Two-step (paper)") |>
  inner_join(replication_estimates, by = c("cells", "estimator"),
             relationship = "one-to-one")
stopifnot(nrow(check_a) == 6L,
          max(abs(check_a$estimate - check_a$replication_estimate)) < 1e-6)
message("Done. Table is in ", path_tables)
