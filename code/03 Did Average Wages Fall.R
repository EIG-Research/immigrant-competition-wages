# 03 Did Average Wages Fall -- the draft's section "Did average wages
#   actually fall?" and the 30-cell charts of its Appendix 1: earnings by
#   exposure group, as in Borjas's Figure 1 and with the draft's
#   corrections, measured from 2012 and from 2009
# Author - Jiaxin He

rm(list = ls())
options(scipen = 999)
set.seed(42)

# Section map
#   1-2   Packages and paths
#   3     Inputs: price indexes, ACS people, the paper's 60 cells
#   4     Native wage sample and exposure groups
#   5     Panels A-D (the draft's four charts) and the age-only panel
#   6     The high-exposure group's lead, year by year, from 2009
#   7     Datawrapper files (Panels A-D, 60 and 30 cells)
# Input from "01 Replicate Borjas.R" (run it first): the exposure groups.
# Outputs go to output/tables/03_average_wages/.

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
here::i_am("code/03 Did Average Wages Fall.R")

path_processed <- here::here("data", "processed")
path_replication_tables <- here::here("output", "tables",
                                      "01_replicate_borjas")
path_tables <- here::here("output", "tables", "03_average_wages")
path_datawrapper <- file.path(path_tables, "datawrapper")
dir.create(path_datawrapper, recursive = TRUE, showWarnings = FALSE)

# 2) The paper's bounds on annual earnings, in 2025 dollars (footnote 17)
earnings_floor <- 10000
earnings_cap <- 590000

################################################################################
###                                3. Inputs                                 ###
################################################################################

# 1) CPI-U annual averages (FRED CPIAUCNS) and the factor to 2025 dollars,
#    the deflator that reproduces the paper's Table 3; and the chained
#    CPI-U (FRED SUUR0000SA0), used only in the corrected panels (B and
#    D); script 01 downloads both files
cpi_u_annual <- read_csv(
  file.path(path_processed, "cpi_u_annual_fred.csv"),
  col_types = cols(YEAR = col_integer(), cpi_u = col_double())
) |>
  mutate(to_2025_dollars = cpi_u[YEAR == 2025L] / cpi_u)
chained_cpi_annual <- read_csv(
  file.path(path_processed, "c_cpi_u_annual_fred.csv"),
  col_types = cols(YEAR = col_integer(), chained_cpi = col_double())
) |>
  mutate(to_2025_chained = chained_cpi[YEAR == 2025L] / chained_cpi)

# 2) College graduates aged 21-50, ACS 2009-2024 (2020 is not in the
#    extract; 2009-2011 are used only in Sections 4-5), with the paper's 60
#    cells as in "01 Replicate Borjas.R", Section 5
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
acs <- readRDS(file.path(path_processed, "acs_college_age21_50_v3.rds")) |>
  filter(INCWAGE > 0L, INCWAGE < 999998L) |>
  select(YEAR, PERWT, AGE, CITIZEN, EDUCD, DEGFIELD, DEGFIELDD, CLASSWKRD,
         INCWAGE, PWSTATE2, SCHOOL, EMPSTAT, QINCWAGE) |>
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

# 3) Real earnings in 2025 dollars (CPI-U)
acs <- acs |>
  left_join(select(cpi_u_annual, YEAR, to_2025_dollars), by = "YEAR",
            relationship = "many-to-one") |>
  mutate(earnings_real = INCWAGE * to_2025_dollars)
stopifnot(!anyNA(acs$to_2025_dollars))

# 4) Exposure groups (thirds of the 60 cells and of the 30 bachelor's and
#    master's cells, by the 2012-2024 rise in the shock), from script 01
exposure_groups <- read_csv(
  file.path(path_replication_tables,
            "01_cells_shock_and_exposure_groups.csv"),
  col_types = cols(cell_id = col_character(),
                   exposure_group_60 = col_character(),
                   exposure_group_30 = col_character(),
                   .default = col_guess())
) |>
  select(cell_id, exposure_group_60, exposure_group_30)
stopifnot(nrow(exposure_groups) == 60L)

################################################################################
###               4. Native wage sample and exposure groups                  ###
################################################################################

# 1) Native wage sample, 2009-2024, before the cap: natives (CITIZEN 0-1)
#    in private for-profit wage and salary jobs earning at least $10,000
#    (2025 dollars, CPI-U), place of work in the 50 states or DC or none
#    (replication guide, section 4). The $10,000 floor stays on CPI-U
#    dollars in every panel. Flags for Panels B and D: enrolled in school, not
#    employed in the survey week, Census-imputed wage; and log earnings
#    deflated by the chained CPI-U.
panel_sample <- acs |>
  filter(CITIZEN %in% c(0L, 1L), CLASSWKRD == 22L, PWSTATE2 < 72L,
         earnings_real >= earnings_floor) |>
  left_join(exposure_groups, by = "cell_id", relationship = "many-to-one") |>
  left_join(select(chained_cpi_annual, YEAR, to_2025_chained), by = "YEAR",
            relationship = "many-to-one") |>
  transmute(
    YEAR, PERWT, AGE, education_level, cell_id, exposure_group_60,
    exposure_group_30,
    baseline_flag = EDUCD %in% c(101L, 114L),
    below_cap_flag = earnings_real <= earnings_cap,
    log_earnings = log(earnings_real),
    log_earnings_chained = log(INCWAGE * to_2025_chained),
    corrected_sample_flag = SCHOOL != 2L & EMPSTAT == 1L & QINCWAGE == 0L
  )
stopifnot(sum(panel_sample$YEAR >= 2012L & panel_sample$below_cap_flag) ==
            1981006L)

# 2) Two groupings of cells, stacked: thirds of all 60 cells (the paper's
#    Figure 1, Panels A-B) and thirds of the 30 baseline cells (Panels C-D)
grouped_sample <- bind_rows(
  panel_sample |>
    mutate(cells = "60 cells", exposure_group = exposure_group_60),
  panel_sample |>
    filter(baseline_flag) |>
    mutate(cells = "30 cells (baseline)", exposure_group = exposure_group_30)
) |>
  mutate(group_year = paste(exposure_group, YEAR))
rm(panel_sample)
invisible(gc())

################################################################################
###      5. Panels A-D (the draft's four charts) and the age-only panel      ###
################################################################################

# 1) The draft's four charts, and one panel whose number the draft cites
#    but does not chart:
#    A  the paper's Figure 1 (Panel B for 60 cells, Panel D for 30 cells):
#       mean log earnings, $10,000 to $590,000, CPI-U, minus the group's
#       2012 value, x 100
#    B  all corrections, from 2012: adjusted for single year of age x
#       education level (log earnings on group-by-year dummies with age x
#       education level fixed effects, person weights; a group's path is
#       its year coefficients minus its base-year coefficient, x 100); no
#       $590,000 cap (the $10,000 floor stays); without people enrolled in
#       school, not employed in the survey week, or with Census-imputed
#       earnings; earnings deflated by the chained CPI-U
#    C  the paper's Figure 1 method (as A) from 2009, minus the group's
#       2009 value
#    D  all corrections (as B) from 2009, indexed to 2009
#    age_only_2012  A adjusted for age x education level only (cap kept;
#                   draft p. 10: the age correction alone takes the high
#                   exposure group's 2012-2024 change from -6.9 to -0.9,
#                   60 cells)
panel_specs <- tibble(
  panel = c("A", "B", "C", "D", "age_only_2012"),
  cap_flag = c(TRUE, FALSE, TRUE, FALSE, TRUE),
  age_adjusted_flag = c(FALSE, TRUE, FALSE, TRUE, TRUE),
  base_year = c(2012L, 2012L, 2009L, 2009L, 2012L),
  corrections_flag = c(FALSE, TRUE, FALSE, TRUE, FALSE)
)
panels <- list()
for (cell_grouping in c("60 cells", "30 cells (baseline)")) {
  for (panel_row in seq_len(nrow(panel_specs))) {
    panel_spec <- panel_specs[panel_row, ]
    # Who is in the panel, and which earnings measure
    panel_data <- grouped_sample |>
      filter(cells == cell_grouping, YEAR >= panel_spec$base_year,
             below_cap_flag | !panel_spec$cap_flag,
             corrected_sample_flag | !panel_spec$corrections_flag)
    if (panel_spec$corrections_flag) {
      panel_data <- mutate(panel_data, outcome = log_earnings_chained)
    } else {
      panel_data <- mutate(panel_data, outcome = log_earnings)
    }
    # Each group's path: raw means, or age x education adjusted
    if (panel_spec$age_adjusted_flag) {
      reference_dummy <- paste("1 Low", panel_spec$base_year)
      adjusted_model <- feols(
        as.formula(paste0('outcome ~ i(group_year, ref = "', reference_dummy,
                          '") | AGE^education_level')),
        data = panel_data, weights = ~PERWT, notes = FALSE
      )
      group_year_values <- tibble(
        group_year = c(str_remove(names(coef(adjusted_model)),
                                  "^group_year::"), reference_dummy),
        value = c(unname(coef(adjusted_model)), 0)
      ) |>
        mutate(exposure_group = str_remove(group_year, " [0-9]{4}$"),
               YEAR = as.integer(str_extract(group_year, "[0-9]{4}$")))
    } else {
      group_year_values <- panel_data |>
        group_by(exposure_group, YEAR) |>
        summarise(value = weighted.mean(outcome, PERWT), .groups = "drop")
    }
    panels[[length(panels) + 1L]] <- group_year_values |>
      group_by(exposure_group) |>
      mutate(change = 100 * (value - value[YEAR == panel_spec$base_year])) |>
      ungroup() |>
      transmute(cells = cell_grouping, panel = panel_spec$panel,
                exposure_group, YEAR, change)
  }
  message("Panels done: ", cell_grouping)
}
panels <- bind_rows(panels) |> arrange(cells, panel, exposure_group, YEAR)
write_csv(panels, file.path(path_tables, "01_panels.csv"))
rm(grouped_sample, panel_data, adjusted_model, group_year_values)
invisible(gc())

# 2) Check: Panel A reproduces the paper's Table 3 change in log earnings,
#    2012-2024 (x 100, one decimal): low 5.8, medium -1.1, high -6.9
panel_a_2024 <- panels |>
  filter(panel == "A", cells == "60 cells", YEAR == 2024L) |>
  arrange(exposure_group)
stopifnot(identical(round(panel_a_2024$change, 1L), c(5.8, -1.1, -6.9)))

# 3) High minus low exposure in every panel and year (draft pp. 10 and 21:
#    with all corrections the 2024 gap closes by 83.6 percent in 60 cells
#    and 78.0 percent in 30 cells, Panel B against Panel A)
panel_gaps <- panels |>
  pivot_wider(names_from = exposure_group, values_from = change) |>
  mutate(high_minus_low = `3 High` - `1 Low`)
write_csv(panel_gaps, file.path(path_tables, "02_panel_gaps.csv"))

################################################################################
###      6. The high-exposure group's lead, year by year, from 2009          ###
################################################################################

# 1) The draft's claims about the 2009 base (p. 11), year by year in
#    Panels C and D: the high-exposure group's lead over the low- and
#    medium-exposure groups. In 60 cells, without the corrections (Panel
#    C), high is level with or ahead of low through 2016 (behind by under
#    1 point in 2010 and 2015), behind low from 2017, and behind medium
#    from 2018; with them (Panel D), high is ahead of low in every year but
#    2010 and level with medium in 2024 (-0.01 points).
years_high_ahead <- panels |>
  filter(panel %in% c("C", "D"), YEAR > 2009L) |>
  pivot_wider(names_from = exposure_group, values_from = change) |>
  transmute(cells, panel, YEAR,
            high_minus_low = `3 High` - `1 Low`,
            high_minus_medium = `3 High` - `2 Medium`) |>
  arrange(cells, panel, YEAR)
write_csv(years_high_ahead,
          file.path(path_tables, "03_high_lead_by_year_panels_c_d.csv"))

################################################################################
###                          7. Datawrapper files                            ###
################################################################################

# Chart titles, descriptions, and notes are AI-drafted for the author's
# review (EIG policy allows AI-drafted chart text). Nothing is published.
group_labels <- c("1 Low" = "Low exposure", "2 Medium" = "Medium exposure",
                  "3 High" = "High exposure")

# 1) Panels A-D, one line chart per panel and grouping of cells: change by
#    year, one column per exposure group. All four panels of a grouping
#    share one y-axis range so they can be compared side by side.
panel_titles <- c(
  "A" = "Borjas's Figure 1 replicated",
  "B" = "With all corrections",
  "C" = "Borjas's Figure 1 method, measured from 2009",
  "D" = "With all corrections, measured from 2009"
)
correction_text <- paste(
  "Adjusted for single year of age × degree level (log earnings regressed",
  "on group × year indicators with age × degree level fixed effects; each",
  "line is the group's year coefficients minus its base-year",
  "coefficient); natives earning more than $590,000 kept (the $10,000",
  "floor stays); people enrolled in school, not employed in the survey",
  "week, or with Census-imputed wages dropped; earnings deflated by the",
  "chained CPI-U instead of the CPI-U (the $10,000 floor stays in CPI-U",
  "dollars)."
)
panel_notes <- c(
  "A" = paste("Mean log earnings of natives earning $10,000 to $590,000,",
              "minus the group's 2012 value."),
  "B" = paste("All corrections:", correction_text),
  "C" = paste("Mean log earnings of natives earning $10,000 to $590,000,",
              "minus the group's 2009 value."),
  "D" = paste("All corrections:", correction_text)
)
# High-contrast series colors (Okabe-Ito colorblind-safe set: vermillion,
# blue, black)
group_colors <- c("High exposure" = "#D55E00",
                  "Medium exposure" = "#0072B2",
                  "Low exposure" = "#000000")
for (cell_grouping in c("60 cells", "30 cells (baseline)")) {
  file_tag <- if_else(cell_grouping == "60 cells", "60_cells", "30_cells")
  grouping_panels <- filter(panels, cells == cell_grouping,
                            panel %in% names(panel_titles))
  # Shared y-axis: the panels' range, widened to multiples of 5
  y_range <- c(5 * floor(min(grouping_panels$change) / 5),
               5 * ceiling(max(grouping_panels$change) / 5))
  cells_text <- if_else(
    cell_grouping == "60 cells",
    paste("The paper's 60 education-field cells (four degree levels × 15",
          "fields) are split into thirds of 20 by the 2012–2024 rise in",
          "temporary workers per native."),
    paste("The paper's 30 bachelor's and master's cells (its baseline) are",
          "split into thirds of 10 by the 2012–2024 rise in temporary",
          "workers per native.")
  )
  for (panel_letter in names(panel_titles)) {
    chart_key <- paste0("panel_", tolower(panel_letter), "_", file_tag)
    base_year <- if_else(panel_letter %in% c("C", "D"), 2009L, 2012L)
    grouping_panels |>
      filter(panel == panel_letter) |>
      # adding 0 turns a rounded -0 into 0
      mutate(exposure_group = group_labels[exposure_group],
             change = round(change, 1L) + 0) |>
      select(Year = YEAR, exposure_group, change) |>
      pivot_wider(names_from = exposure_group, values_from = change) |>
      arrange(Year) |>
      select(Year, `High exposure`, `Medium exposure`, `Low exposure`) |>
      write_csv(file.path(path_datawrapper, paste0(chart_key, ".csv")))
    panel_title <- panel_titles[[panel_letter]]
    # The paper's figure panel: 1B for 60 cells, 1D for 30 cells
    panel_title <- str_replace(
      panel_title, "Figure 1",
      paste0("Figure 1", if_else(cell_grouping == "60 cells", "B", "D"))
    )
    jsonlite::write_json(
      list(
        figure_key = chart_key,
        chart_type = "d3-lines",
        data_file = paste0(chart_key, ".csv"),
        title = paste0("Panel ", panel_letter, ". ", panel_title),
        description = paste0(
          "Change in ",
          if_else(panel_letter %in% c("A", "C"), "mean log",
                  "age- and degree-adjusted log"),
          " real annual earnings since ", base_year,
          ", × 100 (about percent), by exposure group"
        ),
        notes = paste(
          "Note: Native private for-profit wage and salary workers ages",
          "21–50 with at least a bachelor's degree, earning at least",
          "$10,000 (2025 dollars, CPI-U), place of work in the 50 states",
          "and DC or none, person weights.", panel_notes[[panel_letter]],
          cells_text, "There is no 2020 one-year ACS."
        ),
        source_name = paste("Author's analysis of U.S. Census Bureau",
                            "American Community Survey data from IPUMS USA,",
                            paste0(base_year, "–2024.")),
        text_status = "AI-drafted for author review",
        values_source = paste0("output/tables/03_average_wages/",
                               "01_panels.csv (Panel ", panel_letter,
                               ", ", cell_grouping, ")"),
        visualize = list(
          `custom-colors` = as.list(group_colors),
          `custom-range-y` = paste(y_range, collapse = ","),
          `y-grid-format` = "0",
          `number-format` = "0.0",
          `label-colors` = TRUE
        ),
        published = FALSE
      ),
      file.path(path_datawrapper, paste0(chart_key, ".json")),
      auto_unbox = TRUE, pretty = TRUE
    )
  }
}

message("Done. Tables are in ", path_tables,
        "; Datawrapper files in its datawrapper folder")
