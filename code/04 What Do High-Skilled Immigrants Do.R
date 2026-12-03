# 04 What Do High-Skilled Immigrants Do -- the draft's section "What do
#   high-skilled immigrants do?": the ten cells with the largest 2024
#   supply shock and what their native workers earn, native employment
#   growth by exposure group, and the growth facts the section cites
# Author - Jiaxin He

rm(list = ls())
options(scipen = 999)
set.seed(42)

# Section map
#   1-2   Packages and paths
#   3     The paper's 60 cells and their 2024 supply shock
#   4     Native college graduates in the preferred sample: the 2024
#         sample, growth by exposure group, and growth facts
#   5     ACS 2024 natives at every education level
#   6     Median earnings by cell and its place among all natives
#   7     Datawrapper table: the ten most exposed cells
#   8     Datawrapper chart: native employment by exposure group, 2012-2024
# Inputs: the ACS checkpoint acs_college_age21_50_v3.rds; the cells, 2024
# shock, and likely temporary workers from "01 Replicate Borjas.R" (run it
# first), with the 2024 file of every education level it caches; the
# CPI-U file; and the computer/IT master's facts of "02 Empirical
# Problems.R" (a check). Outputs go to
# output/tables/04_high_skilled_immigrants/.
#
# Every native count and earnings figure here uses our preferred sample,
# the same rules as script 02's computer/IT facts: natives (CITIZEN 0-1)
# aged 21-50 in private for-profit wage and salary jobs (CLASSWKRD 22),
# employed in the survey week (EMPSTAT 1), not enrolled in school (SCHOOL
# not 2), with a place of work in the 50 states or DC or none (PWSTATE2
# below 72), earning at least $10,000 in 2025 dollars (CPI-U), with no
# upper earnings limit. Census-imputed earnings are kept. The likely
# temporary workers and the supply shock are the paper's (script 01).

################################################################################
###                             1. Load packages                             ###
################################################################################

# 1) Attach the packages this script uses
library(dplyr)
library(tidyr)
library(readr)
library(stringr)

################################################################################
###                               2. Set paths                               ###
################################################################################

# 1) Stop unless this script sits at this path inside the project
here::i_am("code/04 What Do High-Skilled Immigrants Do.R")

path_processed <- here::here("data", "processed")
path_replication_tables <- here::here("output", "tables",
                                      "01_replicate_borjas")
path_tables <- here::here("output", "tables",
                          "04_high_skilled_immigrants")
path_datawrapper <- file.path(path_tables, "datawrapper")
dir.create(path_datawrapper, recursive = TRUE, showWarnings = FALSE)

# The earnings floor, in 2025 dollars (the paper's floor, footnote 17; the
# preferred sample has no ceiling)
earnings_floor <- 10000

################################################################################
###          3. The paper's 60 cells and their 2024 supply shock             ###
################################################################################

# 1) From the main NBER script: each cell's 2024 shock (likely temporary
#    workers in 2024 per native wage and salary worker in 2010), ranked
#    among the 60 cells
cell_shocks <- read_csv(
  file.path(path_replication_tables,
            "01_cells_shock_and_exposure_groups.csv"),
  col_types = cols(cell_id = col_character(),
                   exposure_group_60 = col_character(),
                   exposure_group_30 = col_character(),
                   bachelors_masters_flag = col_logical(),
                   .default = col_double())
) |>
  transmute(cell_id, shock_2024, native_workers_2010,
            shock_rank = as.integer(rank(-shock_2024,
                                         ties.method = "first")))
stopifnot(nrow(cell_shocks) == 60L)

# 2) Likely temporary workers in each cell in 2024, from the main script's
#    checkpoint (the paper's baseline definition); check that they give the
#    same shock
temporary_2024 <- readRDS(
  file.path(path_processed, "nber_likely_temporary_people.rds")
) |>
  filter(YEAR == 2024L) |>
  count(cell_id, wt = PERWT, name = "temporary_workers_2024")
cell_shocks <- cell_shocks |>
  left_join(temporary_2024, by = "cell_id", relationship = "one-to-one")
stopifnot(max(abs(cell_shocks$temporary_workers_2024 /
                    cell_shocks$native_workers_2010 -
                    cell_shocks$shock_2024)) < 1e-10)

################################################################################
###        4. Native college graduates: earnings, employment, growth         ###
################################################################################

# 1) College graduates aged 21-50 and the CPI-U factor to 2025 dollars
acs <- readRDS(file.path(path_processed, "acs_college_age21_50_v3.rds"))
cpi_u_annual <- read_csv(
  file.path(path_processed, "cpi_u_annual_fred.csv"),
  col_types = cols(YEAR = col_integer(), cpi_u = col_double())
) |>
  mutate(to_2025_dollars = cpi_u[YEAR == 2025L] / cpi_u)
to_2025_dollars_from_2024 <-
  cpi_u_annual$to_2025_dollars[cpi_u_annual$YEAR == 2024L]

# 2) The paper's 60 cells: four education levels x 15 fields (Table B3),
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
    cell_id = paste(education_level, field_names[field_number], sep = " | ")
  )
stopifnot(!anyNA(acs$field_number))

# 3) The preferred sample of native college graduates, 2012-2024 (rules
#    in the header)
college_natives <- acs |>
  filter(YEAR >= 2012L) |>
  left_join(select(cpi_u_annual, YEAR, to_2025_dollars), by = "YEAR",
            relationship = "many-to-one") |>
  filter(CITIZEN %in% c(0L, 1L), CLASSWKRD == 22L, EMPSTAT == 1L,
         SCHOOL != 2L, PWSTATE2 < 72L, INCWAGE > 0L, INCWAGE < 999998L) |>
  mutate(earnings_real = INCWAGE * to_2025_dollars) |>
  filter(earnings_real >= earnings_floor)
stopifnot(!anyNA(college_natives$earnings_real))

# 4) The 2024 sample, for the earnings table
college_natives_2024 <- college_natives |>
  filter(YEAR == 2024L) |>
  select(cell_id, PERWT, earnings_real)

# 5) Native workers by exposure group, 2012-2024 (draft p. 14: the number
#    of native college graduates, its percent growth, and the growth in the
#    high- and low-exposure groups), weighted by PERWT. Exposure groups are
#    the paper's three groups of 20 among the 60 cells.
exposure_groups_60 <- read_csv(
  file.path(path_replication_tables,
            "01_cells_shock_and_exposure_groups.csv"),
  col_types = cols_only(cell_id = col_character(),
                        exposure_group_60 = col_character())
)
stopifnot(nrow(exposure_groups_60) == 60L)
natives_by_cell_year <- college_natives |>
  group_by(cell_id, YEAR) |>
  summarise(native_workers = sum(PERWT), .groups = "drop") |>
  left_join(exposure_groups_60, by = "cell_id",
            relationship = "many-to-one", unmatched = "error")
stopifnot(n_distinct(natives_by_cell_year$cell_id) == 60L)
native_employment_by_group <- bind_rows(
  natives_by_cell_year,
  mutate(natives_by_cell_year, exposure_group_60 = "All groups")
) |>
  group_by(exposure_group_60, YEAR) |>
  summarise(native_workers = sum(native_workers), .groups = "drop") |>
  group_by(exposure_group_60) |>
  mutate(pct_change_since_2012 =
           100 * (native_workers / native_workers[YEAR == 2012L] - 1)) |>
  ungroup()
write_csv(native_employment_by_group,
          file.path(path_tables, "01_native_employment_by_group.csv"))

# 6) Growth facts cited in the draft (p. 14), 2012 to 2024: natives in
#    doctoral mechanical/industrial engineering and in master's computer/IT
#    (preferred sample), and likely temporary workers in master's
#    computer/IT (the paper's definition, script 01)
temporary_by_cell_year <- readRDS(
  file.path(path_processed, "nber_likely_temporary_people.rds")
) |>
  filter(YEAR %in% c(2012L, 2024L)) |>
  count(cell_id, YEAR, wt = PERWT, name = "workers") |>
  mutate(group = "Likely temporary workers")
growth_facts <- bind_rows(
  natives_by_cell_year |>
    filter(YEAR %in% c(2012L, 2024L)) |>
    transmute(cell_id, YEAR, workers = native_workers,
              group = "Natives, preferred sample"),
  temporary_by_cell_year
) |>
  filter(cell_id %in% c("4 Doctorate | 03 Mechanical/Industrial Eng.",
                        "2 Masters | 01 Computer/IT/Data Science")) |>
  pivot_wider(names_from = YEAR, values_from = workers,
              names_prefix = "workers_") |>
  mutate(change_2012_2024 = workers_2024 - workers_2012,
         pct_change_2012_2024 = 100 * (workers_2024 / workers_2012 - 1))
write_csv(growth_facts, file.path(path_tables, "02_growth_facts.csv"))

# 7) Check: the computer/IT master's native counts equal script 02's
computer_masters_check <- read_csv(
  here::here("output", "tables", "02_empirical_problems",
             "04_computer_masters_facts.csv"),
  col_types = cols(group = col_character(), YEAR = col_integer(),
                   .default = col_double())
) |>
  filter(group == "Master's in computer/IT") |>
  arrange(YEAR)
computer_masters_here <- growth_facts |>
  filter(group == "Natives, preferred sample",
         cell_id == "2 Masters | 01 Computer/IT/Data Science")
stopifnot(
  nrow(computer_masters_check) == 2L,
  abs(computer_masters_check$workers_weighted[1L] -
        computer_masters_here$workers_2012) < 1e-6,
  abs(computer_masters_check$workers_weighted[2L] -
        computer_masters_here$workers_2024) < 1e-6
)

rm(acs, college_natives)
invisible(gc())

################################################################################
###          5. ACS 2024 natives at every education level                    ###
################################################################################

# 1) People aged 21-50 in 2024 at every education level, cached by
#    script 01 from the raw extract
acs_all_education <- readRDS(
  file.path(path_processed, "acs_all_education_2024_age21_50_v2.rds")
)

# 2) All native workers at every education level in the preferred sample
#    (the comparison group)
all_natives_2024 <- acs_all_education |>
  filter(CITIZEN %in% c(0L, 1L), CLASSWKRD == 22L, EMPSTAT == 1L,
         SCHOOL != 2L, PWSTATE2 < 72L, INCWAGE > 0L, INCWAGE < 999998L) |>
  mutate(earnings_real = INCWAGE * to_2025_dollars_from_2024) |>
  filter(earnings_real >= earnings_floor) |>
  select(PERWT, earnings_real)
rm(acs_all_education)

################################################################################
###     6. Median earnings by cell and its place among all natives           ###
################################################################################

# 1) The weighted median of all native workers in the sample (first value at
#    which the cumulative weight reaches half), each cell's weighted median,
#    where the cell's median falls among all native workers (the weighted
#    percent earning it or less), and its ratio to the overall median
#    (draft p. 13: PhDs in mechanical and industrial engineering, median
#    $141,631, the 90th percentile, 2.5 times the overall median of
#    $56,447; PhDs in electrical and computer engineering, median $164,210)
comparison_group <- all_natives_2024 |>
  arrange(earnings_real) |>
  mutate(cumulative_share = cumsum(PERWT) / sum(PERWT))
overall_median <- comparison_group$earnings_real[
  which(comparison_group$cumulative_share >= 0.5)[1L]
]
cell_table <- college_natives_2024 |>
  arrange(cell_id, earnings_real) |>
  group_by(cell_id) |>
  summarise(
    native_respondents = n(),
    native_workers = sum(PERWT),
    median_earnings = earnings_real[
      which(cumsum(PERWT) >= 0.5 * sum(PERWT))[1L]
    ],
    .groups = "drop"
  ) |>
  rowwise() |>
  mutate(
    pct_earning_same_or_less = 100 * sum(
      comparison_group$PERWT[comparison_group$earnings_real <=
                               median_earnings]
    ) / sum(comparison_group$PERWT)
  ) |>
  ungroup() |>
  mutate(ratio_to_overall_median = median_earnings / overall_median,
         overall_median = overall_median,
         comparison_respondents = nrow(comparison_group)) |>
  left_join(cell_shocks, by = "cell_id", relationship = "one-to-one") |>
  arrange(shock_rank) |>
  relocate(shock_rank, cell_id, shock_2024)
stopifnot(nrow(cell_table) == 60L, !anyNA(cell_table$shock_2024))
write_csv(cell_table, file.path(path_tables, "03_earnings_by_cell_2024.csv"))

################################################################################
###            7. Datawrapper table: the ten most exposed cells              ###
################################################################################

# 1) The ten cells with the largest 2024 shock among all 60 cells. Numbers
#    stay numeric so Datawrapper can draw the bars and format the values.
degree_labels <- c(`1 Bachelors` = "Bachelor's", `2 Masters` = "Master's",
                   `3 Professional` = "Professional",
                   `4 Doctorate` = "Doctorate")
field_labels <- c(
  `01 Computer/IT/Data Science` = "computer science and IT",
  `02 Electrical/Computer Eng.` = "electrical and computer engineering",
  `03 Mechanical/Industrial Eng.` = "mechanical and industrial engineering",
  `04 Civil/Architectural Eng.` = "civil and architectural engineering",
  `05 Chemical/Biomedical/Materials Eng.` =
    "chemical, biomedical, and materials engineering",
  `06 Other/General Eng.` = "other engineering",
  `07 Mathematics/Statistics` = "mathematics and statistics",
  `08 Physical Sciences` = "physical sciences",
  `09 Biology/Life Sciences` = "biology and life sciences",
  `10 Health/Medical` = "health and medical",
  `11 Business/Finance/Accounting` = "business, finance, and accounting",
  `12 Economics` = "economics",
  `13 Social Sci./Psych./Policy/Law` =
    "social sciences, psychology, policy, and law",
  `14 Humanities/Comm./Educ./Design` =
    "humanities, communications, education, and design",
  `15 Agriculture/Environment/Other` = "agriculture, environment, and other"
)
median_column_name <- paste0(
  "Ratio to overall native median ($",
  format(round(overall_median), big.mark = ","), ")"
)
top_ten_table <- cell_table |>
  filter(shock_rank <= 10L) |>
  separate_wider_delim(cell_id, delim = " | ",
                       names = c("education_level", "field_name")) |>
  transmute(
    `Degree level and field of study` =
      paste0(degree_labels[education_level], ", ",
             field_labels[field_name]),
    `Supply shock, 2024 (temporary foreign workers per 2010 native worker)` =
      round(shock_2024, 2L),
    `Median earnings` = round(median_earnings),
    `Percentile among all native workers aged 21–50` =
      round(pct_earning_same_or_less),
    !!median_column_name := round(ratio_to_overall_median, 1L)
  )
stopifnot(nrow(top_ten_table) == 10L, !anyNA(top_ten_table))
write_csv(top_ten_table,
          file.path(path_datawrapper, "most_exposed_cells_earnings.csv"))

# 2) Settings. The title is the author's, from the draft; the description,
#    notes, source, and row labels are AI-drafted for the author's review.
#    The bar color is blue from the Okabe-Ito colorblind-safe set.
bar_hex <- "#0072B2"
jsonlite::write_json(
  list(
    figure_key = "high_skilled_immigrants_most_exposed_cells_earnings",
    chart_type = "tables",
    data_file = "most_exposed_cells_earnings.csv",
    title = paste("The natives most “exposed” to temporary foreign workers",
                  "are among the highest paid"),
    description = paste(
      "The ten cells with the largest 2024 supply shock among the paper’s",
      "60 degree × field cells (four degree levels × 15 fields) in Borjas",
      "(2026), and what native workers in them earn"
    ),
    notes = paste0(
      "Notes: Native-born wage and salary workers aged 21–50 in the ",
      "private for-profit sector, employed in the survey week, not enrolled ",
      "in school, working in the 50 states or DC, and earning at least ",
      "$10,000 in annual wage and salary income (2025 dollars, CPI-U), with ",
      "no upper earnings limit. Supply shock is the paper’s regressor: likely ",
      "temporary foreign workers in the cell (non-citizen college graduates ",
      "in wage and salary jobs who arrived at 18 or older, have been in the ",
      "U.S. 10 years or less, are not enrolled, and are not married to a ",
      "citizen) divided by the cell’s native wage and salary workers in ",
      "2010. Percentile and ratio compare the cell’s median to the earnings ",
      "of all native workers in the same sample at every education level ",
      "(n = ", format(nrow(comparison_group), big.mark = ","), ")."
    ),
    source_name = paste("IPUMS, 2024 1-year American Community Survey",
                        "microdata. Borjas (2026)."),
    text_status = paste("Title: the author's. Description, notes, source,",
                        "and row labels: AI-drafted for author review"),
    values_source = paste0("output/tables/04_high_skilled_immigrants/",
                           "03_earnings_by_cell_2024.csv"),
    column_formats = list(
      `Supply shock, 2024 (temporary foreign workers per 2010 native worker)` =
        "bar column, number format 0.00",
      `Median earnings` = "$0,0",
      `Percentile among all native workers aged 21–50` = "ordinal (90th)",
      ratio_column = "0.0 followed by ×"
    ),
    bar_color = bar_hex,
    published = FALSE
  ),
  file.path(path_datawrapper, "most_exposed_cells_earnings.json"),
  auto_unbox = TRUE, pretty = TRUE
)

################################################################################
###      8. Datawrapper chart: native employment by exposure group           ###
################################################################################

# 1) Percent change since 2012, one column per group (rows are years; no
#    2020 ACS)
employment_chart <- native_employment_by_group |>
  mutate(series = recode(exposure_group_60, "1 Low" = "Low exposure",
                         "2 Medium" = "Medium exposure",
                         "3 High" = "High exposure"),
         pct_change_since_2012 = round(pct_change_since_2012, 1L)) |>
  select(Year = YEAR, series, pct_change_since_2012) |>
  pivot_wider(names_from = series, values_from = pct_change_since_2012) |>
  select(Year, `Medium exposure`, `High exposure`, `All groups`,
         `Low exposure`) |>
  arrange(Year)
stopifnot(nrow(employment_chart) == 12L, !anyNA(employment_chart))
write_csv(employment_chart,
          file.path(path_datawrapper,
                    "native_employment_by_exposure_group.csv"))

# 2) Settings. The title is the author's, from the draft; the description
#    and notes follow the draft's chart and are AI-drafted for the author's
#    review. High-contrast colors from the Okabe-Ito colorblind-safe set
#    (vermillion, blue, black), and a dashed dark gray line for all groups.
line_hex <- c("#D55E00", "#0072B2", "#000000")  # high, medium, low
gray_hex <- "#666666"
employment_y_max <- 10 * ceiling(max(select(employment_chart, -Year)) / 10)
jsonlite::write_json(
  list(
    figure_key = "high_skilled_immigrants_native_employment_by_group",
    chart_type = "d3-lines",
    data_file = "native_employment_by_exposure_group.csv",
    title = paste("Native employment grew more in high-exposure degree cells",
                  "than in low-exposure ones from 2012 to 2024"),
    description = paste(
      "Native-born private for-profit wage and salary workers aged 21–50",
      "with a bachelor’s degree or higher, grouped by growth in the supply",
      "of temporary foreign workers in their degree-by-field cell; percent",
      "change since 2012"
    ),
    notes = paste(
      "Note: Natives aged 21–50 with a bachelor’s degree or more, in",
      "private for-profit wage and salary jobs, employed in the survey week,",
      "not enrolled in school, working in the 50 states or DC, and earning",
      "at least $10,000 a year (2025 dollars, CPI-U), with no upper earnings",
      "limit. Exposure groups follow Borjas (2026), Figure 1: the 60 cells",
      "are sorted by the 2012–2024 change in his shock measure, with 20",
      "cells in each group. Counts are weighted ACS estimates. 2020 data are",
      "omitted."
    ),
    source_name = paste("IPUMS, 2012–2024 1-year American Community Survey",
                        "microdata."),
    text_status = paste("Title: the author's. Description and notes:",
                        "AI-drafted for author review"),
    values_source = paste0("output/tables/04_high_skilled_immigrants/",
                           "01_native_employment_by_group.csv"),
    visualize = list(
      `custom-colors` = list(`High exposure` = line_hex[1L],
                             `Medium exposure` = line_hex[2L],
                             `Low exposure` = line_hex[3L],
                             `All groups` = gray_hex),
      lines = list(`All groups` = list(dash = "style3")),  # dashed
      `custom-range-y` = paste(c(0, employment_y_max), collapse = ","),
      `custom-ticks-y` = paste(seq(0, employment_y_max, by = 10),
                               collapse = ","),
      `y-grid-format` = "0",
      `number-format` = "0.0",
      `label-colors` = TRUE
    ),
    published = FALSE
  ),
  file.path(path_datawrapper, "native_employment_by_exposure_group.json"),
  auto_unbox = TRUE, pretty = TRUE
)
message("Done. Tables are in ", path_tables)
