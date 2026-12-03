# 01 Replicate Borjas -- replicate the sample, skill cells, supply shock,
#   instruments, and regressions of Table 4 (rows A1, A2, B1, B2, and the
#   extended-sector rows D1, D2) of Borjas, NBER Working Paper 36014, and
#   save the inputs the other scripts read
# Author - Jiaxin He

rm(list = ls())
options(scipen = 999)
set.seed(42)

# Section map
#   1-2   Packages and paths
#   3     ACS data: college checkpoint, three added variables, married to
#         a citizen, and all education levels in 2024 (for scripts 02, 04)
#   4     Price deflators: CPI-U and chained CPI-U (FRED)
#   5     Person-level variables (60 skill cells, likely temporary workers)
#   6     Supply shock, exposure groups, and the ACS shift-share instrument
#   7     IPEDS shift-share instrument (IPEDS Completions, 2010 NSCG)
#   8     Acceptance tests against the paper, and the person checkpoint
#   9     First step (equation 1a): cell-year effects
#   10    Second step (equation 1b) with the wild cluster bootstrap: Table 4
#         rows A1, A2, B1, B2, D1, D2
#   11    Table 4 next to the paper's published values
#
# Outputs (output/tables/01_replicate_borjas/):
#   01_cells_shock_and_exposure_groups.csv  the 60 cells, their shock in
#     2012 and 2024, and the exposure groups (read by scripts 02-04)
#   02_table4_vs_paper.csv  the 18 estimates (six rows x OLS and two IVs)
#     with bootstrap p-values, next to the paper's (read by scripts 02, 05,
#     06; each keeps the rows it needs)
#
# Checkpoints (data/processed/):
#   nber_shock_panels, nber_cell_year_effects, nber_likely_temporary_people;
#
# Caches read from the raw extract:
#   acs_college_added_variables, acs_college_married_to_citizen_relate,
#   acs_all_education_2024_age21_50_v2, and ipeds_nonresident_degrees; and
#   the two deflator files downloaded from FRED (cpi_u_annual_fred.csv,
#   c_cpi_u_annual_fred.csv).
#
# Sample rules follow records/specs/w36014_replication_guide.md, developed
# by Adam Ozimek
# Where this script departs from the guide, the comment at that step says so.

################################################################################
###                             1. Load packages                             ###
################################################################################

# 1) Attach the packages this script uses
library(ipumsr)
library(dplyr)
library(tidyr)
library(readr)
library(fixest)


################################################################################
###                               2. Set paths                               ###
################################################################################

# 1) Stop unless this script sits at this path inside the project
here::i_am("code/01 Replicate Borjas.R")

# Raw extract usa_00114 (ACS 2009-2024 without 2020, all persons)
path_acs_ddi <- here::here("data", "raw", "ACS", "usa_00114.xml")
path_processed <- here::here("data", "processed")
path_relate_flags <- file.path(path_processed,
                               "acs_college_married_to_citizen_relate.rds")
path_tables <- here::here("output", "tables", "01_replicate_borjas")
dir.create(path_tables, recursive = TRUE, showWarnings = FALSE)

# 2) The college graduates checkpoint, built from the raw extract on the
#    first run (section 3)
path_acs_checkpoint <- file.path(path_processed,
                                 "acs_college_age21_50_v3.rds")

# 3) Deflator files, downloaded from FRED on the first run (section 4)
path_cpi_cache <- file.path(path_processed, "cpi_u_annual_fred.csv")
path_chained_cpi <- file.path(path_processed, "c_cpi_u_annual_fred.csv")

# 4) File this script builds from the raw extract on its first run
path_added_variables <- file.path(path_processed,
                                  "acs_college_added_variables.rds")

# 5) Inputs for the IPEDS shift-share instrument
path_ipeds <- here::here("data", "raw", "IPEDS", "Full Files")
path_ipeds_degrees <- file.path(path_processed,
                                "ipeds_nonresident_degrees.rds")
path_cip_crosswalk <- here::here("data", "raw", "CIP",
                                 "crosswalk_handout.xlsx")
path_nscg_2010_data <- here::here("data", "raw", "NSCG", "pcg10",
                                  "EPCG10.DAT")
path_nscg_2010_layout <- here::here("data", "raw", "NSCG", "pcg10",
                                    "LAYOUTPCG10.TXT")

################################################################################
###                               3. ACS data                                ###
################################################################################

# 1) College graduates aged 21-50 (EDUCD 101 bachelor's, 114 master's, 115
#    professional, 116 doctorate), ACS 2009-2024 without 2020. The first run
#    reads the raw extract in 2-million-row chunks (a few minutes) and
#    saves the checkpoint; later runs load it. The checkpoint was first built
#    from extract usa_00112, the predecessor of usa_00114; building it from
#    usa_00114 gives the same 6,009,396 people and identical values on every
#    variable kept here (checked 2026-11-24).
if (!file.exists(path_acs_checkpoint)) {
  message("Building the ACS checkpoint from usa_00114.dat (a few minutes)")
  acs_vars_kept <- c(
    "YEAR", "SERIAL", "PERNUM", "PERWT", "STATEFIP", "MET2023", "SPLOC",
    "SEX", "AGE", "MARST", "BPL", "CITIZEN", "YRIMMIG", "SCHOOL", "EDUCD",
    "DEGFIELD", "DEGFIELDD", "EMPSTAT", "CLASSWKR", "CLASSWKRD", "WKSWORK2",
    "UHRSWORK", "INCWAGE", "PWSTATE2", "PWMET23", "CITIZEN_SP", "OCCSOC",
    "OCC2010", "INDNAICS", "MIGRATE1", "MIGPLAC1", "PWMET13", "TRANWORK",
    "MIGMET23", "QINCWAGE", "QCITIZEN", "QYRIMM", "QDEGFIELD", "QUHRSWOR",
    "QWKSWORK2"
  )
  acs_college <- read_ipums_micro_chunked(
    read_ipums_ddi(path_acs_ddi),
    callback = IpumsDataFrameCallback$new(
      function(acs_chunk, chunk_position) {
        acs_chunk |>
          zap_labels() |>
          filter(EDUCD %in% c(101L, 114L, 115L, 116L), AGE >= 21L,
                 AGE <= 50L)
      }
    ),
    chunk_size = 2000000L,
    vars = all_of(acs_vars_kept),
    verbose = FALSE
  ) |>
    mutate(across(-c(PERWT, OCCSOC, INDNAICS), as.integer),
           OCCSOC = trimws(OCCSOC),
           INDNAICS = trimws(INDNAICS))
  saveRDS(acs_college, path_acs_checkpoint)
  arrow::write_parquet(
    acs_college,
    file.path(path_processed, "acs_college_age21_50_v3.parquet")
  )
} else {
  acs_college <- readRDS(path_acs_checkpoint)
}
message("Loaded ACS college graduates aged 21-50: ", nrow(acs_college),
        " rows")

# 2) Three variables the checkpoint lacks, read once from the raw extract
#    (48 million people, about a minute) and cached: detailed country of
#    birth (BPLD, for the ACS instrument), years in the U.S. (YRSUSA1, for
#    the likely temporary definition), and 1990 industry (IND1990, for the
#    college and university employers of Table 4 Panel D), for college
#    graduates aged 21-50
if (!file.exists(path_added_variables)) {
  message("Reading usa_00114.dat for BPLD, YRSUSA1, and IND1990 (about a ",
          "minute)")
  added_pieces <- read_ipums_micro_chunked(
    read_ipums_ddi(path_acs_ddi),
    callback = IpumsListCallback$new(
      function(acs_chunk, chunk_position) {
        acs_chunk |>
          zap_labels() |>
          mutate(across(-PERWT, as.integer)) |>
          filter(EDUCD %in% c(101L, 114L, 115L, 116L), AGE >= 21L,
                 AGE <= 50L) |>
          select(YEAR, SERIAL, PERNUM, BPLD, YRSUSA1, IND1990)
      }
    ),
    chunk_size = 2000000L,
    vars = c("YEAR", "SERIAL", "PERNUM", "PERWT", "AGE", "EDUCD", "BPLD",
             "YRSUSA1", "IND1990"),
    verbose = FALSE
  )
  added_variables <- bind_rows(added_pieces)
  rm(added_pieces)
  saveRDS(added_variables, path_added_variables)
  arrow::write_parquet(
    added_variables,
    file.path(path_processed, "acs_college_added_variables.parquet")
  )
} else {
  added_variables <- readRDS(path_added_variables)
}

# 3) Attach the added variables to the checkpoint, one row to one row
stopifnot(nrow(added_variables) == nrow(acs_college))
acs_college <- acs_college |>
  left_join(added_variables, by = c("YEAR", "SERIAL", "PERNUM"),
            relationship = "one-to-one", unmatched = "error")
rm(added_variables)
message("Added BPLD, YRSUSA1, and IND1990 to ", nrow(acs_college), " rows")
stopifnot(nrow(acs_college) == 6009396L)

# 4) "Married to a U.S. citizen": the person is the householder (RELATE 1)
#    or the householder's spouse (RELATE 2), and the other member of that
#    pair is a citizen (CITIZEN 0-2).
#    Spouse pointers (SPLOC, CITIZEN_SP, MARST) are not used.
#
#    Each chunk of usa_00114 keeps householders and spouses, plus the
#    checkpoint's population (college graduates aged 21-50) to check that
#    the two extracts hold the same people; a household split across two
#    chunks is rejoined after the chunks are combined. Cached after the
#    first read (about 6 minutes).
if (!file.exists(path_relate_flags)) {
  message("Reading RELATE from usa_00114.dat (about 6 minutes)")
  relate_pieces <- read_ipums_micro_chunked(
    read_ipums_ddi(path_acs_ddi),
    callback = IpumsListCallback$new(
      function(relate_chunk, chunk_position) {
        relate_chunk <- relate_chunk |>
          zap_labels() |>
          mutate(across(everything(), as.integer))
        list(
          couple_members = relate_chunk |>
            filter(RELATE %in% c(1L, 2L)) |>
            select(YEAR, SERIAL, PERNUM, RELATE, CITIZEN),
          college_people = relate_chunk |>
            filter(EDUCD %in% c(101L, 114L, 115L, 116L), AGE >= 21L,
                   AGE <= 50L) |>
            select(YEAR, SERIAL, PERNUM, AGE_114 = AGE)
        )
      }
    ),
    chunk_size = 2000000L,
    vars = c("YEAR", "SERIAL", "PERNUM", "RELATE", "CITIZEN", "EDUCD", "AGE"),
    verbose = FALSE
  )
  couple_members <- bind_rows(lapply(relate_pieces, `[[`, "couple_members"))
  college_people <- bind_rows(lapply(relate_pieces, `[[`, "college_people"))
  rm(relate_pieces)

  # Citizenship of each household's householder and of its spouse (the
  # first spouse record if there were ever two)
  householders <- couple_members |>
    filter(RELATE == 1L) |>
    distinct(YEAR, SERIAL, .keep_all = TRUE) |>
    select(YEAR, SERIAL, householder_citizen = CITIZEN)
  spouses <- couple_members |>
    filter(RELATE == 2L) |>
    distinct(YEAR, SERIAL, .keep_all = TRUE) |>
    select(YEAR, SERIAL, spouse_citizen = CITIZEN)
  married_to_citizen <- couple_members |>
    left_join(householders, by = c("YEAR", "SERIAL"),
              relationship = "many-to-one") |>
    left_join(spouses, by = c("YEAR", "SERIAL"),
              relationship = "many-to-one") |>
    mutate(partner_citizen = if_else(RELATE == 1L, spouse_citizen,
                                     householder_citizen)) |>
    filter(!is.na(partner_citizen), partner_citizen %in% 0L:2L) |>
    select(YEAR, SERIAL, PERNUM)

  # One row per college graduate aged 21-50 in usa_00114
  relate_flags <- college_people |>
    left_join(mutate(married_to_citizen, married_to_citizen_flag = TRUE),
              by = c("YEAR", "SERIAL", "PERNUM"),
              relationship = "one-to-one") |>
    mutate(married_to_citizen_flag = coalesce(married_to_citizen_flag,
                                              FALSE))
  saveRDS(relate_flags, path_relate_flags)
  arrow::write_parquet(
    relate_flags,
    file.path(path_processed, "acs_college_married_to_citizen_relate.parquet")
  )
  rm(couple_members, college_people, householders, spouses,
     married_to_citizen)
}

# The two extracts must hold the same people, with the same ages
relate_flags <- readRDS(path_relate_flags)
stopifnot(nrow(relate_flags) == nrow(acs_college))
acs_college <- acs_college |>
  left_join(relate_flags, by = c("YEAR", "SERIAL", "PERNUM"),
            relationship = "one-to-one", unmatched = "error")
stopifnot(all(acs_college$AGE == acs_college$AGE_114))
acs_college <- select(acs_college, -AGE_114)
rm(relate_flags)

# 5) People aged 21-50 in 2024 at every education level (the comparison
#    groups of scripts 02 and 04; the college checkpoint has no one without
#    a bachelor's degree), read once from the raw extract in 2-million-row
#    chunks and cached. Its college graduates must be the checkpoint's 2024
#    rows.
path_all_education <- file.path(path_processed,
                                "acs_all_education_2024_age21_50_v2.rds")
if (!file.exists(path_all_education)) {
  message("Reading 2024 from usa_00114.dat (about a minute)")
  acs_all_education <- read_ipums_micro_chunked(
    read_ipums_ddi(path_acs_ddi),
    callback = IpumsDataFrameCallback$new(
      function(acs_chunk, chunk_position) {
        acs_chunk |>
          zap_labels() |>
          filter(YEAR == 2024L, AGE >= 21L, AGE <= 50L)
      }
    ),
    chunk_size = 2000000L,
    vars = all_of(c("YEAR", "PERWT", "AGE", "CITIZEN", "EMPSTAT",
                    "CLASSWKRD", "SCHOOL", "INCWAGE", "EDUCD", "PWSTATE2")),
    verbose = FALSE
  ) |>
    mutate(across(-PERWT, as.integer))
  saveRDS(acs_all_education, path_all_education)
  arrow::write_parquet(
    acs_all_education,
    file.path(path_processed, "acs_all_education_2024_age21_50_v2.parquet")
  )
}
acs_all_education <- readRDS(path_all_education)
stopifnot(sum(acs_all_education$EDUCD %in% c(101L, 114L, 115L, 116L)) ==
            sum(acs_college$YEAR == 2024L))
rm(acs_all_education)

################################################################################
###                           4. Price deflators                             ###
################################################################################

# 1) Annual averages, 2006-2025, downloaded from FRED once and then read from
#    data/processed: CPI-U (series CPIAUCNS) and chained CPI-U (series
#    SUUR0000SA0, used by script 03's corrected panels). A download needs
#    the fredr package and a FRED API key in the FRED_API_KEY environment
#    variable. BLS revises the latest months of the chained index until
#    they are final, so a new download can differ slightly in 2024-2025.
if (!file.exists(path_cpi_cache)) {
  fredr::fredr(series_id = "CPIAUCNS",
               observation_start = as.Date("2006-01-01"),
               observation_end = as.Date("2025-12-31"),
               frequency = "a", aggregation_method = "avg") |>
    transmute(YEAR = as.integer(format(date, "%Y")), cpi_u = value) |>
    write_csv(path_cpi_cache)
  message("Downloaded CPI-U from FRED to ", path_cpi_cache)
}
if (!file.exists(path_chained_cpi)) {
  fredr::fredr(series_id = "SUUR0000SA0",
               observation_start = as.Date("2006-01-01"),
               observation_end = as.Date("2025-12-31"),
               frequency = "a", aggregation_method = "avg") |>
    transmute(YEAR = as.integer(format(date, "%Y")), chained_cpi = value) |>
    write_csv(path_chained_cpi)
  message("Downloaded chained CPI-U from FRED to ", path_chained_cpi)
}

# 2) Factor converting each year's dollars to 2025 dollars with CPI-U. The
#    paper reports 2025 dollars without naming its deflator; CPI-U
#    reproduces its Table 3.
cpi_u_annual <- read_csv(
  path_cpi_cache,
  col_types = cols(YEAR = col_integer(), cpi_u = col_double())
) |>
  mutate(to_2025_dollars = cpi_u[YEAR == 2025L] / cpi_u)
stopifnot(all(2009:2025 %in% cpi_u_annual$YEAR),
          !anyNA(cpi_u_annual$cpi_u))
chained_cpi_check <- read_csv(
  path_chained_cpi,
  col_types = cols(YEAR = col_integer(), chained_cpi = col_double())
)
stopifnot(all(2009:2025 %in% chained_cpi_check$YEAR),
          !anyNA(chained_cpi_check$chained_cpi))

################################################################################
###                        5. Person-level variables                         ###
################################################################################

# 1) The paper's 15 fields of degree (Table 2)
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

# 2) Four education levels, 15 fields, and 60 skill cells. Fields follow
#    Table B3: detailed DEGFIELDD exceptions first, then the general DEGFIELD
#    code. Three codes missing from Table B3 are placed with similar degrees:
#    4003 Neuroscience with Biology, 4008 General Science with Physical
#    Sciences, and general code 58 (2009 only) with Other Engineering.
acs_college <- acs_college |>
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
    cell_id = paste(education_level, field_name, sep = " | "),
    # Baseline cells: bachelor's and master's degrees (30 of the 60)
    bachelors_masters_flag = EDUCD %in% c(101L, 114L),
    # Science and engineering fields: fields 1-9 of Table 2
    science_engineering_flag = field_number <= 9L
  )
stopifnot(!anyNA(acs_college$field_number),
          !anyNA(acs_college$education_level))

# 3) Nativity, sector, place, and pay
#    - natives: U.S.-born or born abroad to American parents (CITIZEN 0-1)
#    - wage and salary job (guide section 2): employed in the survey week
#      in a private for-profit, private nonprofit, federal, state, or local
#      government job (CLASSWKRD 22, 23, 25, 27, 28); armed forces and
#      unpaid family workers are not counted
#    - place of work in the 50 states or DC (PWSTATE2 below 72; 0 = no
#      place of work is kept). Applied to the foreign counts, the 2010
#      natives, and the wage samples (guide section 4)
#    - extended sector (Table 4 Panel D): private for-profit or nonprofit
#      (CLASSWKRD 22, 23), or a government employer (24, 25, 27, 28) in
#      colleges and universities (IND1990 850), so public universities are
#      included and other government jobs are not
#    - work location: metro of work (2023 definitions), else state of work,
#      else state of residence. The last two share one code space, so people
#      with no place of work share a category with their state's non-metro
#      workers (guide section 8)
#    - earnings: wage and salary income in 2025 dollars; INCWAGE 999998 and
#      999999 are missing or not applicable
acs_college <- acs_college |>
  left_join(select(cpi_u_annual, YEAR, to_2025_dollars), by = "YEAR",
            relationship = "many-to-one") |>
  mutate(
    native_flag = CITIZEN %in% c(0L, 1L),
    male_flag = SEX == 1L,
    place_of_work_ok_flag = PWSTATE2 < 72L,
    employed_wage_salary_flag = EMPSTAT == 1L &
      CLASSWKRD %in% c(22L, 23L, 25L, 27L, 28L),
    private_for_profit_flag = CLASSWKRD == 22L,
    extended_sector_flag = CLASSWKRD %in% c(22L, 23L) |
      (CLASSWKRD %in% c(24L, 25L, 27L, 28L) & IND1990 == 850L),
    work_location = case_when(
      !is.na(PWMET23) & PWMET23 > 0L ~ paste("metro", PWMET23),
      PWSTATE2 > 0L ~ paste("state", PWSTATE2),
      .default = paste("state", STATEFIP)
    ),
    earnings_real = if_else(INCWAGE > 0L & INCWAGE < 999998L,
                            as.numeric(INCWAGE), NA_real_) * to_2025_dollars,
    log_annual_earnings = log(earnings_real)
  )
stopifnot(!anyNA(acs_college$to_2025_dollars))

# 4) Likely temporary high-skill worker (paper Section II; Table 1 Panel C):
#    a non-citizen college graduate aged 21-50 employed in a wage and salary
#    job with a place of work in the U.S. who (a) arrived at 18 or older,
#    (b) has been in the U.S. 10 years or less (YRSUSA1), (c) is not
#    enrolled, and (d) is not married to a U.S. citizen (the householder
#    couple rule from RELATE, Section 3 step 4). Steps 0-4 are the rows of
#    Table 1 Panel C; step 4 is the paper's definition.
acs_college <- acs_college |>
  mutate(
    years_in_us = YRSUSA1,
    age_at_arrival = AGE - years_in_us,
    temp_step0_flag = CITIZEN == 3L & employed_wage_salary_flag &
      place_of_work_ok_flag,
    temp_step1_flag = temp_step0_flag & !is.na(age_at_arrival) &
      age_at_arrival >= 18L,
    temp_step2_flag = temp_step1_flag & years_in_us <= 10L,
    temp_step3_flag = temp_step2_flag & SCHOOL == 1L,
    temp_step4_flag = temp_step3_flag & !married_to_citizen_flag
  )

################################################################################
###   6. Supply shock, exposure groups, and the ACS shift-share instrument   ###
################################################################################

# 1) The 60 cells and the years with field of degree (no 2020 ACS)
acs_years <- c(2009L:2019L, 2021L:2024L)
cell_list <- acs_college |>
  distinct(cell_id, education_level, field_number, field_name,
           bachelors_masters_flag, science_engineering_flag)
stopifnot(nrow(cell_list) == 60L)

# 2) Shock denominator: native college graduates aged 21-50 employed in
#    wage and salary jobs (any sector) with a place of work in the U.S. in
#    the cell in 2010, weighted by PERWT. The paper says 54 cells have 100
#    or more such respondents and the smallest has 47.
native_workers_2010 <- acs_college |>
  filter(YEAR == 2010L, native_flag, employed_wage_salary_flag,
         place_of_work_ok_flag) |>
  group_by(cell_id) |>
  summarise(native_workers_2010 = sum(PERWT), respondents_2010 = n(),
            .groups = "drop")
stopifnot(nrow(native_workers_2010) == 60L)

# 3) The shock (likely temporary workers per 2010 native) and the ACS
#    shift-share instrument (paper equations 2' and 3'):
#    a) keep the 20 countries of birth (BPLD) with the most temporary
#       workers in the pooled 2009-2011 ACS and pool the rest
#    b) share of each country's 2009-2011 temporary workers in each cell
#    c) each country's national total in year t, leaving out the cell's own
#       workers, allocated to the cell by the share
#    d) summed over countries and divided by the cell's 2010 natives
temporary_workers <- acs_college |>
  filter(temp_step4_flag) |>
  select(cell_id, YEAR, BPLD, PERWT)

top_countries <- temporary_workers |>
  filter(YEAR %in% 2009L:2011L) |>
  count(BPLD, wt = PERWT, name = "base_workers") |>
  slice_max(base_workers, n = 20L, with_ties = FALSE)
temporary_workers <- temporary_workers |>
  mutate(country = if_else(BPLD %in% top_countries$BPLD, BPLD, 0L))

base_shares <- temporary_workers |>
  filter(YEAR %in% 2009L:2011L) |>
  count(country, cell_id, wt = PERWT, name = "base_workers") |>
  group_by(country) |>
  mutate(country_share_in_cell = base_workers / sum(base_workers)) |>
  ungroup() |>
  select(country, cell_id, country_share_in_cell)

workers_by_country_cell_year <- temporary_workers |>
  count(country, cell_id, YEAR, wt = PERWT, name = "cell_workers")
workers_by_country_year <- temporary_workers |>
  count(country, YEAR, wt = PERWT, name = "country_workers")

acs_predicted_workers <- base_shares |>
  cross_join(tibble(YEAR = acs_years)) |>
  left_join(workers_by_country_year, by = c("country", "YEAR"),
            relationship = "many-to-one") |>
  left_join(workers_by_country_cell_year,
            by = c("country", "cell_id", "YEAR"),
            relationship = "one-to-one") |>
  mutate(predicted_workers = country_share_in_cell *
           (coalesce(country_workers, 0) - coalesce(cell_workers, 0))) |>
  group_by(cell_id, YEAR) |>
  summarise(predicted_workers = sum(predicted_workers), .groups = "drop")

cell_year_panel <- cell_list |>
  cross_join(tibble(YEAR = acs_years)) |>
  left_join(count(temporary_workers, cell_id, YEAR, wt = PERWT,
                  name = "temporary_workers"),
            by = c("cell_id", "YEAR"), relationship = "one-to-one") |>
  left_join(acs_predicted_workers, by = c("cell_id", "YEAR"),
            relationship = "one-to-one") |>
  left_join(native_workers_2010, by = "cell_id",
            relationship = "many-to-one", unmatched = "error") |>
  mutate(
    definition = "Baseline",
    temporary_workers = coalesce(temporary_workers, 0),
    shock = temporary_workers / native_workers_2010,
    acs_instrument = coalesce(predicted_workers, 0) / native_workers_2010
  )
stopifnot(nrow(cell_year_panel) == 60L * 15L, !anyNA(cell_year_panel$shock))
rm(temporary_workers, base_shares)

# 4) Exposure groups: cells ranked by the 2012-2024 increase in the shock
#    and split in three, among all 60 cells (groups of 20) and among the 30
#    bachelor's and master's cells (groups of 10)
cell_exposure <- cell_year_panel |>
  filter(YEAR %in% c(2012L, 2024L)) |>
  select(cell_id, bachelors_masters_flag, YEAR, shock) |>
  pivot_wider(names_from = YEAR, values_from = shock,
              names_prefix = "shock_") |>
  mutate(
    shock_increase = shock_2024 - shock_2012,
    rank_60 = rank(-shock_increase, ties.method = "first"),
    exposure_group_60 = case_when(rank_60 <= 20L ~ "3 High",
                                  rank_60 <= 40L ~ "2 Medium",
                                  .default = "1 Low")
  ) |>
  group_by(bachelors_masters_flag) |>
  mutate(rank_30 = rank(-shock_increase, ties.method = "first")) |>
  ungroup() |>
  mutate(exposure_group_30 = case_when(
    !bachelors_masters_flag ~ NA_character_,
    rank_30 <= 10L ~ "3 High",
    rank_30 <= 20L ~ "2 Medium",
    .default = "1 Low"
  ))
write_csv(
  cell_exposure |>
    left_join(native_workers_2010, by = "cell_id",
              relationship = "one-to-one"),
  file.path(path_tables, "01_cells_shock_and_exposure_groups.csv")
)

acs_college <- acs_college |>
  left_join(select(cell_exposure, cell_id, exposure_group_60,
                   exposure_group_30),
            by = "cell_id", relationship = "many-to-one")

################################################################################
###                     7. IPEDS shift-share instrument                      ###
################################################################################

# The instrument (paper equations 2-3 and Online Appendix C): for each cell,
#   stay rate x the cell's 2000-2004 share of degrees awarded to nonresident
#   aliens at its education level x the national number of such degrees in
#   the six most recent classes, divided by the cell's 2010 natives.

# 1) Degrees awarded to nonresident aliens, by class, CIP code, and award
#    level, from the IPEDS Completions files for 2000-2025 (first majors,
#    summed over institutions; the revised "_rv_" file where one exists,
#    listed one per class year below). The
#    variable names changed: CRACE01 + CRACE02 (men and women) through
#    2007, then CNRALM + CNRALW with their total CNRALT (2008 on). The code
#    reads CNRALT where a file has it, else CNRALM + CNRALW, else CRACE01 +
#    CRACE02. The first read takes about a minute and is cached.
if (!file.exists(path_ipeds_degrees)) {
  ipeds_files <- tibble(
    class_year = 2000L:2025L,
    path = file.path(path_ipeds, c(
      "c2000_a_data_stata.csv",
      "c2001_a_data_stata.csv",
      "c2002_a_data_stata.csv",
      "c2003_a_data_stata.csv",
      "c2004_a_rv_data_stata.csv",
      "c2005_a_rv_data_stata.csv",
      "c2006_a_rv_data_stata.csv",
      "c2007_a_rv_data_stata.csv",
      "c2008_a_rv_data_stata.csv",
      "c2009_a_rv_data_stata.csv",
      "c2010_a_rv_data_stata.csv",
      "c2011_a_rv_data_stata.csv",
      "c2012_a_rv_data_stata.csv",
      "c2013_a_rv_data_stata.csv",
      "c2014_a_rv_data_stata.csv",
      "c2015_a_rv_data_stata.csv",
      "c2016_a_rv_data_stata.csv",
      "c2017_a_rv_data_stata.csv",
      "c2018_a_rv_data_stata.csv",
      "c2019_a_rv_data_stata.csv",
      "c2020_a_rv_data_stata.csv",
      "c2021_a_rv_data_stata.csv",
      "c2022_a_rv_data_stata.csv",
      "c2023_a_RV_data_stata.csv",
      "c2024_a_rv_data_stata.csv",
      "c2025_a_data_stata.csv"
    ))
  )
  ipeds_missing <- ipeds_files$path[!file.exists(ipeds_files$path)]
  if (length(ipeds_missing) > 0L) {
    stop("IPEDS Completions files missing (unzip the .csv.zip files in ",
         "data/raw/IPEDS/Full Files first): ",
         paste(basename(ipeds_missing), collapse = ", "))
  }

  ipeds_degrees <- list()
  for (file_row in seq_len(nrow(ipeds_files))) {
    ipeds_file <- read_csv(ipeds_files$path[file_row],
                           col_types = cols(.default = col_character()),
                           name_repair = toupper, progress = FALSE)
    if (!"MAJORNUM" %in% names(ipeds_file)) {
      ipeds_file$MAJORNUM <- "1"
    }
    if ("CNRALT" %in% names(ipeds_file)) {
      ipeds_file$nonresident_degrees <- as.numeric(ipeds_file$CNRALT)
    } else if ("CNRALM" %in% names(ipeds_file)) {
      ipeds_file$nonresident_degrees <- as.numeric(ipeds_file$CNRALM) +
        as.numeric(ipeds_file$CNRALW)
    } else {
      ipeds_file$nonresident_degrees <- as.numeric(ipeds_file$CRACE01) +
        as.numeric(ipeds_file$CRACE02)
    }
    ipeds_degrees[[file_row]] <- ipeds_file |>
      filter(as.integer(MAJORNUM) == 1L) |>
      group_by(cip_raw = CIPCODE, award_level = as.integer(AWLEVEL)) |>
      summarise(degrees = sum(nonresident_degrees, na.rm = TRUE),
                .groups = "drop") |>
      mutate(class_year = ipeds_files$class_year[file_row])
  }
  ipeds_degrees <- bind_rows(ipeds_degrees)
  saveRDS(ipeds_degrees, path_ipeds_degrees)
  arrow::write_parquet(
    ipeds_degrees,
    file.path(path_processed, "ipeds_nonresident_degrees.parquet")
  )
  rm(ipeds_file)
} else {
  ipeds_degrees <- readRDS(path_ipeds_degrees)
}

# 2) Six-digit CIP code as text ("140901"). The files write it with a dot,
#    as a padded number, or as a number without its leading zero. One- and
#    two-digit codes are totals (99 = all fields) and are dropped. Award
#    levels: 5 bachelor's, 7 master's, 10 and 18 professional, and 9, 17,
#    and 19 doctorate.
ipeds_degrees <- ipeds_degrees |>
  filter(nchar(cip_raw) > 2L) |>
  mutate(
    cip6 = formatC(
      as.integer(round(as.numeric(cip_raw) *
                         if_else(grepl(".", cip_raw, fixed = TRUE), 10000, 1))),
      width = 6L, flag = "0"
    ),
    education_level = case_when(
      award_level == 5L ~ "1 Bachelors",
      award_level == 7L ~ "2 Masters",
      award_level %in% c(10L, 18L) ~ "3 Professional",
      award_level %in% c(9L, 17L, 19L) ~ "4 Doctorate"
    )
  ) |>
  filter(!is.na(education_level), substr(cip6, 1L, 2L) != "99")

# 3) Census Bureau crosswalk from CIP codes to ACS field-of-degree codes.
#    Its codes are the Census Bureau's internal 2009 codes; a second sheet
#    gives the 2010 public-use code of each internal code. Code 9999 means
#    the program has no ACS field (mainly law).
crosswalk_internal_codes <- readxl::read_excel(
  path_cip_crosswalk, sheet = "Crosswalk 2009-10", skip = 7L,
  col_names = c("pums_2009", "pums_2009_name", "internal_2009",
                "internal_2009_name", "pums_2010", "pums_2010_name",
                "internal_2010", "internal_2010_name"),
  col_types = "text"
) |>
  fill(pums_2010) |>
  filter(!is.na(internal_2009), !is.na(internal_2010)) |>
  transmute(internal_2009, DEGFIELDD = as.integer(pums_2010))
cip_crosswalk <- readxl::read_excel(
  path_cip_crosswalk, sheet = "CIP code by HHES code", skip = 2L,
  col_names = c("internal_2009", "cip_code", "auto_flag", "look_flag",
                "cip_title", "heading_flag"),
  col_types = "text"
) |>
  filter(is.na(heading_flag), !is.na(cip_code)) |>
  left_join(crosswalk_internal_codes, by = "internal_2009",
            relationship = "many-to-one") |>
  mutate(
    DEGFIELDD = if_else(internal_2009 == "9999", 9999L, DEGFIELDD),
    cip6 = formatC(as.integer(round(as.numeric(cip_code) * 10000)),
                   width = 6L, flag = "0")
  ) |>
  filter(!is.na(DEGFIELDD))

# 4) ACS code for each IPEDS CIP code: the six-digit match; if none, the
#    most common ACS code among the crosswalk's entries with the same first
#    four digits, then the same first two digits (paper Appendix C). The
#    15 fields then follow from the ACS code as in Section 5.
crosswalk_6_digit <- cip_crosswalk |>
  count(cip6, DEGFIELDD) |>
  group_by(cip6) |>
  slice_max(n, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  select(cip6, acs_code_6_digit = DEGFIELDD)
crosswalk_4_digit <- cip_crosswalk |>
  count(cip4 = substr(cip6, 1L, 4L), DEGFIELDD) |>
  group_by(cip4) |>
  slice_max(n, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  select(cip4, acs_code_4_digit = DEGFIELDD)
crosswalk_2_digit <- cip_crosswalk |>
  count(cip2 = substr(cip6, 1L, 2L), DEGFIELDD) |>
  group_by(cip2) |>
  slice_max(n, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  select(cip2, acs_code_2_digit = DEGFIELDD)

field_lookup <- acs_college |> distinct(DEGFIELD, DEGFIELDD, field_number)
ipeds_degrees <- ipeds_degrees |>
  mutate(cip4 = substr(cip6, 1L, 4L), cip2 = substr(cip6, 1L, 2L)) |>
  left_join(crosswalk_6_digit, by = "cip6", relationship = "many-to-one") |>
  left_join(crosswalk_4_digit, by = "cip4", relationship = "many-to-one") |>
  left_join(crosswalk_2_digit, by = "cip2", relationship = "many-to-one") |>
  mutate(
    match_level = case_when(!is.na(acs_code_6_digit) ~ "6 digits",
                            !is.na(acs_code_4_digit) ~ "4 digits",
                            !is.na(acs_code_2_digit) ~ "2 digits",
                            .default = "none"),
    DEGFIELDD = coalesce(acs_code_6_digit, acs_code_4_digit,
                         acs_code_2_digit),
    # CIP 30.9999, "Multi-/Interdisciplinary Studies, Other": the Census
    # file sends it to general science (ACS 5098). The paper's Table C1 is
    # reproduced only if it sits with interdisciplinary studies (ACS 4000).
    DEGFIELDD = if_else(cip6 == "309999", 4000L, DEGFIELDD)
  ) |>
  left_join(select(field_lookup, DEGFIELDD, field_number), by = "DEGFIELDD",
            relationship = "many-to-one")

# 5) Degrees by class and cell; programs with no ACS field are dropped
degrees_by_cell_class <- ipeds_degrees |>
  filter(!is.na(field_number)) |>
  mutate(cell_id = paste(education_level, field_names[field_number],
                         sep = " | ")) |>
  group_by(cell_id, education_level, field_number, class_year) |>
  summarise(degrees = sum(degrees), .groups = "drop")

# 6) Table C1: each cell's share of its education level's degrees in the
#    classes of 2000-2004 (the shares of equation 2)
base_shares <- degrees_by_cell_class |>
  filter(class_year %in% 2000L:2004L) |>
  group_by(cell_id, education_level, field_number) |>
  summarise(degrees_per_year = sum(degrees) / 5, .groups = "drop") |>
  group_by(education_level) |>
  mutate(base_share = degrees_per_year / sum(degrees_per_year)) |>
  ungroup()

# 7) National degrees by education level and class, and their sum over the
#    six most recent classes for each ACS year
national_degrees <- degrees_by_cell_class |>
  group_by(education_level, class_year) |>
  summarise(national_degrees = sum(degrees), .groups = "drop")
six_class_flows <- tibble(YEAR = acs_years) |>
  cross_join(national_degrees) |>
  filter(class_year >= YEAR - 5L, class_year <= YEAR) |>
  group_by(education_level, YEAR) |>
  summarise(six_class_degrees = sum(national_degrees),
            classes = n(), .groups = "drop")
stopifnot(all(six_class_flows$classes == 6L))

# 8) Stay rates from the 2010 NSCG (fixed-width file read with its layout):
#    weighted employed non-citizens whose highest degree is a U.S. degree
#    earned in 2000-2009, divided by the degrees awarded to nonresident
#    aliens in the cell in those years. Each of the NSCG's 31 minor field
#    groups of the highest degree goes to the field that holds most of its
#    graduates (paper Table B3).
nscg_layout_lines <- readLines(path_nscg_2010_layout)
nscg_layout_lines <- nscg_layout_lines[grepl("^[A-Z0-9_]+ +[0-9]{4} ",
                                             nscg_layout_lines)]
nscg_layout <- tibble(layout_line = strsplit(trimws(nscg_layout_lines),
                                             " +")) |>
  transmute(name = vapply(layout_line, `[`, character(1L), 1L),
            start = as.integer(vapply(layout_line, `[`, character(1L), 4L)),
            end = as.integer(vapply(layout_line, `[`, character(1L), 5L))) |>
  filter(name %in% c("CTZUSIN", "DGRDG", "HDACYR", "HDRGN", "LFSTAT",
                     "NDGMENG", "WTSURVY"))
stopifnot(nrow(nscg_layout) == 7L)
nscg_2010 <- read_fwf(
  path_nscg_2010_data,
  fwf_positions(nscg_layout$start, nscg_layout$end, nscg_layout$name),
  col_types = cols(.default = col_character())
)
nsf_group_to_field <- c(
  "11" = 1L, "12" = 7L, "21" = 15L, "22" = 9L, "23" = 15L, "31" = 8L,
  "32" = 8L, "33" = 8L, "34" = 8L, "41" = 12L, "42" = 13L, "43" = 13L,
  "44" = 13L, "45" = 13L, "51" = 6L, "52" = 5L, "53" = 4L, "54" = 2L,
  "55" = 3L, "56" = 3L, "57" = 5L, "61" = 10L, "62" = 14L, "63" = 3L,
  "64" = 4L, "71" = 11L, "72" = 14L, "73" = 13L, "74" = 11L, "75" = 14L,
  "76" = 14L
)
# Non-citizen (CTZUSIN "N"), employed (LFSTAT "1"), highest degree from a
# U.S. school (HDRGN "00") in academic years 2000-2009
nscg_stayers <- nscg_2010 |>
  filter(CTZUSIN == "N", LFSTAT == "1", HDRGN == "00",
         as.integer(HDACYR) %in% 2000L:2009L) |>
  mutate(
    education_level = case_when(DGRDG == "1" ~ "1 Bachelors",
                                DGRDG == "2" ~ "2 Masters",
                                DGRDG == "4" ~ "3 Professional",
                                DGRDG == "3" ~ "4 Doctorate"),
    field_number = unname(nsf_group_to_field[NDGMENG])
  )
stopifnot(!anyNA(nscg_stayers$field_number),
          !anyNA(nscg_stayers$education_level))
stayers_by_cell <- nscg_stayers |>
  group_by(education_level, field_number) |>
  summarise(stayers = sum(as.numeric(WTSURVY)), nscg_respondents = n(),
            .groups = "drop")

# 9) Each stay rate is a weighted average of the cell's own rate and the
#    rate of its education level, with weight n / (n + 20) on the cell's
#    own rate (n = NSCG respondents in the cell), capped at one
stay_rates <- degrees_by_cell_class |>
  filter(class_year %in% 2000L:2009L) |>
  group_by(cell_id, education_level, field_number) |>
  summarise(degrees_2000_2009 = sum(degrees), .groups = "drop") |>
  left_join(stayers_by_cell, by = c("education_level", "field_number"),
            relationship = "one-to-one") |>
  mutate(stayers = coalesce(stayers, 0),
         nscg_respondents = coalesce(nscg_respondents, 0L)) |>
  group_by(education_level) |>
  mutate(level_stay_rate = sum(stayers) / sum(degrees_2000_2009)) |>
  ungroup() |>
  mutate(
    own_stay_rate = stayers / degrees_2000_2009,
    own_weight = nscg_respondents / (nscg_respondents + 20),
    stay_rate = pmin(1, own_weight * own_stay_rate +
                       (1 - own_weight) * level_stay_rate)
  )

# 10) The instrument by cell and year. Cells with no nonresident degrees in
#     2000-2004 (most professional cells) get zero.
ipeds_instrument <- cell_list |>
  select(cell_id, education_level) |>
  cross_join(tibble(YEAR = acs_years)) |>
  left_join(select(base_shares, cell_id, base_share), by = "cell_id",
            relationship = "many-to-one") |>
  left_join(select(stay_rates, cell_id, stay_rate), by = "cell_id",
            relationship = "many-to-one") |>
  left_join(six_class_flows, by = c("education_level", "YEAR"),
            relationship = "many-to-one", unmatched = "error") |>
  left_join(native_workers_2010, by = "cell_id",
            relationship = "many-to-one", unmatched = "error") |>
  mutate(ipeds_instrument = coalesce(stay_rate * base_share, 0) *
           six_class_degrees / native_workers_2010) |>
  select(cell_id, YEAR, ipeds_instrument)

# 11) Attach the instrument to the cell-year panel
cell_year_panel <- cell_year_panel |>
  left_join(ipeds_instrument, by = c("cell_id", "YEAR"),
            relationship = "one-to-one", unmatched = "error")
instrument_correlation <- cor(
  cell_year_panel$ipeds_instrument[cell_year_panel$YEAR >= 2012L],
  cell_year_panel$acs_instrument[cell_year_panel$YEAR >= 2012L]
)
message("Correlation of the IPEDS and ACS instruments, 60 cells, 2012-2024: ",
        round(instrument_correlation, 3L), " (paper: 0.86)")

################################################################################
###      8. Acceptance tests against the paper, and the person checkpoint    ###
################################################################################

# 1) Table 1 Panel C: weighted 2019 counts at each step of the definition
#    must match the paper exactly (guide section 12)
acs_2019 <- acs_college |> filter(YEAR == 2019L)
table1_panel_c <- tibble(
  step = c("Step 0: all non-citizen college graduates",
           "Step 1: + arrived at age 18 or older",
           "Step 2: + in the U.S. 10 years or less",
           "Step 3: + not enrolled in school",
           "Step 4: + not married to a U.S. citizen (the paper's definition)"),
  paper = c(2982236, 2699579, 2045413, 1782617, 1482532),
  replication = c(
    sum(acs_2019$PERWT[acs_2019$temp_step0_flag]),
    sum(acs_2019$PERWT[acs_2019$temp_step1_flag]),
    sum(acs_2019$PERWT[acs_2019$temp_step2_flag]),
    sum(acs_2019$PERWT[acs_2019$temp_step3_flag]),
    sum(acs_2019$PERWT[acs_2019$temp_step4_flag])
  )
)
stopifnot(all(round(table1_panel_c$replication) == table1_panel_c$paper))
rm(acs_2019)

# 2) Checkpoint: the paper's likely temporary workers (step 4), one row per
#    person, 2009-2024. Script 04 counts them by cell, so the definition
#    lives only here.
likely_temporary_people <- acs_college |>
  filter(temp_step4_flag) |>
  select(YEAR, SERIAL, PERNUM, PERWT, cell_id)
saveRDS(likely_temporary_people,
        file.path(path_processed, "nber_likely_temporary_people.rds"))
arrow::write_parquet(
  likely_temporary_people,
  file.path(path_processed, "nber_likely_temporary_people.parquet")
)
rm(likely_temporary_people)

# 3) Native wage sample (paper Section II): native college graduates aged
#    21-50 working for wages in a private for-profit firm, 2012-2024, with
#    annual earnings between $10,000 and $590,000 in 2025 dollars. Its size
#    must match Table 3: 1,981,006 people, and 1,443,901, 422,202, and
#    114,903 in the low, medium, and high exposure groups.
acs_college <- acs_college |>
  mutate(
    earnings_in_bounds_flag = !is.na(earnings_real) &
      earnings_real >= 10000 & earnings_real <= 590000,
    wage_sample_flag = native_flag & YEAR >= 2012L &
      private_for_profit_flag & earnings_in_bounds_flag &
      place_of_work_ok_flag
  )
wage_sample_sizes <- acs_college |>
  filter(wage_sample_flag) |>
  count(exposure_group_60)
stopifnot(sum(wage_sample_sizes$n) == 1981006L,
          identical(wage_sample_sizes$n, c(1443901L, 422202L, 114903L)))

# 4) Extended wage sample (Table 4 Panel D): the same natives, years,
#    earnings bounds, and place of work, in the extended sector instead of
#    the private for-profit sector only. The paper gives its size as 2.54
#    million people in all 60 cells and 2.32 million in the 30 bachelor's
#    and master's cells (Table 4 notes).
acs_college <- acs_college |>
  mutate(
    extended_sample_flag = native_flag & YEAR >= 2012L &
      extended_sector_flag & earnings_in_bounds_flag & place_of_work_ok_flag
  )
extended_sample_60 <- sum(acs_college$extended_sample_flag)
extended_sample_30 <- sum(acs_college$extended_sample_flag &
                            acs_college$bachelors_masters_flag)
message("Extended wage sample: ", extended_sample_60, " people in 60 cells, ",
        extended_sample_30, " in 30 cells")
stopifnot(round(extended_sample_60 / 1e6, 2L) == 2.54,
          round(extended_sample_30 / 1e6, 2L) == 2.32)

################################################################################
###              9. First step (equation 1a): cell-year effects              ###
################################################################################

# 1) The four first-step samples: the wage sample in all 60 cells and in
#    the 30 bachelor's and master's cells, and the extended wage sample
#    (Panel D) in the same two sets of cells. The science and engineering
#    rows of Table 4 are not separate first steps: they keep the S&E cells
#    of the wage-sample first steps (guide section 9).
acs_college <- acs_college |>
  mutate(sample_annual_60_flag = wage_sample_flag,
         sample_annual_30_flag = wage_sample_flag & bachelors_masters_flag,
         sample_extended_60_flag = extended_sample_flag,
         sample_extended_30_flag = extended_sample_flag &
           bachelors_masters_flag)
first_steps <- tribble(
  ~first_step, ~sample_flag,
  "annual earnings, 60 cells", "sample_annual_60_flag",
  "annual earnings, 30 cells", "sample_annual_30_flag",
  "extended sector, 60 cells", "sample_extended_60_flag",
  "extended sector, 30 cells", "sample_extended_30_flag"
)

# 2) Each regression: log annual earnings on a male indicator, age fixed
#    effects, metro-of-work fixed effects, and education-field-year fixed
#    effects, weighted by PERWT. The education-field-year fixed effects are
#    the cell-year effects; each cell-year's weight in the second step is
#    its sum of PERWT.
cell_year_effects <- list()
for (step_row in seq_len(nrow(first_steps))) {
  step <- first_steps[step_row, ]
  step_data <- acs_college[acs_college[[step$sample_flag]],
                           c("log_annual_earnings", "work_location",
                             "male_flag", "AGE", "cell_id", "YEAR",
                             "PERWT")] |>
    mutate(cell_year = paste(cell_id, YEAR, sep = " @ "))
  step_model <- feols(
    log_annual_earnings ~ male_flag | AGE + work_location + cell_year,
    data = step_data, weights = ~PERWT, notes = FALSE
  )
  step_effects <- fixef(step_model)$cell_year
  cell_year_effects[[step$first_step]] <- step_data |>
    group_by(cell_id, YEAR, cell_year) |>
    summarise(weight = sum(PERWT), respondents = n(),
              outcome_mean = weighted.mean(log_annual_earnings, PERWT),
              .groups = "drop") |>
    mutate(first_step = step$first_step,
           cell_year_effect = unname(step_effects[cell_year]))
  message("First step done: ", step$first_step, " (", nrow(step_data),
          " people)")
}
cell_year_effects <- bind_rows(cell_year_effects)
stopifnot(!anyNA(cell_year_effects$cell_year_effect))
rm(step_data, step_model)

# 3) Save the second-step inputs: the cell-year effects of the four first
#    steps (a checkpoint; no later script reads it) and the shock and
#    instruments by cell and year (read by scripts 02, 05, 06, and 07)
saveRDS(cell_year_effects,
        file.path(path_processed, "nber_cell_year_effects.rds"))
arrow::write_parquet(
  cell_year_effects,
  file.path(path_processed, "nber_cell_year_effects.parquet")
)
saveRDS(cell_year_panel, file.path(path_processed, "nber_shock_panels.rds"))
arrow::write_parquet(
  cell_year_panel,
  file.path(path_processed, "nber_shock_panels.parquet")
)

################################################################################
###      10. Second step (equation 1b) with the wild cluster bootstrap       ###
################################################################################

# 1) Six rows of Table 4: all fields and science and engineering fields
#    (fields 1-9), in all 60 cells and in the 30 bachelor's and master's
#    cells (the paper's baseline), and Panel D, which adds nonprofit and
#    college and university employers (all fields, 60 and 30 cells)
second_steps <- tribble(
  ~table_row, ~first_step, ~cells_flag,
  "Table 4 A1: 60 cells, all fields", "annual earnings, 60 cells",
  "all_60",
  "Table 4 A2: 60 cells, S&E fields", "annual earnings, 60 cells",
  "science_engineering_60",
  "Table 4 B1: 30 cells, all fields (baseline)", "annual earnings, 30 cells",
  "all_30",
  "Table 4 B2: 30 cells, S&E fields", "annual earnings, 30 cells",
  "science_engineering_30",
  "Table 4 D1: extended sector, 60 cells", "extended sector, 60 cells",
  "all_60",
  "Table 4 D2: extended sector, 30 cells", "extended sector, 30 cells",
  "all_30"
)
cell_subsets <- list(
  all_60 = cell_list$cell_id,
  science_engineering_60 =
    cell_list$cell_id[cell_list$science_engineering_flag],
  all_30 = cell_list$cell_id[cell_list$bachelors_masters_flag],
  science_engineering_30 =
    cell_list$cell_id[cell_list$bachelors_masters_flag &
                      cell_list$science_engineering_flag]
)

# 2) Estimate each row. The second step regresses the cell-year effects on
#    the shock with year-education, year-field, and education-field fixed
#    effects, weighted by the cell-year's sum of PERWT, with standard errors
#    clustered by cell (fixest). The fixed effects are not counted in the
#    small-sample adjustment (fixef.K = "none"): this reproduces the paper's
#    standard errors, while the fixest default gives errors 1.5 times as
#    large.
#
#    Bootstrap p-values use the paper's stated method: wild cluster
#    bootstrap with the null imposed, Webb weights, and 9,999 replications;
#    for the IV, the Anderson-Rubin version (a test that the instrument has
#    no effect on the outcome). It is written out with matrix algebra:
#    a) multiply every variable by the square root of the weight, and
#       remove the fixed effects with a QR projection
#    b) under the null, the residual is the projected outcome
#    c) each replication multiplies each cell's residuals by one Webb
#       draw and recomputes the cluster-robust t-statistic
#    d) the p-value is the share of replications with a t-statistic at
#       least as large in absolute value as the observed one
#    Two versions of step c are reported:
#    - "residualized": no second projection, as if the residualized
#      cell-year data were raw data. This version reproduces the paper's
#      bracketed p-values.
#    - "re-estimated": the bootstrap outcome is projected on the fixed
#      effects again in every replication, which is what a bootstrap of the
#      full regression does
webb_values <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
bootstrap_replications <- 9999L
instruments <- c("IPEDS shift-share IV" = "ipeds_instrument",
                 "ACS shift-share IV" = "acs_instrument")

second_step_results <- list()
for (spec_row in seq_len(nrow(second_steps))) {
  spec <- second_steps[spec_row, ]

  # a) Cell-year data for this row, 2012-2024
  spec_data <- cell_year_effects |>
    filter(first_step == spec$first_step, YEAR >= 2012L,
           cell_id %in% cell_subsets[[spec$cells_flag]]) |>
    inner_join(
      select(cell_year_panel, cell_id, YEAR, education_level, field_number,
             shock, ipeds_instrument, acs_instrument),
      by = c("cell_id", "YEAR"), relationship = "one-to-one",
      unmatched = c("error", "drop")
    ) |>
    mutate(education_year = paste(education_level, YEAR),
           field_year = paste(field_number, YEAR)) |>
    arrange(cell_id, YEAR)

  # b) OLS, then IV with each instrument, with fixest
  ols_model <- feols(
    cell_year_effect ~ shock | education_year + field_year + cell_id,
    data = spec_data, weights = ~weight, cluster = ~cell_id,
    ssc = ssc(fixef.K = "none"), notes = FALSE
  )
  spec_result <- tibble(
    table_row = spec$table_row,
    estimator = c("OLS", names(instruments)),
    estimate = c(coef(ols_model)[["shock"]], NA_real_, NA_real_),
    std_error = c(se(ols_model)[["shock"]], NA_real_, NA_real_),
    first_stage_f = NA_real_,
    bootstrap_p_residualized = NA_real_, bootstrap_p_reestimated = NA_real_,
    cells = n_distinct(spec_data$cell_id), cell_years = nrow(spec_data)
  )
  for (instrument_row in seq_along(instruments)) {
    iv_model <- feols(
      as.formula(paste("cell_year_effect ~ 1 | education_year + field_year +",
                       "cell_id | shock ~", instruments[[instrument_row]])),
      data = spec_data, weights = ~weight, cluster = ~cell_id,
      ssc = ssc(fixef.K = "none"), notes = FALSE
    )
    spec_result$estimate[instrument_row + 1L] <- coef(iv_model)[["fit_shock"]]
    spec_result$std_error[instrument_row + 1L] <- se(iv_model)[["fit_shock"]]
    spec_result$first_stage_f[instrument_row + 1L] <-
      fitstat(iv_model, "ivwald")[[1]]$stat
  }

  # c) Weighted, projected variables
  root_weight <- sqrt(spec_data$weight)
  partial_qr <- qr(cbind(
    model.matrix(~ 0 + education_year, spec_data),
    model.matrix(~ 0 + field_year, spec_data),
    model.matrix(~ 0 + cell_id, spec_data)
  ) * root_weight)
  q_basis <- qr.Q(partial_qr)[, seq_len(partial_qr$rank), drop = FALSE]
  outcome_w <- spec_data$cell_year_effect * root_weight
  shock_w <- spec_data$shock * root_weight
  outcome_res <- as.vector(outcome_w -
                             q_basis %*% crossprod(q_basis, outcome_w))
  shock_res <- as.vector(shock_w - q_basis %*% crossprod(q_basis, shock_w))
  # The projected variables must reproduce the fixest OLS estimate
  stopifnot(abs(sum(shock_res * outcome_res) / sum(shock_res^2) -
                  coef(ols_model)[["shock"]]) < 1e-6)

  # d) Webb draws: one per cell and replication, the same for every row of
  #    a cell
  cluster_index <- as.integer(factor(spec_data$cell_id))
  cluster_count <- max(cluster_index)
  set.seed(42)
  cluster_draws <- matrix(
    sample(webb_values, cluster_count * bootstrap_replications,
           replace = TRUE),
    nrow = cluster_count
  )
  draws_by_row <- cluster_draws[cluster_index, ]

  # e) Observed t-statistic of the variable tested (the shock for OLS; the
  #    instrument in the reduced form for the IVs), then its bootstrap
  #    p-value in the two versions
  test_variables <- c("OLS" = "shock", instruments)
  for (test_row in seq_along(test_variables)) {
    test_w <- spec_data[[test_variables[[test_row]]]] * root_weight
    test_res <- as.vector(test_w - q_basis %*% crossprod(q_basis, test_w))
    if (test_row > 1L) {
      # The projected variables must reproduce the fixest IV estimate
      stopifnot(abs(sum(test_res * outcome_res) / sum(test_res * shock_res) -
                      spec_result$estimate[test_row]) < 1e-6)
    }
    test_ss <- sum(test_res^2)
    test_ss_by_cluster <- rowsum(test_res^2, cluster_index)
    observed_slope <- sum(test_res * outcome_res) / test_ss
    observed_t <- observed_slope * test_ss / sqrt(sum(
      rowsum(test_res * (outcome_res - test_res * observed_slope),
             cluster_index)^2
    ))
    for (bootstrap_version in c("residualized", "reestimated")) {
      outcome_star <- draws_by_row * outcome_res
      if (bootstrap_version == "reestimated") {
        outcome_star <- outcome_star -
          q_basis %*% crossprod(q_basis, outcome_star)
      }
      score_star <- rowsum(test_res * outcome_star, cluster_index)
      slope_star <- colSums(score_star) / test_ss
      t_star <- slope_star * test_ss / sqrt(colSums(
        (score_star - test_ss_by_cluster %*% t(slope_star))^2
      ))
      bootstrap_p <- mean(abs(t_star) >= abs(observed_t))
      if (bootstrap_version == "residualized") {
        spec_result$bootstrap_p_residualized[test_row] <- bootstrap_p
      } else {
        spec_result$bootstrap_p_reestimated[test_row] <- bootstrap_p
      }
    }
  }
  rm(draws_by_row, outcome_star, score_star)
  second_step_results[[spec_row]] <- spec_result
  message("Second step done: ", spec$table_row)
}
second_step_results <- bind_rows(second_step_results)

################################################################################
###           11. Table 4 next to the paper's published values               ###
################################################################################

# 1) The paper's Table 4, rows A1, A2, B1, B2, D1, D2: coefficient,
#    standard error, bracketed bootstrap p-value, and first-stage F (the
#    paper reports no first-stage F for Panel D)
paper_table4 <- tribble(
  ~table_row, ~estimator, ~paper_estimate, ~paper_se, ~paper_p, ~paper_f,
  "Table 4 A1: 60 cells, all fields", "OLS", -0.090, 0.038, 0.089, NA,
  "Table 4 A1: 60 cells, all fields", "IPEDS shift-share IV", -0.132, 0.034,
  0.061, 103.8,
  "Table 4 A1: 60 cells, all fields", "ACS shift-share IV", -0.108, 0.058,
  0.213, 47.8,
  "Table 4 A2: 60 cells, S&E fields", "OLS", -0.132, 0.041, 0.018, NA,
  "Table 4 A2: 60 cells, S&E fields", "IPEDS shift-share IV", -0.169, 0.038,
  0.018, 143.1,
  "Table 4 A2: 60 cells, S&E fields", "ACS shift-share IV", -0.257, 0.050,
  0.006, 55.6,
  "Table 4 B1: 30 cells, all fields (baseline)", "OLS", -0.143, 0.027, 0.029,
  NA,
  "Table 4 B1: 30 cells, all fields (baseline)", "IPEDS shift-share IV",
  -0.169, 0.028, 0.010, 87.7,
  "Table 4 B1: 30 cells, all fields (baseline)", "ACS shift-share IV",
  -0.185, 0.033, 0.017, 128.9,
  "Table 4 B2: 30 cells, S&E fields", "OLS", -0.184, 0.034, 0.009, NA,
  "Table 4 B2: 30 cells, S&E fields", "IPEDS shift-share IV", -0.188, 0.034,
  0.012, 145.4,
  "Table 4 B2: 30 cells, S&E fields", "ACS shift-share IV", -0.297, 0.036,
  0.010, 113.6,
  "Table 4 D1: extended sector, 60 cells", "OLS", -0.084, 0.030, 0.047, NA,
  "Table 4 D1: extended sector, 60 cells", "IPEDS shift-share IV", -0.115,
  0.026, 0.028, NA,
  "Table 4 D1: extended sector, 60 cells", "ACS shift-share IV", -0.097,
  0.051, 0.187, NA,
  "Table 4 D2: extended sector, 30 cells", "OLS", -0.137, 0.016, 0.004, NA,
  "Table 4 D2: extended sector, 30 cells", "IPEDS shift-share IV", -0.161,
  0.022, 0.002, NA,
  "Table 4 D2: extended sector, 30 cells", "ACS shift-share IV", -0.185,
  0.025, 0.003, NA
)

# 2) Replication next to the paper. The paper's p-values line up with the
#    "residualized" bootstrap. In every panel, including D, the OLS rows
#    reproduce the paper's coefficients to three decimals and the ACS rows
#    to within 0.002; the IPEDS instrument differs by 0.01 to 0.02.
table4_vs_paper <- second_step_results |>
  left_join(paper_table4, by = c("table_row", "estimator"),
            relationship = "one-to-one", unmatched = "error") |>
  mutate(estimate_minus_paper = estimate - paper_estimate) |>
  select(table_row, estimator, estimate, paper_estimate,
         estimate_minus_paper, std_error, paper_se, first_stage_f, paper_f,
         bootstrap_p_residualized, paper_p, bootstrap_p_reestimated, cells,
         cell_years)
stopifnot(nrow(table4_vs_paper) == 18L)
write_csv(table4_vs_paper, file.path(path_tables, "02_table4_vs_paper.csv"))
message("Done. Tables are in ", path_tables)
