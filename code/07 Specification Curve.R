# 07 Specification Curve -- Borjas's headline OLS coefficient for all 128
#   combinations of seven corrections, in the 60-cell and 30-cell models,
#   and the two specification-curve charts
# Author - Jiaxin He

rm(list = ls())
options(scipen = 999)
set.seed(42)

# Section map
#   1-2   Packages and paths
#   3     Inputs: the wage sample with every employer type (saved by
#         script 02) and the shock (saved by script 01)
#   4     The 128 combinations of seven corrections
#   5     Estimates: one first step per combination of the six sample and
#         first-step corrections; the seventh (drop computer/IT cells)
#         changes only the second step
#   6     Checks against the corrections table of script 02
#   7     Charts: one for the 60-cell model, one for the 30-cell model
#
# The seven corrections, each switched on or off:
#   1 Drop not employed last week (EMPSTAT not 1)
#   2 Drop enrolled in school (SCHOOL 2)
#   3 Add nonprofit and government workers (CLASSWKRD 23, 25, 27, 28)
#   4 Drop allocated (imputed) wages (QINCWAGE not 0)
#   5 No $590,000 earnings cap
#   6 Age x degree level fixed effects in the first step, in place of age
#   7 Drop the computer/IT cells (field 01, every degree level) from the
#     second step
# With all seven off, the model is Borjas's (Table 4, row A1 or B1, OLS).
# Run time: about 2 minutes (128 first-step regressions).
# Outputs: output/tables/07_specification_curve/ (estimates) and
#   output/figures/07_specification_curve/ (two PNG charts).

################################################################################
###                             1. Load packages                             ###
################################################################################

# 1) Attach the packages this script uses
library(dplyr)
library(tidyr)
library(readr)
library(fixest)
library(ggplot2)
library(patchwork)

################################################################################
###                               2. Set paths                               ###
################################################################################

# 1) Stop unless this script sits at this path inside the project
here::i_am("code/07 Specification Curve.R")

path_processed <- here::here("data", "processed")
path_corrections_table <- here::here("output", "tables",
                                     "02_empirical_problems",
                                     "06_table_estimates.csv")
path_tables <- here::here("output", "tables", "07_specification_curve")
path_figures <- here::here("output", "figures", "07_specification_curve")
# Open Sans (the font of the EIG Datawrapper theme, SIL Open Font License,
# from github.com/googlefonts/opensans) and the EIG logo, kept with the code
# so the charts look the same on any machine
path_fonts <- here::here("code", "assets", "fonts")
path_logo <- here::here("code", "assets", "EIG_logo_fullcolor.png")
dir.create(path_tables, recursive = TRUE, showWarnings = FALSE)
dir.create(path_figures, recursive = TRUE, showWarnings = FALSE)

################################################################################
###                                3. Inputs                                 ###
################################################################################

# 1) Native wage and salary workers aged 21-50 with at least a bachelor's
#    degree, ACS 2012-2024 (no 2020), earning at least $10,000 in 2025
#    dollars, at private for-profit, nonprofit, or government employers,
#    with no earnings ceiling (built and saved by script 02, section 4)
specification_sample <- readRDS(
  file.path(path_processed, "nber_specification_sample.rds")
)
stopifnot(nrow(specification_sample) > 3281333L)

# 2) The supply shock by cell and year (saved by script 01)
cell_year_panel <- readRDS(file.path(path_processed,
                                     "nber_shock_panels.rds")) |>
  filter(definition == "Baseline", YEAR >= 2012L) |>
  select(cell_id, YEAR, education_level, field_number, shock)
stopifnot(nrow(cell_year_panel) == 60L * 12L)

################################################################################
###                  4. The 128 combinations of corrections                  ###
################################################################################

# 1) Every on/off combination of the six corrections that change the
#    sample or the first step (64), for each set of cells
first_step_specs <- expand_grid(
  cells = c("60 cells", "30 cells (baseline)"),
  drop_not_employed = c(FALSE, TRUE),
  drop_enrolled = c(FALSE, TRUE),
  add_nonprofit_government = c(FALSE, TRUE),
  drop_allocated = c(FALSE, TRUE),
  no_earnings_cap = c(FALSE, TRUE),
  age_by_degree = c(FALSE, TRUE)
)
stopifnot(nrow(first_step_specs) == 2L * 64L)

################################################################################
###                              5. Estimates                                ###
################################################################################

# 1) For each first-step combination:
#    a) keep the people the combination keeps
#    b) first step (paper equation 1a): log earnings on a male indicator
#       with age (or age x degree level), work location, and cell-year
#       fixed effects, person weights -> one effect per cell-year
#    c) second step (equation 1b), with and without the computer/IT cells:
#       the effects on the shock with year-education, year-field, and cell
#       fixed effects, weighted by each cell-year's summed person weights,
#       standard errors clustered by cell with the paper's convention
#       (fixed effects not counted in the small-sample factor), 95 percent
#       intervals from the same standard errors
specification_estimates <- list()
for (spec_row in seq_len(nrow(first_step_specs))) {
  spec <- first_step_specs[spec_row, ]

  # a) Sample
  keep_flag <- spec$cells == "60 cells" | specification_sample$baseline_flag
  if (!spec$add_nonprofit_government) {
    keep_flag <- keep_flag & specification_sample$CLASSWKRD == 22L
  }
  if (spec$drop_not_employed) {
    keep_flag <- keep_flag & specification_sample$employed_flag
  }
  if (spec$drop_enrolled) {
    keep_flag <- keep_flag & specification_sample$enrolled == 0L
  }
  if (spec$drop_allocated) {
    keep_flag <- keep_flag & specification_sample$allocated == 0L
  }
  if (!spec$no_earnings_cap) {
    keep_flag <- keep_flag & !specification_sample$above_cap_flag
  }
  spec_data <- filter(specification_sample, keep_flag)

  # b) First step
  age_effects <- if (spec$age_by_degree) "AGE^education_level" else "AGE"
  first_step_model <- feols(
    as.formula(paste("log_earnings ~ male_flag |", age_effects,
                     "+ work_location + cell_year")),
    data = spec_data, weights = ~PERWT, notes = FALSE
  )
  first_step_effects <- fixef(first_step_model)$cell_year
  cell_year_data_all <- spec_data |>
    group_by(cell_id, YEAR, cell_year) |>
    summarise(weight = sum(PERWT), people = n(), .groups = "drop") |>
    mutate(cell_year_effect = unname(first_step_effects[cell_year])) |>
    inner_join(cell_year_panel, by = c("cell_id", "YEAR"),
               relationship = "one-to-one",
               unmatched = c("error", "drop")) |>
    mutate(education_year = paste(education_level, YEAR),
           field_year = paste(field_number, YEAR))
  stopifnot(!anyNA(cell_year_data_all$cell_year_effect))

  # c) Second step, with and without the computer/IT cells
  for (drop_computer_it in c(FALSE, TRUE)) {
    cell_year_data <- if (drop_computer_it) {
      filter(cell_year_data_all, field_number != 1L)
    } else {
      cell_year_data_all
    }
    second_step_model <- feols(
      cell_year_effect ~ shock | education_year + field_year + cell_id,
      data = cell_year_data, weights = ~weight, cluster = ~cell_id,
      ssc = ssc(fixef.K = "none"), notes = FALSE
    )
    interval <- confint(second_step_model, level = 0.95)
    specification_estimates[[length(specification_estimates) + 1L]] <-
      mutate(spec,
             drop_computer_it = drop_computer_it,
             estimate = coef(second_step_model)[["shock"]],
             std_error = se(second_step_model)[["shock"]],
             p_value = pvalue(second_step_model)[["shock"]],
             interval_low = interval[1L, 1L],
             interval_high = interval[1L, 2L],
             cells_in_second_step = n_distinct(cell_year_data$cell_id),
             people = sum(cell_year_data$people))
  }
  message("Done: ", spec_row, " of ", nrow(first_step_specs),
          " first steps")
}
rm(spec_data, first_step_model)

# 2) Label each estimate: Borjas's model (no correction) or the sign and
#    significance at 5 percent
specification_estimates <- bind_rows(specification_estimates) |>
  mutate(
    corrections_on = drop_not_employed + drop_enrolled +
      add_nonprofit_government + drop_allocated + no_earnings_cap +
      age_by_degree + drop_computer_it,
    result = case_when(
      corrections_on == 0L ~ "Borjas's model",
      p_value < 0.05 & estimate < 0 ~ "Negative, p < 0.05",
      p_value < 0.05 & estimate > 0 ~ "Positive, p < 0.05",
      .default = "Not significant"
    )
  )
stopifnot(nrow(specification_estimates) == 2L * 128L)
write_csv(specification_estimates,
          file.path(path_tables, "01_specification_estimates.csv"))

# 3) Counts by result among the 127 combinations with at least one
#    correction
result_counts <- specification_estimates |>
  filter(corrections_on > 0L) |>
  count(cells, result)
write_csv(result_counts, file.path(path_tables, "02_result_counts.csv"))
message("Results of the 127 corrected combinations:")
for (count_row in seq_len(nrow(result_counts))) {
  message("  ", result_counts$cells[count_row], ", ",
          result_counts$result[count_row], ": ", result_counts$n[count_row])
}

################################################################################
###            6. Checks against the corrections table of script 02          ###
################################################################################

# 1) Seven columns of the corrections table are combinations here (column 8
#    adds controls, so it is not). Each must give the same OLS estimate,
#    with and without the computer/IT cells
table_columns <- tribble(
  ~column, ~drop_not_employed, ~drop_enrolled, ~add_nonprofit_government,
  ~drop_allocated, ~no_earnings_cap, ~age_by_degree,
  1L, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
  2L, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE,
  3L, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE,
  4L, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE,
  5L, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE,
  6L, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE,
  7L, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE
)
corrections_table <- read_csv(
  path_corrections_table,
  col_types = cols(cells = col_character(), panel = col_character(),
                   column = col_integer(), label = col_character(),
                   estimator = col_character(), .default = col_double())
) |>
  filter(estimator == "OLS", column <= 7L,
         panel %in% c("All cells", "Computer/IT cells dropped")) |>
  mutate(drop_computer_it = panel == "Computer/IT cells dropped") |>
  select(cells, column, drop_computer_it, table_estimate = estimate)
table_check <- specification_estimates |>
  inner_join(table_columns,
             by = c("drop_not_employed", "drop_enrolled",
                    "add_nonprofit_government", "drop_allocated",
                    "no_earnings_cap", "age_by_degree"),
             relationship = "many-to-one") |>
  inner_join(corrections_table,
             by = c("cells", "column", "drop_computer_it"),
             relationship = "one-to-one", unmatched = "error")
stopifnot(nrow(table_check) == 2L * 7L * 2L,
          max(abs(table_check$estimate - table_check$table_estimate)) <
            1e-9)
message("Checked: 28 estimates equal the corrections table of script 02")

################################################################################
###                                7. Charts                                 ###
################################################################################

# 1) Look and text, close to the project's Datawrapper charts: Open Sans
#    (bold title in EIG green, semibold subtitle, regular text), dark gray
#    text, light horizontal gridlines only, EIG logo at the bottom right.
#    Orange and blue mark significant estimates, gray the rest; corrections
#    switched off are pale gray dots. The 60-cell title is the coworker's;
#    the 30-cell title is AI-drafted for author review. The description,
#    notes, and source follow the corrections tables of script 02.
# The fonts are registered under their own names from the files in
# code/assets/fonts, so installed copies are not needed
systemfonts::register_font(
  name = "Open Sans Charts",
  plain = file.path(path_fonts, "OpenSans-Regular.ttf"),
  bold = file.path(path_fonts, "OpenSans-Bold.ttf")
)
systemfonts::register_font(
  name = "Open Sans Charts SemiBold",
  plain = file.path(path_fonts, "OpenSans-SemiBold.ttf")
)
chart_font <- "Open Sans Charts"
logo_image <- png::readPNG(path_logo)
title_color <- "#1a654d"
text_color <- "#333333"
note_color <- "#666666"
result_colors <- c("Negative, p < 0.05" = "#ff7400",
                   "Not significant" = "#A6A6A6",
                   "Positive, p < 0.05" = "#176F96")
off_color <- "#E6E6E6"
correction_labels <- c(
  drop_not_employed = "Drop not employed last week",
  drop_enrolled = "Drop enrolled in school",
  add_nonprofit_government = "Add nonprofit & government",
  drop_allocated = "Drop allocated wages",
  no_earnings_cap = "No $590,000 earnings cap",
  age_by_degree = "Age × degree effects",
  drop_computer_it = "Drop computer/IT cells"
)
chart_text <- tribble(
  ~cells, ~file_stem, ~title, ~cells_number, ~paper_row, ~degree_text,
  "60 cells", "specification_curve_60_cells",
  paste("Almost every combination of corrections leaves Borjas's wage",
        "effect insignificant"),
  "60", "Panel A, row 1", "with at least a bachelor's degree",
  "30 cells (baseline)", "specification_curve_30_cells",
  paste("Most combinations of corrections leave Borjas's wage effect",
        "statistically insignificant"),
  "30", "Panel B, row 1", "with a bachelor's or master's degree"
)
source_text <- paste("Source: IPUMS, 2012–2024 1-year American Community",
                     "Survey microdata. Borjas, NBER Working Paper 36014",
                     "(2026).")

# 2) One chart per set of cells: estimates above, the corrections switched
#    on below. Specifications are sorted from the most negative to the most
#    positive estimate; Borjas's model is a black diamond
for (chart_row in seq_len(nrow(chart_text))) {
  chart_spec <- chart_text[chart_row, ]
  panel_data <- specification_estimates |>
    filter(cells == chart_spec$cells) |>
    arrange(estimate) |>
    mutate(position = row_number())
  borjas_row <- filter(panel_data, corrections_on == 0L)
  corrected_rows <- filter(panel_data, corrections_on > 0L)
  count_text <- paste0(
    "Of 127 combinations with at least one correction:\n",
    sum(corrected_rows$result == "Negative, p < 0.05"),
    " negative and significant  ·  ",
    sum(corrected_rows$result == "Not significant"), " not significant  ·  ",
    sum(corrected_rows$result == "Positive, p < 0.05"),
    " positive and significant"
  )
  # Borjas's interval in the color of his result (negative and
  # significant in both models)
  borjas_color <- if (borjas_row$p_value < 0.05 && borjas_row$estimate < 0) {
    result_colors[["Negative, p < 0.05"]]
  } else {
    result_colors[["Not significant"]]
  }

  # a) Estimates with 95 percent intervals
  estimate_plot <- ggplot(corrected_rows, aes(x = position)) +
    geom_hline(yintercept = 0, color = text_color, linewidth = 0.5) +
    geom_linerange(aes(ymin = interval_low, ymax = interval_high,
                       color = result), linewidth = 0.5, alpha = 0.6,
                   show.legend = FALSE) +
    geom_point(aes(y = estimate, color = result), size = 1.6) +
    geom_linerange(data = borjas_row,
                   aes(ymin = interval_low, ymax = interval_high),
                   color = borjas_color, linewidth = 0.5, alpha = 0.6) +
    geom_point(data = borjas_row, aes(y = estimate), shape = 18,
               size = 4, color = "black") +
    annotate("text", x = borjas_row$position + 2, y = borjas_row$estimate,
             label = paste0("← Borjas's model\n",
                            sub("^-", "−", sprintf("%.3f",
                                                   borjas_row$estimate))),
             hjust = 0, vjust = 0.7, size = 3.6, lineheight = 0.9,
             family = chart_font, color = text_color) +
    annotate("text", x = 128, y = -0.2, label = count_text, hjust = 1,
             vjust = 0, size = 3.6, lineheight = 1.1, family = chart_font,
             color = text_color) +
    scale_color_manual(values = result_colors, breaks = names(result_colors),
                       name = NULL, drop = FALSE) +
    guides(color = guide_legend(override.aes = list(size = 4))) +
    scale_y_continuous(limits = c(-0.21, 0.21),
                       breaks = seq(-0.2, 0.2, by = 0.1),
                       labels = c("−0.2", "−0.1", "0.0", "0.1", "0.2"),
                       oob = scales::oob_keep) +
    scale_x_continuous(limits = c(-1, 129), expand = c(0, 0)) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 12, base_family = chart_font) +
    theme(panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(color = "#E6E6E6",
                                            linewidth = 0.4),
          axis.text.x = element_blank(),
          axis.text.y = element_text(color = text_color, size = 11),
          legend.position = "top", legend.justification = "left",
          legend.margin = margin(0, 0, 0, 0),
          legend.text = element_text(color = text_color, size = 11.5))

  # b) Corrections switched on (colored by result) or off (pale gray)
  correction_rows <- panel_data |>
    select(position, result, all_of(names(correction_labels))) |>
    pivot_longer(all_of(names(correction_labels)), names_to = "correction",
                 values_to = "switched_on") |>
    mutate(
      correction = factor(correction_labels[correction],
                          levels = rev(correction_labels)),
      dot_color = case_when(
        !switched_on ~ off_color,
        result == "Borjas's model" ~ off_color,
        .default = result_colors[result]
      )
    )
  correction_plot <- ggplot(correction_rows,
                            aes(x = position, y = correction)) +
    geom_point(aes(color = dot_color, size = switched_on)) +
    scale_color_identity() +
    scale_size_manual(values = c(`FALSE` = 0.9, `TRUE` = 1.6),
                      guide = "none") +
    scale_x_continuous(limits = c(-1, 129), expand = c(0, 0)) +
    labs(x = paste("128 specifications, sorted from most negative to most",
                   "positive estimate"), y = NULL) +
    theme_minimal(base_size = 12, base_family = chart_font) +
    theme(panel.grid = element_blank(), axis.text.x = element_blank(),
          axis.text.y = element_text(size = 11.5, color = text_color),
          axis.title.x = element_text(size = 11, color = text_color))

  # c) Title, description, notes, and source, as on the Datawrapper charts
  note_text <- paste0(
    "Note: Each dot is one regression. All follow the ",
    chart_spec$cells_number, "-cell OLS specification in Borjas (2026), ",
    "Table 4, ", chart_spec$paper_row, ", except for the corrections ",
    "marked below it: native private for-profit wage and salary workers ",
    "ages 21–50 ", chart_spec$degree_text, ", earning $10,000–$590,000 ",
    "(2025 dollars), ACS 2012–2024 excluding 2020. Two-step estimator: log ",
    "earnings are first regressed on a male indicator and fixed effects for ",
    "age, metro area of work, and degree level × field × year, with person ",
    "weights; the cell-year effects are then regressed on the supply shock ",
    "with year × degree level, year × field, and degree level × field fixed ",
    "effects, weighted by the cell-year's summed person weights. The supply ",
    "shock is likely temporary foreign high-skill workers in a degree level ",
    "× field cell and year divided by the cell's native wage and salary ",
    "employment in 2010. The last correction drops the computer/IT cells ",
    "(all degree levels) from the second step. Intervals and p-values use ",
    "standard errors clustered by cell."
  )
  chart <- estimate_plot / correction_plot +
    plot_layout(heights = c(3, 1.3)) +
    plot_annotation(
      title = chart_spec$title,
      subtitle = paste(strwrap(paste0(
        "Coefficient on the supply shock of temporary high-skill workers in ",
        "regressions of native college graduates' log real annual ",
        "earnings, 2012–2024, ", chart_spec$cells_number, "-cell model, ",
        "with 95 percent intervals, for all 128 combinations of seven ",
        "corrections"
      ), width = 150), collapse = "\n"),
      caption = paste(c(strwrap(note_text, width = 175), source_text),
                      collapse = "\n"),
      theme = theme(
        text = element_text(family = chart_font),
        plot.title = element_text(face = "bold", size = 18,
                                  color = title_color,
                                  margin = margin(b = 6)),
        plot.subtitle = element_text(family = "Open Sans Charts SemiBold",
                                     size = 12.5, color = text_color,
                                     lineheight = 1.15,
                                     margin = margin(b = 8)),
        plot.caption = element_text(hjust = 0, size = 9, color = note_color,
                                    lineheight = 1.2,
                                    margin = margin(t = 10)),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.margin = margin(16, 20, 12, 20)
      )
    )
  # d) Save, with the EIG logo at the bottom right (as on the Datawrapper
  #    charts), 0.45 inch tall
  ragg::agg_png(file.path(path_figures, paste0(chart_spec$file_stem, ".png")),
                width = 13.3, height = 7.5, units = "in", res = 150,
                background = "white")
  print(chart)
  grid::grid.raster(logo_image,
                    x = grid::unit(1, "npc") - grid::unit(0.28, "in"),
                    y = grid::unit(0.17, "in"),
                    height = grid::unit(0.45, "in"),
                    just = c("right", "bottom"))
  invisible(dev.off())
}

message("Done. Estimates in ", path_tables, "; charts in ", path_figures)
