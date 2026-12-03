# 06 Bootstrap Comparison -- the draft's Appendix 3 ("Bootstrapping"): the
#   128-combination specification curves with p-values and intervals from
#   Borjas's wild cluster bootstrap, computed his way (fixed effects removed
#   once) and with the fixed effects re-estimated in every replication
# Author - Jiaxin He

rm(list = ls())
options(scipen = 999)
set.seed(42)

# Section map
#   1-2   Packages and paths
#   3     Both bootstraps for all 128 combinations of seven corrections
#         (about 10 minutes)
#   4     Four specification-curve charts with bootstrap inference
# Inputs: from "01 Replicate Borjas.R" (run it first), Table 4 with both
# bootstrap versions (02_table4_vs_paper.csv) and the shock panel
# checkpoint; from "02 Empirical Problems.R", the wage sample with every
# employer type and no earnings ceiling. The bootstrap is the one in script
# 01: wild cluster bootstrap with the null imposed, Webb weights, 9,999
# replications, in two versions:
#   - residualized: the fixed effects are removed once and the bootstrap
#     perturbs the residualized cell-year data (reproduces the paper)
#   - re-estimated: the fixed effects are removed again from every
#     bootstrap outcome, as a bootstrap of the full regression does
# Outputs go to output/tables/06_bootstrap/ and, for the four charts,
# output/figures/06_bootstrap/.

################################################################################
###                             1. Load packages                             ###
################################################################################

# 1) Attach the packages this script uses
library(dplyr)
library(readr)
library(fixest)
library(ggplot2)
library(patchwork)

################################################################################
###                               2. Set paths                               ###
################################################################################

# 1) Stop unless this script sits at this path inside the project
here::i_am("code/06 Bootstrap Comparison.R")

path_processed <- here::here("data", "processed")
path_replication_tables <- here::here("output", "tables",
                                      "01_replicate_borjas")
path_tables <- here::here("output", "tables", "06_bootstrap")
dir.create(path_tables, recursive = TRUE, showWarnings = FALSE)
path_figures <- here::here("output", "figures", "06_bootstrap")
dir.create(path_figures, recursive = TRUE, showWarnings = FALSE)
# Open Sans (SIL Open Font License) and the EIG logo, kept with the code
path_fonts <- here::here("code", "assets", "fonts")
path_logo <- here::here("code", "assets", "EIG_logo_fullcolor.png")

# 2) Script 01's Table 4, OLS rows A1 (60 cells) and B1 (30 cells), with
#    both bootstrap p-values; section 3 checks Borjas's model against them
table4 <- read_csv(
  file.path(path_replication_tables, "02_table4_vs_paper.csv"),
  col_types = cols(table_row = col_character(), estimator = col_character(),
                   .default = col_double())
) |>
  filter(estimator == "OLS",
         table_row %in% c("Table 4 A1: 60 cells, all fields",
                          "Table 4 B1: 30 cells, all fields (baseline)"))
stopifnot(nrow(table4) == 2L)

################################################################################
###      3. Both bootstraps for all 128 combinations of seven corrections    ###
################################################################################

# 1) The specification curves of "07 Specification Curve.R" (60 and 30
#    cells, OLS, 128 on/off combinations of seven corrections), with the
#    p-values and intervals from the two bootstraps in the header instead of
#    conventional clustered standard errors. The first steps repeat script
#    07, section 5, because this script runs before it. The corrections:
#      1 drop not employed last week (EMPSTAT not 1)
#      2 drop enrolled in school (SCHOOL 2)
#      3 add nonprofit and government workers (CLASSWKRD 23, 25, 27, 28)
#      4 drop allocated (imputed) wages (QINCWAGE not 0)
#      5 no $590,000 earnings cap
#      6 age x degree level fixed effects in the first step, in place of age
#      7 drop the computer/IT cells (field 01) from the second step
#    Input: the wage sample with every employer type and no earnings
#    ceiling, saved by "02 Empirical Problems.R". Run time: about 10-15
#    minutes (128 first steps and 512 bootstraps of 9,999 draws).
specification_sample <- readRDS(
  file.path(path_processed, "nber_specification_sample.rds")
)
shock_panel <- readRDS(file.path(path_processed, "nber_shock_panels.rds")) |>
  filter(definition == "Baseline", YEAR >= 2012L) |>
  select(cell_id, YEAR, education_level, field_number, shock)
stopifnot(nrow(shock_panel) == 60L * 12L)
first_step_specs <- tidyr::expand_grid(
  cells = c("60 cells", "30 cells (baseline)"),
  drop_not_employed = c(FALSE, TRUE),
  drop_enrolled = c(FALSE, TRUE),
  add_nonprofit_government = c(FALSE, TRUE),
  drop_allocated = c(FALSE, TRUE),
  no_earnings_cap = c(FALSE, TRUE),
  age_by_degree = c(FALSE, TRUE)
)
stopifnot(nrow(first_step_specs) == 2L * 64L)

# 2) The bootstrap, exactly as in "01 Replicate Borjas.R", section 10, for
#    the OLS coefficient: wild cluster bootstrap with the null imposed,
#    Webb weights, 9,999 replications, clustered by cell, the same draws
#    (seed 42) for every specification, in two versions:
#    - residualized (Borjas's method): the fixed effects are removed once
#    - re-estimated: the fixed effects are removed again from every draw
#    p-value: share of draws with |t| at least the observed |t|. 95 percent
#    interval: the estimate plus or minus the 95th percentile of the
#    bootstrap |t| times the cluster-robust standard error (the same
#    standard error the bootstrap t-statistics use)
webb_values <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
bootstrap_replications <- 9999L
bootstrap_estimates <- list()
for (spec_row in seq_len(nrow(first_step_specs))) {
  spec <- first_step_specs[spec_row, ]

  # a) Sample and first step (as script 07, section 5)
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
    inner_join(shock_panel, by = c("cell_id", "YEAR"),
               relationship = "one-to-one",
               unmatched = c("error", "drop")) |>
    mutate(education_year = paste(education_level, YEAR),
           field_year = paste(field_number, YEAR)) |>
    arrange(cell_id, YEAR)
  stopifnot(!anyNA(cell_year_data_all$cell_year_effect))

  for (drop_computer_it in c(FALSE, TRUE)) {
    cell_year_data <- if (drop_computer_it) {
      filter(cell_year_data_all, field_number != 1L)
    } else {
      cell_year_data_all
    }

    # b) Second step with fixest (the coefficient)
    ols_model <- feols(
      cell_year_effect ~ shock | education_year + field_year + cell_id,
      data = cell_year_data, weights = ~weight, cluster = ~cell_id,
      ssc = ssc(fixef.K = "none"), notes = FALSE
    )

    # c) Weighted variables with the fixed effects projected out
    root_weight <- sqrt(cell_year_data$weight)
    partial_qr <- qr(cbind(
      model.matrix(~ 0 + education_year, cell_year_data),
      model.matrix(~ 0 + field_year, cell_year_data),
      model.matrix(~ 0 + cell_id, cell_year_data)
    ) * root_weight)
    q_basis <- qr.Q(partial_qr)[, seq_len(partial_qr$rank), drop = FALSE]
    outcome_w <- cell_year_data$cell_year_effect * root_weight
    shock_w <- cell_year_data$shock * root_weight
    outcome_res <- as.vector(outcome_w -
                               q_basis %*% crossprod(q_basis, outcome_w))
    shock_res <- as.vector(shock_w -
                             q_basis %*% crossprod(q_basis, shock_w))
    shock_ss <- sum(shock_res^2)
    observed_slope <- sum(shock_res * outcome_res) / shock_ss
    stopifnot(abs(observed_slope - coef(ols_model)[["shock"]]) < 1e-6)

    # d) Observed t-statistic and its cluster-robust standard error
    cluster_index <- as.integer(factor(cell_year_data$cell_id))
    cluster_count <- max(cluster_index)
    shock_ss_by_cluster <- rowsum(shock_res^2, cluster_index)
    observed_se <- sqrt(sum(
      rowsum(shock_res * (outcome_res - shock_res * observed_slope),
             cluster_index)^2
    )) / shock_ss
    observed_t <- observed_slope / observed_se

    # e) Webb draws, one per cell and replication
    set.seed(42)
    cluster_draws <- matrix(
      sample(webb_values, cluster_count * bootstrap_replications,
             replace = TRUE),
      nrow = cluster_count
    )
    draws_by_row <- cluster_draws[cluster_index, ]

    # f) Both bootstrap versions
    spec_result <- mutate(spec, drop_computer_it = drop_computer_it,
                          estimate = observed_slope,
                          cluster_std_error = observed_se,
                          cells_in_second_step = cluster_count,
                          people = sum(cell_year_data$people))
    for (bootstrap_version in c("residualized", "reestimated")) {
      outcome_star <- draws_by_row * outcome_res
      if (bootstrap_version == "reestimated") {
        outcome_star <- outcome_star -
          q_basis %*% crossprod(q_basis, outcome_star)
      }
      score_star <- rowsum(shock_res * outcome_star, cluster_index)
      slope_star <- colSums(score_star) / shock_ss
      t_star <- slope_star * shock_ss / sqrt(colSums(
        (score_star - shock_ss_by_cluster %*% t(slope_star))^2
      ))
      critical_t <- unname(quantile(abs(t_star), 0.95))
      spec_result[[paste0("p_", bootstrap_version)]] <-
        mean(abs(t_star) >= abs(observed_t))
      spec_result[[paste0("interval_low_", bootstrap_version)]] <-
        observed_slope - critical_t * observed_se
      spec_result[[paste0("interval_high_", bootstrap_version)]] <-
        observed_slope + critical_t * observed_se
    }
    bootstrap_estimates[[length(bootstrap_estimates) + 1L]] <- spec_result
  }
  message("Bootstrap done: ", spec_row, " of ", nrow(first_step_specs),
          " first steps")
}
rm(spec_data, first_step_model, draws_by_row, outcome_star, score_star)

# 3) Label each estimate by bootstrap version: Borjas's model (no
#    correction) or the sign and significance at 5 percent
bootstrap_estimates <- bind_rows(bootstrap_estimates) |>
  mutate(
    corrections_on = drop_not_employed + drop_enrolled +
      add_nonprofit_government + drop_allocated + no_earnings_cap +
      age_by_degree + drop_computer_it,
    result_residualized = case_when(
      corrections_on == 0L ~ "Borjas's model",
      p_residualized < 0.05 & estimate < 0 ~ "Negative, p < 0.05",
      p_residualized < 0.05 & estimate > 0 ~ "Positive, p < 0.05",
      .default = "Not significant"
    ),
    result_reestimated = case_when(
      corrections_on == 0L ~ "Borjas's model",
      p_reestimated < 0.05 & estimate < 0 ~ "Negative, p < 0.05",
      p_reestimated < 0.05 & estimate > 0 ~ "Positive, p < 0.05",
      .default = "Not significant"
    )
  )
stopifnot(nrow(bootstrap_estimates) == 2L * 128L)
write_csv(bootstrap_estimates,
          file.path(path_tables, "03_specification_bootstrap.csv"))

# 4) Counts by result among the 127 combinations with at least one
#    correction
bootstrap_counts <- bootstrap_estimates |>
  filter(corrections_on > 0L) |>
  tidyr::pivot_longer(c(result_residualized, result_reestimated),
                      names_to = "bootstrap_version", values_to = "result",
                      names_prefix = "result_") |>
  count(cells, bootstrap_version, result)
write_csv(bootstrap_counts,
          file.path(path_tables, "04_specification_bootstrap_counts.csv"))
for (count_row in seq_len(nrow(bootstrap_counts))) {
  message("  ", bootstrap_counts$cells[count_row], ", ",
          bootstrap_counts$bootstrap_version[count_row], ", ",
          bootstrap_counts$result[count_row], ": ",
          bootstrap_counts$n[count_row])
}

# 5) Checks: Borjas's model (no correction, all cells) has the same
#    p-values as Table 4 rows A1 and B1 (OLS) in script 01, and the
#    coefficients equal the corrections table of script 02 (column 1)
baseline_check <- bootstrap_estimates |>
  filter(corrections_on == 0L) |>
  mutate(table_row = if_else(cells == "60 cells",
                             "Table 4 A1: 60 cells, all fields",
                             "Table 4 B1: 30 cells, all fields (baseline)")) |>
  inner_join(table4, by = "table_row",
             relationship = "one-to-one", suffix = c("", "_table4"))
stopifnot(nrow(baseline_check) == 2L,
          max(abs(baseline_check$estimate -
                    baseline_check$estimate_table4)) < 1e-6,
          max(abs(baseline_check$p_residualized -
                    baseline_check$bootstrap_p_residualized)) < 1e-9,
          max(abs(baseline_check$p_reestimated -
                    baseline_check$bootstrap_p_reestimated)) < 1e-9)
message("Checked: Borjas's model matches script 01's bootstrap p-values")

################################################################################
###          4. Specification-curve charts with bootstrap inference          ###
################################################################################

# 1) Four charts (60 and 30 cells, each bootstrap version) in the look of
#    the two charts of "07 Specification Curve.R": Open Sans (bold title in
#    EIG green, semibold subtitle, regular text), orange and blue for
#    significant estimates, gray otherwise, EIG logo at the bottom right.
#    The 30-cell titles are the coworker's; the 60-cell titles are
#    AI-drafted for author review (each title states the counts below; check
#    it if the estimates change). The description, notes, and source follow
#    script 07's charts. All four share one y-axis range.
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
  ~cells, ~bootstrap_version, ~file_stem, ~title,
  "60 cells", "residualized",
  "specification_curve_60_cells_borjas_bootstrap",
  paste("Even under Borjas's own bootstrap method, no version of his",
        "60-cell model shows a significant wage loss"),
  "60 cells", "reestimated",
  "specification_curve_60_cells_reestimated_bootstrap",
  paste("With a correctly run bootstrap, no version of Borjas's 60-cell",
        "model is significant"),
  "30 cells (baseline)", "residualized",
  "specification_curve_30_cells_borjas_bootstrap",
  paste("Even under Borjas's own bootstrap method, few versions of his",
        "30-cell model hold up"),
  "30 cells (baseline)", "reestimated",
  "specification_curve_30_cells_reestimated_bootstrap",
  paste("With a correctly run bootstrap, no version of Borjas's 30-cell",
        "model is significant")
)
cells_text <- tribble(
  ~cells, ~cells_number, ~paper_row, ~degree_text,
  "60 cells", "60", "Panel A, row 1", "with at least a bachelor's degree",
  "30 cells (baseline)", "30", "Panel B, row 1",
  "with a bachelor's or master's degree"
)
bootstrap_text <- c(
  residualized = paste0(
    "run as Borjas runs it: the second-step fixed effects are removed ",
    "once, before the draws (this closely reproduces his published ",
    "p-values)"
  ),
  reestimated = paste0(
    "with the second-step fixed effects re-estimated in every draw, as a ",
    "bootstrap of the full regression does"
  )
)
subtitle_text <- c(
  residualized = "Borjas's bootstrap method",
  reestimated = "a bootstrap of the full regression"
)
source_text <- paste("Source: IPUMS, 2012–2024 1-year American Community",
                     "Survey microdata. Borjas, NBER Working Paper 36014",
                     "(2026).")
# One y-axis range for all four charts: the widest interval, rounded out to
# a multiple of 0.1
y_limit <- ceiling(10 * max(abs(c(
  bootstrap_estimates$interval_low_residualized,
  bootstrap_estimates$interval_high_residualized,
  bootstrap_estimates$interval_low_reestimated,
  bootstrap_estimates$interval_high_reestimated
)))) / 10
y_breaks <- seq(-y_limit, y_limit, by = 0.1)
y_labels <- sub("^-", "−", sprintf("%.1f", y_breaks))

# 2) One chart per set of cells and bootstrap version: estimates above, the
#    corrections switched on below, sorted from the most negative to the
#    most positive estimate; Borjas's model is a black diamond
for (chart_row in seq_len(nrow(chart_text))) {
  chart_spec <- chart_text[chart_row, ]
  cells_spec <- filter(cells_text, cells == chart_spec$cells)
  version <- chart_spec$bootstrap_version
  panel_data <- bootstrap_estimates |>
    filter(cells == chart_spec$cells) |>
    mutate(result = .data[[paste0("result_", version)]],
           p_value = .data[[paste0("p_", version)]],
           interval_low = .data[[paste0("interval_low_", version)]],
           interval_high = .data[[paste0("interval_high_", version)]]) |>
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
  # Borjas's interval in the color of his result under this bootstrap
  borjas_color <- if (borjas_row$p_value < 0.05 && borjas_row$estimate < 0) {
    result_colors[["Negative, p < 0.05"]]
  } else {
    result_colors[["Not significant"]]
  }

  # a) Estimates with 95 percent bootstrap intervals
  estimate_plot <- ggplot(corrected_rows, aes(x = position)) +
    geom_hline(yintercept = 0, color = text_color, linewidth = 0.5) +
    geom_linerange(aes(ymin = interval_low, ymax = interval_high,
                       color = result), linewidth = 0.5, alpha = 0.6,
                   show.legend = FALSE) +
    # show.legend = TRUE keeps all three legend dots when a chart has no
    # significant estimates
    geom_point(aes(y = estimate, color = result), size = 1.6,
               show.legend = TRUE) +
    geom_linerange(data = borjas_row,
                   aes(ymin = interval_low, ymax = interval_high),
                   color = borjas_color, linewidth = 0.5, alpha = 0.6) +
    geom_point(data = borjas_row, aes(y = estimate), shape = 18,
               size = 4, color = "black") +
    annotate("text", x = borjas_row$position + 2, y = borjas_row$estimate,
             label = paste0("← Borjas's model\n",
                            sub("^-", "−", sprintf("%.3f",
                                                   borjas_row$estimate)),
                            " (bootstrap p = ",
                            sprintf("%.3f", borjas_row$p_value), ")"),
             hjust = 0, vjust = 0.7, size = 3.6, lineheight = 0.9,
             family = chart_font, color = text_color) +
    annotate("text", x = 128, y = -y_limit, label = count_text, hjust = 1,
             vjust = 0, size = 3.6, lineheight = 1.1, family = chart_font,
             color = text_color) +
    scale_color_manual(values = result_colors, breaks = names(result_colors),
                       limits = names(result_colors), name = NULL,
                       drop = FALSE) +
    guides(color = guide_legend(override.aes = list(size = 4))) +
    scale_y_continuous(limits = c(-y_limit - 0.01, y_limit + 0.01),
                       breaks = y_breaks, labels = y_labels,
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
    tidyr::pivot_longer(all_of(names(correction_labels)),
                        names_to = "correction", values_to = "switched_on") |>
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

  # c) Title, description, notes, and source, as on script 07's charts
  note_text <- paste0(
    "Note: Each dot is one regression. All follow the ",
    cells_spec$cells_number, "-cell OLS specification in Borjas (2026), ",
    "Table 4, ", cells_spec$paper_row, ", except for the corrections ",
    "marked below it: native private for-profit wage and salary workers ",
    "ages 21–50 ", cells_spec$degree_text, ", earning $10,000–$590,000 ",
    "(2025 dollars), ACS 2012–2024 excluding 2020. Two-step estimator: log ",
    "earnings are first regressed on a male indicator and fixed effects for ",
    "age, metro area of work, and degree level × field × year, with person ",
    "weights; the cell-year effects are then regressed on the supply shock ",
    "with year × degree level, year × field, and degree level × field fixed ",
    "effects, weighted by the cell-year's summed person weights. The supply ",
    "shock is likely temporary foreign high-skill workers in a degree level ",
    "× field cell and year divided by the cell's native wage and salary ",
    "employment in 2010. The last correction drops the computer/IT cells ",
    "(all degree levels) from the second step. p-values and intervals are ",
    "from a wild cluster bootstrap with the null hypothesis imposed, Webb ",
    "weights, and 9,999 draws, clustered by cell, ",
    bootstrap_text[[version]], ". Intervals are the estimate plus or minus ",
    "the 95th percentile of the bootstrap |t| times the clustered standard ",
    "error."
  )
  chart <- estimate_plot / correction_plot +
    plot_layout(heights = c(3, 1.3)) +
    plot_annotation(
      title = paste(strwrap(chart_spec$title, width = 85), collapse = "\n"),
      subtitle = paste(strwrap(paste0(
        "Coefficient on the supply shock of temporary high-skill workers in ",
        "regressions of native college graduates' log real annual ",
        "earnings, 2012–2024, ", cells_spec$cells_number, "-cell model, ",
        "for all 128 combinations of seven corrections; 95 percent ",
        "intervals and p-values from ", subtitle_text[[version]]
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

  # d) Save, with the EIG logo at the bottom right, 0.45 inch tall
  ragg::agg_png(file.path(path_figures, paste0(chart_spec$file_stem, ".png")),
                width = 13.3, height = 7.8, units = "in", res = 150,
                background = "white")
  print(chart)
  grid::grid.raster(logo_image,
                    x = grid::unit(1, "npc") - grid::unit(0.28, "in"),
                    y = grid::unit(0.17, "in"),
                    height = grid::unit(0.45, "in"),
                    just = c("right", "bottom"))
  invisible(dev.off())
}

message("Done. Tables are in ", path_tables, "; charts in ",
        path_figures)
