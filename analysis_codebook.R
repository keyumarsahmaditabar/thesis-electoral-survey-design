## ============================================
## 0. Setup: install and load packages
## ============================================

# Run this ONCE (first time only):
# install.packages(c("tidyverse", "janitor", "viridis", "scales"))

library(tidyverse)
library(janitor)
library(viridis)
library(scales)
library(officer)
library(flextable)
library(gridExtra)
library(grid)

## ============================================
## 1. Load your codebook
## ============================================

# Make sure "codebook.csv" is in your project folder
codebook <- read_csv("codebook.csv")

# View structure
glimpse(codebook)

## ============================================
## 2. Clean and prepare variables
## ============================================

codebook <- codebook |>
  clean_names() |>
  filter(!(is.na(survey) & is.na(question_stem))) |>
  mutate(
    survey = factor(survey),
    measurement_level = factor(measurement_level),
    scale_family_harmonized = factor(scale_family_harmonized),
    scale_points_harmonized = factor(scale_points_harmonized),
    admin_mode = factor(admin_mode),
    battery_structure = factor(battery_structure),
    classification_domain_harmonized = factor(classification_domain_harmonized),
    response_format_broad = factor(response_format_broad)
  )

## ============================================
## 3. Helper functions
## ============================================

# Frequency table
freq_table <- function(data, var) {
  data |>
    count({{ var }}) |>
    mutate(pct = percent(n / sum(n))) |>
    arrange(desc(n))
}

# Crosstab table
crosstab <- function(data, row_var, col_var) {
  data |>
    count({{ row_var }}, {{ col_var }}) |>
    group_by({{ row_var }}) |>
    mutate(
      row_total = sum(n),
      row_pct = percent(n / row_total)
    ) |>
    ungroup()
}

# Plot theme
theme_thesis <- function() {
  theme_minimal(base_size = 12) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.minor = element_blank()
    )
}

# Heatmap function
heatmap_plot <- function(data, x_var, y_var, title) {
  data |>
    count({{ x_var }}, {{ y_var }}) |>
    ggplot(aes(x = {{ x_var }}, y = {{ y_var }}, fill = n)) +
    geom_tile(color = "grey30") +
    scale_fill_viridis(option = "plasma", name = "Count") +
    labs(title = title, x = NULL, y = NULL) +
    theme_thesis()
}

## ============================================
## 4. DESCRIPTIVE TABLES
## ============================================

tbl_measurement_level       <- freq_table(codebook, measurement_level)
tbl_scale_family            <- freq_table(codebook, scale_family_harmonized)
tbl_scale_points            <- freq_table(codebook, scale_points_harmonized)
tbl_admin_mode              <- freq_table(codebook, admin_mode)
tbl_battery_structure       <- freq_table(codebook, battery_structure)
tbl_domain                 <- freq_table(codebook, classification_domain_harmonized)
tbl_response_format         <- freq_table(codebook, response_format_broad)
tbl_survey                  <- freq_table(codebook, survey)

# View tables
tbl_measurement_level
tbl_scale_family
tbl_admin_mode
tbl_domain

## ============================================
## 5. CROSSTABS
## ============================================

# Required cross-tabs
ct_measurement_survey  <- crosstab(codebook, measurement_level, survey)
ct_scalefamily_survey  <- crosstab(codebook, scale_family_harmonized, survey)
ct_scalepoints_survey  <- crosstab(codebook, scale_points_harmonized, survey)
ct_admin_survey        <- crosstab(codebook, admin_mode, survey)

# Added to match analytical strategy
ct_battery_survey      <- crosstab(codebook, battery_structure, survey)

# Domain linkages
ct_domain_measurement  <- crosstab(codebook, classification_domain_harmonized, measurement_level)
ct_domain_scalefamily  <- crosstab(codebook, classification_domain_harmonized, scale_family_harmonized)
ct_domain_response     <- crosstab(codebook, classification_domain_harmonized, response_format_broad)

# View an example
ct_measurement_survey

## ============================================
## 6. BAR CHARTS (OVERALL)
## ============================================

p_items_per_survey <- ggplot(codebook, aes(x = survey)) +
  geom_bar() +
  labs(title = "Items per Survey") +
  theme_thesis()

p_measurement_level <- ggplot(codebook, aes(x = measurement_level)) +
  geom_bar() +
  labs(title = "Measurement Level Distribution") +
  theme_thesis()

p_scale_family <- ggplot(codebook, aes(x = scale_family_harmonized)) +
  geom_bar() +
  labs(title = "Scale Family (Harmonized)") +
  theme_thesis()

p_domains <- ggplot(codebook, aes(x = classification_domain_harmonized)) +
  geom_bar() +
  labs(title = "Classification Domains") +
  theme_thesis()

# Optional (but useful)
p_response_format <- ggplot(codebook, aes(x = response_format_broad)) +
  geom_bar() +
  labs(title = "Response Format (Broad)") +
  theme_thesis()

p_battery_structure <- ggplot(codebook, aes(x = battery_structure)) +
  geom_bar() +
  labs(title = "Battery Structure") +
  theme_thesis()

p_scale_points <- ggplot(codebook, aes(x = scale_points_harmonized)) +
  geom_bar() +
  labs(title = "Scale Points (Harmonized)") +
  theme_thesis()

## ============================================
## 7. GROUPED BAR CHARTS
## ============================================

p_scale_family_by_survey <- codebook |>
  count(survey, scale_family_harmonized) |>
  ggplot(aes(x = survey, y = n, fill = scale_family_harmonized)) +
  geom_col(position = "dodge") +
  labs(title = "Scale Families by Survey") +
  theme_thesis()

p_admin_mode_by_survey <- codebook |>
  count(survey, admin_mode) |>
  ggplot(aes(x = survey, y = n, fill = admin_mode)) +
  geom_col(position = "dodge") +
  labs(title = "Administration Mode by Survey") +
  theme_thesis()

## ============================================
## 8. HEAT MAPS
## ============================================

p_heat_scale_survey <- heatmap_plot(
  codebook,
  survey,
  scale_family_harmonized,
  "Heatmap: Scale Family × Survey"
)

p_heat_admin_survey <- heatmap_plot(
  codebook,
  survey,
  admin_mode,
  "Heatmap: Admin Mode × Survey"
)

p_heat_battery_survey <- heatmap_plot(
  codebook,
  survey,
  battery_structure,
  "Heatmap: Battery Structure × Survey"
)

p_heat_domain_scale <- heatmap_plot(
  codebook,
  scale_family_harmonized,
  classification_domain_harmonized,
  "Heatmap: Domain × Scale Family"
)

p_heat_domain_measurement <- heatmap_plot(
  codebook,
  measurement_level,
  classification_domain_harmonized,
  "Heatmap: Domain × Measurement Level"
)

## ============================================
## 9. EXPORT FIGURES FOR YOUR THESIS
## ============================================

# --- Overall bar charts ---
ggsave("fig_items_per_survey.png",      p_items_per_survey,      width = 6, height = 4, dpi = 300)
ggsave("fig_measurement_level.png",     p_measurement_level,     width = 6, height = 4, dpi = 300)
ggsave("fig_scale_family.png",          p_scale_family,          width = 7, height = 4, dpi = 300)
ggsave("fig_domains.png",               p_domains,               width = 7, height = 4, dpi = 300)
ggsave("fig_response_format.png",       p_response_format,       width = 7, height = 4, dpi = 300)
ggsave("fig_battery_structure.png",     p_battery_structure,     width = 7, height = 4, dpi = 300)
ggsave("fig_scale_points.png",          p_scale_points,          width = 6, height = 4, dpi = 300)

# --- Grouped bar charts ---
ggsave("fig_scale_family_by_survey.png", p_scale_family_by_survey, width = 7, height = 4, dpi = 300)
ggsave("fig_admin_mode_by_survey.png",   p_admin_mode_by_survey,   width = 7, height = 4, dpi = 300)

# --- Heatmaps ---
ggsave("fig_heat_scale_survey.png",        p_heat_scale_survey,        width = 7, height = 4, dpi = 300)
ggsave("fig_heat_admin_survey.png",        p_heat_admin_survey,        width = 7, height = 4, dpi = 300)
ggsave("fig_heat_battery_survey.png",      p_heat_battery_survey,      width = 7, height = 4, dpi = 300)
ggsave("fig_heat_domain_scale.png",        p_heat_domain_scale,        width = 7, height = 4, dpi = 300)
ggsave("fig_heat_domain_measurement.png",  p_heat_domain_measurement,  width = 7, height = 4, dpi = 300)

## ============================================
## 10. EXPORT ALL TABLES TO WORD (DOCX)
## ============================================

save_table_docx <- function(df, filename, title) {
  doc <- read_docx()
  doc <- body_add_par(doc, title, style = "heading 1")
  doc <- body_add_flextable(doc, flextable(df))
  print(doc, target = filename)
}

# ----- Frequency tables -----
save_table_docx(tbl_measurement_level, "tbl_measurement_level.docx", "Measurement Levels")
save_table_docx(tbl_scale_family, "tbl_scale_family.docx", "Scale Families")
save_table_docx(tbl_scale_points, "tbl_scale_points.docx", "Scale Points")
save_table_docx(tbl_admin_mode, "tbl_admin_mode.docx", "Administration Modes")
save_table_docx(tbl_battery_structure, "tbl_battery_structure.docx", "Battery Structure")
save_table_docx(tbl_domain, "tbl_domain.docx", "Classification Domains")
save_table_docx(tbl_response_format, "tbl_response_format.docx", "Response Format (Broad)")
save_table_docx(tbl_survey, "tbl_survey.docx", "Surveys")

# ----- Crosstab tables -----
save_table_docx(ct_measurement_survey,  "ct_measurement_survey.docx",  "Measurement Level × Survey")
save_table_docx(ct_scalefamily_survey,  "ct_scalefamily_survey.docx",  "Scale Family × Survey")
save_table_docx(ct_scalepoints_survey,  "ct_scalepoints_survey.docx",  "Scale Points × Survey")
save_table_docx(ct_admin_survey,        "ct_admin_survey.docx",        "Admin Mode × Survey")
save_table_docx(ct_battery_survey,      "ct_battery_survey.docx",      "Battery Structure × Survey")
save_table_docx(ct_domain_measurement,  "ct_domain_measurement.docx",  "Domain × Measurement Level")
save_table_docx(ct_domain_scalefamily,  "ct_domain_scalefamily.docx",  "Domain × Scale Family")
save_table_docx(ct_domain_response,     "ct_domain_response.docx",     "Domain × Response Format")

## ============================================
## 11. EXPORT ALL TABLES TO PNG (IMAGES)
## ============================================

save_table_png <- function(df, filename, title = NULL, width = 8, height = 4) {
  # Turn the data frame into a table grob (grid object)
  tg <- tableGrob(df)
  
  # If you want a title on top of the table in the image
  if (!is.null(title)) {
    title_grob <- grid::textGrob(title, gp = grid::gpar(fontsize = 14, fontface = "bold"))
    tg <- gridExtra::arrangeGrob(title_grob, tg, ncol = 1, heights = c(0.2, 0.8))
  }
  
  # Save as PNG using ggsave
  ggsave(
    filename = filename,
    plot = tg,
    width = width,
    height = height,
    dpi = 300
  )
}

# ----- Frequency tables as PNG -----
save_table_png(tbl_measurement_level,  "tbl_measurement_level.png",  "Measurement Levels")
save_table_png(tbl_scale_family,       "tbl_scale_family.png",       "Scale Families")
save_table_png(tbl_scale_points,       "tbl_scale_points.png",       "Scale Points")
save_table_png(tbl_admin_mode,         "tbl_admin_mode.png",         "Administration Modes")
save_table_png(tbl_battery_structure,  "tbl_battery_structure.png",  "Battery Structure")
save_table_png(tbl_domain,             "tbl_domain.png",             "Classification Domains")
save_table_png(tbl_response_format,    "tbl_response_format.png",    "Response Format (Broad)")
save_table_png(tbl_survey,             "tbl_survey.png",             "Surveys")

# ----- Crosstab tables as PNG -----

save_table_png <- function(df, filename, title = NULL, width = 8, height = 4) {
  tg <- tableGrob(df)
  
  if (!is.null(title)) {
    title_grob <- grid::textGrob(title, gp = grid::gpar(fontsize = 14, fontface = "bold"))
    tg <- gridExtra::arrangeGrob(title_grob, tg, ncol = 1, heights = c(0.2, 0.8))
  }
  
  ggsave(
    filename = filename,
    plot = tg,
    width = width,
    height = height,
    dpi = 300
  )
}


save_table_png(tbl_measurement_level,  "tbl_measurement_level.png",  "Measurement Levels")
save_table_png(tbl_scale_family,       "tbl_scale_family.png",       "Scale Families")
save_table_png(tbl_scale_points,       "tbl_scale_points.png",       "Scale Points")
save_table_png(tbl_admin_mode,         "tbl_admin_mode.png",         "Administration Modes")
save_table_png(tbl_battery_structure,  "tbl_battery_structure.png",  "Battery Structure")
save_table_png(tbl_domain,             "tbl_domain.png",             "Classification Domains")
save_table_png(tbl_response_format,    "tbl_response_format.png",    "Response Format (Broad)")
save_table_png(tbl_survey,             "tbl_survey.png",             "Surveys")



## ============================================
## 12. CHI-SQUARE TESTS (ASSOCIATION TESTS)
## ============================================

# Helper: build contingency table from codebook
make_xtab <- function(data, row_var, col_var) {
  data |>
    dplyr::count({{ row_var }}, {{ col_var }}) |>
    tidyr::pivot_wider(
      names_from = {{ col_var }},
      values_from = n,
      values_fill = 0
    ) |>
    tibble::column_to_rownames(var = rlang::as_name(rlang::enquo(row_var))) |>
    as.matrix()
}

# Helper: safe chi-square test (examiner-proof)
run_chi_safe <- function(xtab, test_name) {
  xtab <- as.matrix(xtab)
  res <- suppressWarnings(stats::chisq.test(xtab))
  
  tibble::tibble(
    test = test_name,
    chi_sq = as.numeric(res$statistic),
    df = as.numeric(res$parameter),
    p_value = as.numeric(res$p.value),
    note = ifelse(any(res$expected < 5), "Some expected counts < 5", "")
  )
}

# --- Build contingency tables ---
xtab_scalefamily_survey <- make_xtab(codebook, scale_family_harmonized, survey)
xtab_measurement_survey <- make_xtab(codebook, measurement_level, survey)
xtab_admin_survey       <- make_xtab(codebook, admin_mode, survey)
xtab_domain_scalefamily <- make_xtab(codebook, classification_domain_harmonized, scale_family_harmonized)
xtab_domain_measurement <- make_xtab(codebook, classification_domain_harmonized, measurement_level)

# --- Run chi-square tests ---
chi_results <- dplyr::bind_rows(
  run_chi_safe(xtab_scalefamily_survey, "Scale family × Survey programme"),
  run_chi_safe(xtab_measurement_survey, "Measurement level × Survey programme"),
  run_chi_safe(xtab_admin_survey,       "Survey mode × Survey programme"),
  run_chi_safe(xtab_domain_scalefamily, "Classification domain × Scale family"),
  run_chi_safe(xtab_domain_measurement, "Classification domain × Measurement level")
) |>
  dplyr::mutate(
    p_value = format.pval(p_value, digits = 3, eps = 0.001)
  )

# View results
chi_results



## ============================================
## 13. EXPORT CHI-SQUARE RESULTS TO WORD (DOCX)
## ============================================

# Ensure required packages are loaded
library(officer)
library(flextable)

# Function to export chi-square results to Word
save_chi_docx <- function(df, filename, title) {
  
  # Create Word document
  doc <- read_docx()
  
  # Add title
  doc <- body_add_par(
    doc,
    title,
    style = "heading 1"
  )
  
  # Create a formatted table
  ft <- flextable(df) |>
    autofit() |>
    bold(part = "header") |>
    align(align = "center", part = "all")
  
  # Add table to document
  doc <- body_add_flextable(doc, ft)
  
  # Save file
  print(doc, target = filename)
}

# ---- Export chi-square results ----
save_chi_docx(
  chi_results,
  "tbl_chi_square_results.docx",
  "Chi-square Tests of Association Between Survey Design Features"
)
