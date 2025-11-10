# ==============================================================================
# HW2: Replication and Extension - CLEAN VERSION
# Part 1: TWFE Analysis
# Part 2: Sun-Abraham Analysis  
# Part 3: Pre-Trend Analysis
# Part 4: Data Structure Diagnostics
# Part 5: Interrupted Time Series Analysis
# ==============================================================================

# 1. SETUP =====================================================================
rm(list=ls())

# Set working directory (modify as needed)
setwd("/storage/work/fxs5261/hw2")

# Load packages
library(dplyr)
library(ggplot2)
library(purrr)
library(fixest)
library(stringr)
library(tidyr)
library(broom)
library(kableExtra)

# Create output directories
dir.create("extension", showWarnings = FALSE)

# 2. DATA LOADING ==============================================================
cat("\nLoading data...\n")
ABcombined <- readRDS("ABcombined.rds")

# Create ONLY rural subset (main analysis)
cat("Creating rural subset...\n")
ABcombined_rural <- ABcombined %>% filter(urbrur == "Rural")

cat("Rural sample:", nrow(ABcombined_rural), "observations\n")
cat("Data preparation complete.\n")

# 3. MODEL SPECIFICATIONS ======================================================

cat("\nDefining model functions...\n")

# TWFE Baseline specification
twfe_base <- function(outcome, dataset) {
  formula_str <- paste(outcome, "~ inside + ever_inside + 
                       news_radio + news_tv + news_paper + 
                       election_year + nightlights_present +
                       cash_income + food + water + medical + age + gender + education | 
                       country_name + year")
  formula <- as.formula(formula_str)
  
  model <- feols(formula, 
                 data = dataset, 
                 vcov = ~ea_code)
  
  return(model)
}

# TWFE Country trends specification
twfe_trends <- function(outcome, dataset) {
  formula_str <- paste(outcome, "~ inside + ever_inside + 
                       news_radio + news_tv + news_paper + 
                       election_year + nightlights_present +
                       cash_income + food + water + medical + age + gender + education | 
                       country_name[year] + year")
  formula <- as.formula(formula_str)
  
  model <- feols(formula, 
                 data = dataset, 
                 vcov = ~ea_code)
  
  return(model)
}

# Sun-Abraham Baseline specification
sa_base <- function(outcome, dataset) {
  formula_str <- paste(outcome, "~ sunab(first_inside, time_to_inside) + 
                       news_radio + news_tv + news_paper + election_year + nightlights_present +
                       cash_income + food + water + medical + age + gender + education | 
                       country_name + year")
  formula <- as.formula(formula_str)
  
  model <- feols(formula, 
                 data = dataset, 
                 vcov = ~ea_code)
  
  return(summary(model, agg = "ATT"))
}

# Sun-Abraham Country trends specification
sa_trends <- function(outcome, dataset) {
  formula_str <- paste(outcome, "~ sunab(first_inside, time_to_inside) + 
                       news_radio + news_tv + news_paper + election_year + nightlights_present +
                       cash_income + food + water + medical + age + gender + education | 
                       country_name[year] + year")
  formula <- as.formula(formula_str)
  
  model <- feols(formula, 
                 data = dataset, 
                 vcov = ~ea_code)
  
  return(summary(model, agg = "ATT"))
}

# 4. DEFINE OUTCOMES ===========================================================

# Focus on main trust outcomes
dependent_vars <- c("new_mean_trust", "new_mean_trust_2", "new_mean_trust_bin",
                    "trust_pres", "trust_police", "trust_ec", "trust_courts")

cat("Will estimate models for", length(dependent_vars), "outcomes\n")

# ==============================================================================
# PART 1: TWFE ANALYSIS
# ==============================================================================

cat("\n", rep("=", 80), "\n", sep="")
cat("PART 1: TWFE ANALYSIS\n")
cat(rep("=", 80), "\n", sep="")

cat("\nRunning TWFE baseline models...\n")

# TWFE Baseline
twfe_base_results <- lapply(dependent_vars, function(var) {
  cat("  Processing:", var, "\n")
  model <- twfe_base(var, ABcombined_rural)
  list(variable = var, model = model)
})

cat("\nRunning TWFE models with country trends...\n")

# TWFE Country trends
twfe_trends_results <- lapply(dependent_vars, function(var) {
  cat("  Processing:", var, "\n")
  model <- twfe_trends(var, ABcombined_rural)
  list(variable = var, model = model)
})

# Extract TWFE results
cat("\nExtracting TWFE results...\n")

extract_coef <- function(model_list, term_name = "inside") {
  map_df(model_list, function(x) {
    coef_table <- as.data.frame(summary(x$model)$coeftable)
    coef_table$term <- rownames(coef_table)
    
    coef_table %>%
      filter(term == term_name) %>%
      mutate(
        outcome = x$variable,
        estimate = Estimate,
        std.error = `Std. Error`,
        statistic = `t value`,
        p.value = `Pr(>|t|)`,
        conf.low = Estimate - 1.96 * `Std. Error`,
        conf.high = Estimate + 1.96 * `Std. Error`
      ) %>%
      select(outcome, estimate, std.error, statistic, p.value, conf.low, conf.high)
  })
}

twfe_base_coefs <- extract_coef(twfe_base_results, "inside") %>%
  mutate(specification = "TWFE Baseline")

twfe_trends_coefs <- extract_coef(twfe_trends_results, "inside") %>%
  mutate(specification = "TWFE + Country Trends")

# ==============================================================================
# PART 2: SUN-ABRAHAM ANALYSIS
# ==============================================================================

cat("\n", rep("=", 80), "\n", sep="")
cat("PART 2: SUN-ABRAHAM ANALYSIS\n")
cat(rep("=", 80), "\n", sep="")

cat("\nRunning Sun-Abraham baseline models...\n")

sa_base_results <- lapply(dependent_vars, function(var) {
  cat("  Processing:", var, "\n")
  model <- sa_base(var, ABcombined_rural)
  list(variable = var, model = model)
})

cat("\nRunning Sun-Abraham models with country trends...\n")

sa_trends_results <- lapply(dependent_vars, function(var) {
  cat("  Processing:", var, "\n")
  model <- sa_trends(var, ABcombined_rural)
  list(variable = var, model = model)
})

# Extract Sun-Abraham results
cat("\nExtracting Sun-Abraham results...\n")

sa_base_coefs <- extract_coef(sa_base_results, "ATT") %>%
  mutate(specification = "Sun-Abraham Baseline")

sa_trends_coefs <- extract_coef(sa_trends_results, "ATT") %>%
  mutate(specification = "Sun-Abraham + Country Trends")

# Combine all results
all_results <- bind_rows(
  twfe_base_coefs,
  twfe_trends_coefs,
  sa_base_coefs,
  sa_trends_coefs
) %>%
  mutate(
    outcome_label = case_when(
      outcome == "new_mean_trust" ~ "Mean Trust",
      outcome == "new_mean_trust_2" ~ "Mean Trust (ex. President)",
      outcome == "new_mean_trust_bin" ~ "Mean Trust (Binary)",
      outcome == "trust_pres" ~ "Trust: President",
      outcome == "trust_police" ~ "Trust: Police",
      outcome == "trust_ec" ~ "Trust: Electoral Commission",
      outcome == "trust_courts" ~ "Trust: Courts",
      TRUE ~ outcome
    ),
    significance = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      p.value < 0.1 ~ "†",
      TRUE ~ ""
    )
  )

# Display main results
cat("\n", rep("=", 80), "\n", sep="")
cat("REPLICATION RESULTS - MAIN FINDINGS\n")
cat(rep("=", 80), "\n\n", sep="")

main_trust_results <- all_results %>%
  filter(outcome %in% c("new_mean_trust", "new_mean_trust_2", "new_mean_trust_bin")) %>%
  select(outcome_label, specification, estimate, std.error, p.value, significance) %>%
  mutate(
    estimate = round(estimate, 4),
    std.error = round(std.error, 4),
    p.value = ifelse(p.value < 0.001, "<0.001", round(p.value, 4))
  )

print(as.data.frame(main_trust_results), row.names = FALSE)

cat("\n", rep("-", 80), "\n", sep="")
cat("Significance: *** p<0.001, ** p<0.01, * p<0.05, † p<0.1\n")
cat(rep("=", 80), "\n\n", sep="")

# Save results
cat("Saving replication results...\n")

saveRDS(all_results, file = "replication_results_lean.rds")
save(twfe_base_results, twfe_trends_results, sa_base_results, sa_trends_results,
     file = "replication_models_lean.RData")
write.csv(all_results, file = "replication_results_lean.csv", row.names = FALSE)

# Create coefficient plot
cat("\nCreating coefficient plot...\n")

p_coef <- all_results %>%
  filter(outcome %in% c("new_mean_trust", "new_mean_trust_2", "new_mean_trust_bin")) %>%
  ggplot(aes(x = outcome_label, y = estimate, color = specification)) +
  geom_point(position = position_dodge(width = 0.5), size = 3) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), 
                position = position_dodge(width = 0.5), 
                width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  coord_flip() +
  labs(
    title = "Effect of Mobile Coverage on Political Trust (Rural Africa)",
    subtitle = "Comparison of TWFE and Sun-Abraham Estimators",
    x = "",
    y = "Coefficient Estimate",
    color = "Specification"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave("replication_coefficient_plot.png", p_coef, width = 10, height = 6, dpi = 300)

# ==============================================================================
# PART 3: PRE-TREND ANALYSIS (Event Study)
# ==============================================================================

cat("\n\n", rep("=", 80), "\n", sep="")
cat("PART 3: PRE-TREND ANALYSIS (Event Study)\n")
cat(rep("=", 80), "\n\n", sep="")

# Event study function
event_study <- function(outcome, dataset) {
  formula_str <- paste(outcome, "~ sunab(first_inside, time_to_inside) + 
                       news_radio + news_tv + news_paper + election_year + nightlights_present +
                       cash_income + food + water + medical + age + gender + education | 
                       country_name[year] + year")
  formula <- as.formula(formula_str)
  
  model <- feols(formula, data = dataset, vcov = ~ea_code)
  return(model)
}

# Run event studies
cat("Running event study models...\n")

pretrend_outcomes <- c("new_mean_trust", "new_mean_trust_2", "trust_pres")

event_study_results <- lapply(pretrend_outcomes, function(var) {
  cat("  Processing:", var, "\n")
  model <- event_study(var, ABcombined_rural)
  list(variable = var, model = model)
})

# Extract event study coefficients
extract_event_coefs <- function(model_obj) {
  coef_table <- as.data.frame(summary(model_obj$model)$coeftable)
  coef_table$term <- rownames(coef_table)
  
  event_coefs <- coef_table %>%
    filter(grepl("^time_to_inside::", term)) %>%
    mutate(
      estimate = Estimate,
      std.error = `Std. Error`,
      p.value = `Pr(>|t|)`,
      conf.low = Estimate - 1.96 * `Std. Error`,
      conf.high = Estimate + 1.96 * `Std. Error`,
      outcome = model_obj$variable,
      relative_time = as.numeric(gsub("time_to_inside::", "", term))
    ) %>%
    select(outcome, relative_time, estimate, std.error, p.value, conf.low, conf.high)
  
  return(event_coefs)
}

event_study_coefs <- map_df(event_study_results, extract_event_coefs)

# Pre-trend test
cat("\n", rep("=", 80), "\n", sep="")
cat("PRE-TREND ANALYSIS RESULTS\n")
cat(rep("=", 80), "\n\n", sep="")

pretrend_coefs <- event_study_coefs %>%
  filter(relative_time < 0) %>%
  arrange(outcome, relative_time)

pretrend_summary <- pretrend_coefs %>%
  group_by(outcome) %>%
  summarise(
    n_preperiods = n(),
    mean_estimate = mean(estimate),
    max_abs_estimate = max(abs(estimate)),
    n_significant = sum(p.value < 0.05),
    .groups = "drop"
  )

cat("Pre-treatment coefficients summary:\n")
print(as.data.frame(pretrend_summary), row.names = FALSE)

# Event study plot
plot_data <- event_study_coefs %>%
  mutate(
    outcome_label = case_when(
      outcome == "new_mean_trust" ~ "Mean Trust",
      outcome == "new_mean_trust_2" ~ "Mean Trust (ex. President)",
      outcome == "trust_pres" ~ "Trust: President",
      TRUE ~ outcome
    ),
    period_type = ifelse(relative_time < 0, "Pre-treatment", "Post-treatment")
  )

p_event <- plot_data %>%
  filter(relative_time >= -10 & relative_time <= 10) %>%
  ggplot(aes(x = relative_time, y = estimate)) +
  geom_point(aes(color = period_type), size = 2) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high, color = period_type), 
                width = 0.3, alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "red", alpha = 0.5) +
  facet_wrap(~outcome_label, ncol = 1, scales = "free_y") +
  scale_color_manual(values = c("Pre-treatment" = "blue", "Post-treatment" = "red")) +
  labs(
    title = "Event Study: Dynamic Effects of Mobile Coverage",
    subtitle = "Pre-treatment coefficients test parallel trends assumption",
    x = "Years Relative to Coverage Entry",
    y = "Coefficient Estimate",
    color = "Period"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

ggsave("event_study_pretrends.png", p_event, width = 10, height = 8, dpi = 300)

# Save pre-trend results
saveRDS(event_study_coefs, file = "event_study_results_lean.rds")
save(event_study_results, file = "event_study_models_lean.RData")
write.csv(pretrend_coefs, file = "pretrend_coefficients.csv", row.names = FALSE)

# ==============================================================================
# PART 4: DATA STRUCTURE DIAGNOSTICS
# ==============================================================================

cat("\n\n", rep("=", 80), "\n", sep="")
cat("PART 4: DATA STRUCTURE DIAGNOSTICS\n")
cat(rep("=", 80), "\n\n", sep="")

# Diagnostic 1: Panel Structure ================================================

cat("DIAGNOSTIC 1: Panel Structure at Different Levels\n")
cat(rep("-", 80), "\n\n", sep="")

# EA level
ea_panel_structure <- ABcombined_rural %>%
  group_by(ea_code) %>%
  summarise(
    n_rounds = n_distinct(round),
    rounds_present = paste(sort(unique(round)), collapse = ", "),
    .groups = "drop"
  )

ea_panel_summary <- ea_panel_structure %>%
  count(n_rounds, name = "n_eas") %>%
  mutate(pct_eas = (n_eas / sum(n_eas)) * 100)

cat("EA-Level Panel Structure:\n")
print(ea_panel_summary)
cat("Total EAs:", nrow(ea_panel_structure), "\n")
cat("EAs in multiple rounds:", sum(ea_panel_structure$n_rounds > 1), "\n")
cat("% with panel structure:", round(mean(ea_panel_structure$n_rounds > 1) * 100, 2), "%\n\n")

# Country level
country_panel_structure <- ABcombined_rural %>%
  group_by(country_name) %>%
  summarise(
    n_rounds = n_distinct(round),
    rounds_present = paste(sort(unique(round)), collapse = ", "),
    .groups = "drop"
  )

country_panel_summary <- country_panel_structure %>%
  count(n_rounds, name = "n_countries") %>%
  mutate(pct_countries = (n_countries / sum(n_countries)) * 100)

cat("Country-Level Panel Structure:\n")
print(country_panel_summary)
cat("Total countries:", nrow(country_panel_structure), "\n")
cat("Countries in multiple rounds:", sum(country_panel_structure$n_rounds > 1), "\n")
cat("% with panel structure:", round(mean(country_panel_structure$n_rounds > 1) * 100, 2), "%\n\n")

# Comparison table
panel_comparison <- data.frame(
  Level = c("EA", "Country"),
  Total_Units = c(nrow(ea_panel_structure), nrow(country_panel_structure)),
  Units_in_Multiple_Rounds = c(
    sum(ea_panel_structure$n_rounds > 1),
    sum(country_panel_structure$n_rounds > 1)
  ),
  Pct_Panel_Structure = c(
    round(mean(ea_panel_structure$n_rounds > 1) * 100, 2),
    round(mean(country_panel_structure$n_rounds > 1) * 100, 2)
  ),
  Max_Rounds = c(max(ea_panel_structure$n_rounds), max(country_panel_structure$n_rounds)),
  Avg_Rounds = c(round(mean(ea_panel_structure$n_rounds), 2), 
                 round(mean(country_panel_structure$n_rounds), 2))
)

cat("Panel Structure Comparison:\n")
print(panel_comparison)

write.csv(panel_comparison, "extension/panel_structure_comparison.csv", row.names = FALSE)

# Diagnostic 2: Coverage Variation =============================================

cat("\n\nDIAGNOSTIC 2: Coverage Variation Within Units\n")
cat(rep("-", 80), "\n\n", sep="")

ea_coverage_variation <- ABcombined_rural %>%
  group_by(ea_code) %>%
  summarise(
    n_rounds = n_distinct(round),
    coverage_values = n_distinct(inside),
    has_variation = coverage_values > 1,
    .groups = "drop"
  )

coverage_summary <- ea_coverage_variation %>%
  summarise(
    total_eas = n(),
    eas_appearing_once = sum(n_rounds == 1),
    eas_appearing_multiple = sum(n_rounds > 1),
    eas_with_variation = sum(has_variation),
    pct_with_variation = round(mean(has_variation) * 100, 4)
  )

cat("EA Coverage Variation Summary:\n")
print(coverage_summary)

# Ghana example
ghana_example <- ABcombined_rural %>%
  filter(country_name == "Ghana") %>%
  group_by(ea_code, round, year) %>%
  summarise(
    inside = max(inside),
    mean_trust = mean(new_mean_trust, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(ea_code) %>%
  summarise(
    n_rounds = n(),
    rounds_observed = paste(round, collapse = ", "),
    coverage_pattern = paste(inside, collapse = " → "),
    coverage_varies = n_distinct(inside) > 1,
    .groups = "drop"
  ) %>%
  head(15)

cat("\n\nExample EAs from Ghana (first 15):\n")
print(as.data.frame(ghana_example), row.names = FALSE)

write.csv(ghana_example, "extension/ghana_ea_examples.csv", row.names = FALSE)

# Diagnostic 3: Country-Year Lags ==============================================

cat("\n\nDIAGNOSTIC 3: Country-Year Lag Creation\n")
cat(rep("-", 80), "\n\n", sep="")

# Aggregate to country-year
country_year_data <- ABcombined_rural %>%
  group_by(country_name, year, round) %>%
  summarise(
    mean_trust = mean(new_mean_trust, na.rm = TRUE),
    trust_pres = mean(trust_pres, na.rm = TRUE),
    prop_covered = mean(inside, na.rm = TRUE),
    n_eas = n_distinct(ea_code),
    n_respondents = n(),
    .groups = "drop"
  ) %>%
  arrange(country_name, year)

cat("Country-Year Data: ", nrow(country_year_data), " observations\n")
cat("Countries: ", n_distinct(country_year_data$country_name), "\n")
cat("Years: ", min(country_year_data$year), "-", max(country_year_data$year), "\n\n")

# Create lags
country_year_lagged <- country_year_data %>%
  arrange(country_name, year) %>%
  group_by(country_name) %>%
  mutate(
    trust_lag1 = dplyr::lag(mean_trust, n = 1, order_by = year),
    coverage_lag1 = dplyr::lag(prop_covered, n = 1, order_by = year),
    trust_change = mean_trust - trust_lag1,
    lag_exists = !is.na(trust_lag1)
  ) %>%
  ungroup()

# Verify lags work
lag_check <- country_year_lagged %>%
  filter(lag_exists) %>%
  summarise(
    n_with_lag = n(),
    n_trust_different = sum(abs(trust_change) > 0.0001),
    pct_trust_different = mean(abs(trust_change) > 0.0001) * 100
  )

cat("Lag Verification:\n")
print(lag_check)

# Summary
lag_summary <- country_year_lagged %>%
  summarise(
    total_obs = n(),
    obs_with_lag = sum(lag_exists, na.rm = TRUE),
    pct_with_lag = round(mean(lag_exists, na.rm = TRUE) * 100, 2),
    mean_abs_change = round(mean(abs(trust_change), na.rm = TRUE), 4)
  )

cat("\nLag Creation Summary:\n")
print(lag_summary)

# Ghana example
cat("\nGhana Over Time:\n")
ghana_detail <- country_year_lagged %>%
  filter(country_name == "Ghana") %>%
  select(year, round, mean_trust, trust_lag1, trust_change) %>%
  mutate(across(where(is.numeric), ~round(., 4)))

print(as.data.frame(ghana_detail), row.names = FALSE)

# Save
write.csv(country_year_data, "extension/country_year_data.csv", row.names = FALSE)
write.csv(country_year_lagged, "extension/country_year_lagged.csv", row.names = FALSE)

# Diagnostic Summary
cat("\n\n", rep("=", 80), "\n", sep="")
cat("DIAGNOSTIC SUMMARY\n")
cat(rep("=", 80), "\n\n", sep="")

cat("KEY FINDINGS:\n\n")
cat("1. EA-LEVEL: ", sprintf("%.2f%%", panel_comparison$Pct_Panel_Structure[1]), 
    " with panel structure → Dynamic panel NOT feasible\n", sep="")
cat("2. COUNTRY-LEVEL: ", sprintf("%.2f%%", panel_comparison$Pct_Panel_Structure[2]), 
    " with panel structure → ITS IS feasible\n", sep="")
cat("3. COVERAGE VARIATION: ", sprintf("%.4f%%", coverage_summary$pct_with_variation), 
    " of EAs vary (spatial, not temporal)\n\n", sep="")
cat(rep("=", 80), "\n\n", sep="")

# ==============================================================================
# PART 5: INTERRUPTED TIME SERIES ANALYSIS
# ==============================================================================

cat(rep("=", 80), "\n", sep="")
cat("PART 5: INTERRUPTED TIME SERIES ANALYSIS\n")
cat(rep("=", 80), "\n\n", sep="")

# Identify interruption points (50% coverage threshold)
coverage_threshold <- 0.50

interruption_points <- country_year_data %>%
  group_by(country_name) %>%
  arrange(year) %>%
  mutate(
    crossed_threshold = prop_covered >= coverage_threshold,
    first_cross = cumsum(crossed_threshold) == 1
  ) %>%
  filter(first_cross) %>%
  slice(1) %>%
  select(country_name, interruption_year = year) %>%
  ungroup()

cat("Countries with identifiable interruption: ", nrow(interruption_points), "\n\n", sep="")

# Prepare ITS data
its_data <- country_year_data %>%
  left_join(interruption_points, by = "country_name") %>%
  mutate(
    has_interruption = !is.na(interruption_year),
    post_coverage = ifelse(has_interruption, year >= interruption_year, FALSE),
    time_centered = year - 2007,
    time_since_coverage = ifelse(post_coverage, year - interruption_year, 0)
  ) %>%
  filter(has_interruption) %>%
  group_by(country_name) %>%
  filter(n() >= 4) %>%
  ungroup()

cat("ITS data: ", nrow(its_data), " obs, ", n_distinct(its_data$country_name), " countries\n\n", sep="")

# ITS Model
cat("Running ITS regression...\n")

its_model <- feols(mean_trust ~ time_centered + post_coverage + time_since_coverage | 
                     country_name,
                   data = its_data,
                   vcov = ~country_name)

cat("\nITS Model Results:\n")
print(summary(its_model))

# Extract coefficients with defensive coding
its_coefs <- summary(its_model)$coeftable
coef_names <- rownames(its_coefs)

# Find coefficient names (handle TRUE/FALSE suffix)
post_coef_name <- coef_names[grepl("post_coverage", coef_names)]

if(length(post_coef_name) == 0) {
  cat("\nWARNING: Could not find post_coverage coefficient\n")
  beta2_level <- NA
} else {
  beta2_level <- its_coefs[post_coef_name, "Estimate"]
}

beta1_trend <- its_coefs["time_centered", "Estimate"]
beta3_slope <- its_coefs["time_since_coverage", "Estimate"]

cat("\n\nEstimated Effects:\n")
cat("  Pre-coverage trend: ", round(beta1_trend, 4), "\n", sep="")
cat("  Level change at threshold: ", round(beta2_level, 4), "\n", sep="")
cat("  Slope change post-coverage: ", round(beta3_slope, 4), "\n\n", sep="")

# Robustness: Country-specific trends
its_model_trends <- feols(mean_trust ~ time_centered + post_coverage + 
                            time_since_coverage | 
                            country_name[time_centered],
                          data = its_data,
                          vcov = ~country_name)

cat("ITS Model with Country Trends:\n")
print(summary(its_model_trends))

# Country-specific ITS
country_specific_its <- its_data %>%
  group_by(country_name) %>%
  filter(n() >= 4) %>%
  do({
    mod <- tryCatch({
      lm(mean_trust ~ time_centered + post_coverage + time_since_coverage, data = .)
    }, error = function(e) NULL)
    
    if(!is.null(mod)) {
      coefs <- coef(mod)
      post_name <- names(coefs)[grepl("post_coverage", names(coefs))]
      data.frame(
        level_change = ifelse(length(post_name) > 0, coefs[post_name], NA),
        slope_change = coefs["time_since_coverage"]
      )
    } else {
      data.frame(level_change = NA, slope_change = NA)
    }
  }) %>%
  ungroup()

cat("\n\nCountry-Specific Effects:\n")
print(as.data.frame(country_specific_its %>% select(country_name, level_change, slope_change)))

# Visualizations
cat("\nCreating ITS visualizations...\n")

# Select countries for plots
selected_countries <- its_data %>%
  group_by(country_name) %>%
  summarise(
    n_obs = n(),
    n_pre = sum(!post_coverage),
    n_post = sum(post_coverage),
    .groups = "drop"
  ) %>%
  filter(n_pre >= 2 & n_post >= 2) %>%
  arrange(desc(n_obs)) %>%
  slice(1:4)

# Country-specific plots
its_plot_data <- its_data %>%
  filter(country_name %in% selected_countries$country_name) %>%
  group_by(country_name) %>%
  mutate(
    fitted_values = predict(lm(mean_trust ~ time_centered + post_coverage + 
                                 time_since_coverage))
  ) %>%
  ungroup()

p_its_countries <- ggplot(its_plot_data, aes(x = year, y = mean_trust)) +
  geom_point(aes(color = post_coverage), size = 3) +
  geom_line(aes(y = fitted_values), color = "blue", size = 1) +
  geom_vline(aes(xintercept = interruption_year), 
             linetype = "dashed", color = "red") +
  facet_wrap(~country_name, ncol = 2, scales = "free_y") +
  scale_color_manual(values = c("FALSE" = "#3498db", "TRUE" = "#e74c3c"),
                     labels = c("Pre-coverage", "Post-coverage")) +
  labs(
    title = "Interrupted Time Series: Country-Level Trust Trends",
    subtitle = "Vertical line marks 50% coverage threshold",
    x = "Year",
    y = "Mean Political Trust",
    color = "Period"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

ggsave("extension/its_country_plots.png", p_its_countries, width = 12, height = 8, dpi = 300)

# Forest plot
forest_data <- country_specific_its %>%
  filter(!is.na(level_change)) %>%
  arrange(level_change)

p_forest <- ggplot(forest_data, 
                   aes(x = reorder(country_name, level_change), y = level_change)) +
  geom_point(size = 3, color = "#e74c3c") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_hline(yintercept = beta2_level, linetype = "solid", color = "#2c3e50") +
  coord_flip() +
  labs(
    title = "Country-Specific Level Changes at Coverage Threshold",
    x = "",
    y = "Level Change in Trust"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

ggsave("extension/its_forest_plot.png", p_forest, width = 10, height = 8, dpi = 300)

# Aggregate plot
aggregate_trajectory <- its_data %>%
  mutate(fitted_full = predict(its_model, newdata = .)) %>%
  group_by(year, post_coverage) %>%
  summarise(
    mean_trust = mean(mean_trust),
    fitted = mean(fitted_full),
    .groups = "drop"
  )

avg_interruption <- median(its_data$interruption_year, na.rm = TRUE)

p_its_aggregate <- ggplot(aggregate_trajectory, aes(x = year, y = mean_trust)) +
  geom_point(aes(color = post_coverage), size = 4) +
  geom_line(aes(y = fitted), color = "blue", size = 1.5) +
  geom_vline(xintercept = avg_interruption, linetype = "dashed", color = "red") +
  scale_color_manual(values = c("FALSE" = "#3498db", "TRUE" = "#e74c3c"),
                     labels = c("Pre-coverage", "Post-coverage")) +
  labs(
    title = "Aggregate Interrupted Time Series: Rural Political Trust",
    subtitle = "Average across countries with coverage expansion",
    x = "Year",
    y = "Mean Political Trust",
    color = "Period"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

ggsave("extension/its_aggregate_plot.png", p_its_aggregate, width = 10, height = 6, dpi = 300)

# Save ITS results
save(its_model, its_model_trends, file = "extension/its_models.RData")
write.csv(country_specific_its, "extension/its_country_specific_results.csv", row.names = FALSE)

# Summary table
its_coefs_trends <- summary(its_model_trends)$coeftable
post_name_trends <- rownames(its_coefs_trends)[grepl("post_coverage", rownames(its_coefs_trends))]

its_summary <- data.frame(
  Specification = c("Baseline ITS", "Country Trends"),
  Level_Change = c(
    round(beta2_level, 4),
    round(its_coefs_trends[post_name_trends, "Estimate"], 4)
  ),
  Slope_Change = c(
    round(beta3_slope, 4),
    round(its_coefs_trends["time_since_coverage", "Estimate"], 4)
  )
)

write.csv(its_summary, "extension/its_summary_table.csv", row.names = FALSE)

cat("\n", rep("=", 80), "\n", sep="")
cat("ITS ANALYSIS COMPLETE\n")
cat(rep("=", 80), "\n", sep="")
cat("\nKey Findings:\n")
cat("- Level change at threshold: ", round(beta2_level, 4), "\n", sep="")
cat("- Slope change: ", round(beta3_slope, 4), "\n", sep="")
cat("- Countries analyzed: ", n_distinct(its_data$country_name), "\n\n", sep="")

# ==============================================================================
# FINAL SUMMARY
# ==============================================================================

cat(rep("=", 80), "\n", sep="")
cat("ANALYSIS COMPLETE\n")
cat(rep("=", 80), "\n\n", sep="")

cat("Files created:\n")
cat("  Replication:\n")
cat("    - replication_results_lean.rds/csv\n")
cat("    - replication_models_lean.RData\n")
cat("    - replication_coefficient_plot.png\n")
cat("    - event_study_results_lean.rds\n")
cat("    - event_study_pretrends.png\n\n")
cat("  Extension:\n")
cat("    - extension/panel_structure_comparison.csv\n")
cat("    - extension/country_year_data.csv\n")
cat("    - extension/its_models.RData\n")
cat("    - extension/its_country_specific_results.csv\n")
cat("    - extension/its_*.png (3 plots)\n\n")

cat("Session Info:\n")
print(sessionInfo())

cat("\n", rep("=", 80), "\n", sep="")
cat("END OF SCRIPT\n")
cat(rep("=", 80), "\n", sep="")
