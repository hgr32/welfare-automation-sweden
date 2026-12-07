# Automated decision-making and social assistance in Swedish municipalities
# Usage: Rscript 02_did_analysis.R panel_clean.csv analysis_outputs

library(readr)
library(dplyr)
library(fixest)

args <- commandArgs(trailingOnly = TRUE)
input_csv <- if (length(args) >= 1) args[1] else "panel_clean.csv"
output_dir <- if (length(args) >= 2) args[2] else "analysis_outputs"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Prepare the municipality-year panel
panel <- read_csv(input_csv, col_types = cols(kommun_code = col_character()), show_col_types = FALSE)
stopifnot(
  nrow(problems(panel)) == 0, nrow(panel) == 290 * 13, n_distinct(panel$kommun_code) == 290,
  all(!is.na(panel$kommun_code) & grepl("^[0-9]{4}$", panel$kommun_code)),
  all(panel$year %in% 2012:2024),
  !anyDuplicated(panel[c("kommun_code", "year")]),
  nrow(distinct(panel, kommun_code, adoption_year)) == 290,
  all(is.na(panel$adoption_year) | panel$adoption_year %in% 2013:2024)
)

# Total municipal population and recipiency rate
total <- panel$pop_men + panel$pop_women
stopifnot(
  identical(is.na(panel$pop_total), is.na(total)),
  all(panel$pop_total == total, na.rm = TRUE),
  all(is.na(panel$pop_total) | panel$pop_total > 0),
  all(is.na(panel$recipients) | panel$recipients >= 0)
)
rate <- panel$recipients / panel$pop_total * 1000
if ("recip_rate" %in% names(panel)) {
  rate_diff <- abs(panel$recip_rate - rate)
  stopifnot(identical(is.na(panel$recip_rate), is.na(rate)),
            all(rate_diff < 0.000001, na.rm = TRUE))
}
panel$recip_rate <- rate
expected_treatment <- as.integer(!is.na(panel$adoption_year) &
                                 panel$year >= panel$adoption_year)
stopifnot(all(panel$treatment_adm == expected_treatment))

# Compute last year's treatment on the complete panel before dropping missing outcomes.
panel <- arrange(panel, kommun_code, year)
panel <- panel %>%
  group_by(kommun_code) %>%
  mutate(treatment_lag = dplyr::lag(treatment_adm)) %>%
  ungroup()

panel$ever_treated <- as.integer(!is.na(panel$adoption_year))
panel$event_time <- panel$year - panel$adoption_year

# Pool the early and late event-time observations; retain never-treated controls.
panel$event_bin <- panel$event_time
panel$event_bin[which(panel$event_time < -8)] <- -8
panel$event_bin[which(panel$event_time > 4)] <- 4
panel$event_bin[panel$ever_treated == 0] <- -1

panel$cohort_sa <- panel$adoption_year
panel$cohort_sa[is.na(panel$cohort_sa)] <- 9999L

# 2. Two-way fixed effects, clustered by municipality
base <- filter(panel, is.finite(recip_rate))
ctrl <- filter(base, is.finite(unemployment_rate))
lag_data <- filter(ctrl, year > 2012)
m_base <- feols(recip_rate ~ treatment_adm | kommun_code + year,
                data = base, vcov = ~kommun_code)
m_control <- feols(recip_rate ~ treatment_adm + unemployment_rate | kommun_code + year,
                   data = ctrl, vcov = ~kommun_code)
m_lag <- feols(recip_rate ~ treatment_lag + unemployment_rate | kommun_code + year,
               data = lag_data, vcov = ~kommun_code)
# 3. Event studies
# Never-treated municipalities have zero event interactions. Reference: year -1.
# The endpoints -8 and +4 pool observations outside those boundaries.
m_event <- feols(recip_rate ~ i(event_bin, ever_treated, ref = -1) + unemployment_rate |
                   kommun_code + year, data = ctrl, vcov = ~kommun_code)
# The sentinel 9999 lies outside the study years and represents never treated.
stopifnot(all(na.omit(unique(ctrl$adoption_year)) %in% ctrl$year))
m_sa <- feols(recip_rate ~ sunab(cohort_sa, year, ref.p = -1) + unemployment_rate |
                kommun_code + year, data = ctrl, vcov = ~kommun_code)

# 4. Robustness checks for the lagged model
data_2016 <- filter(lag_data, year >= 2016)
data_2018 <- filter(lag_data, year >= 2018)
m_2016 <- feols(recip_rate ~ treatment_lag + unemployment_rate | kommun_code + year,
                data = data_2016, vcov = ~kommun_code)
m_2018 <- feols(recip_rate ~ treatment_lag + unemployment_rate | kommun_code + year,
                data = data_2018, vcov = ~kommun_code)

# Check whether the highest 1% of recipiency rates drive the estimates.
q99 <- quantile(lag_data$recip_rate, 0.99, names = FALSE)
data_trim <- filter(lag_data, recip_rate <= q99)
m_trim <- feols(recip_rate ~ treatment_lag + unemployment_rate | kommun_code + year,
                data = data_trim, vcov = ~kommun_code)

m_weighted <- feols(recip_rate ~ treatment_lag + unemployment_rate | kommun_code + year,
                    data = lag_data, vcov = ~kommun_code, weights = ~pop_total)

# Split municipalities at the median of their average population, 2012-2024.
# Each municipality stays in the same size group throughout the panel.
municipality_size <- panel %>%
  group_by(kommun_code) %>%
  summarise(mean_pop = mean(pop_total, na.rm = TRUE), .groups = "drop")
median_pop <- median(municipality_size$mean_pop)
municipality_size$size_group <- ifelse(
  municipality_size$mean_pop <= median_pop, "Small", "Large"
)

lag_size <- left_join(lag_data, municipality_size, by = "kommun_code")
small_data <- filter(lag_size, size_group == "Small")
large_data <- filter(lag_size, size_group == "Large")

m_small <- feols(recip_rate ~ treatment_lag + unemployment_rate | kommun_code + year,
                 data = small_data, vcov = ~kommun_code)
m_large <- feols(recip_rate ~ treatment_lag + unemployment_rate | kommun_code + year,
                 data = large_data, vcov = ~kommun_code)

# Alternative dependent variables (counts)
m_recipients <- feols(recipients ~ treatment_lag + unemployment_rate | kommun_code + year,
                      data = filter(panel, year > 2012), vcov = ~kommun_code)
robust <- list("2016-2024" = m_2016, "2018-2024" = m_2018,
               "Upper 1% trimmed" = m_trim, "Population weighted" = m_weighted,
               "Small municipalities" = m_small, "Large municipalities" = m_large,
               "Recipient count" = m_recipients)
# Include household counts only when a verified source supplied usable values.
if ("households" %in% names(panel)) {
  household_data <- filter(panel, year > 2012, is.finite(households),
                           is.finite(unemployment_rate), !is.na(treatment_lag))
  if (nrow(household_data) > 0 && n_distinct(household_data$treatment_lag) == 2) {
    m_households <- feols(households ~ treatment_lag + unemployment_rate | kommun_code + year,
                          data = household_data, vcov = ~kommun_code)
    robust[["Household count"]] <- m_households
  }
}

# 5. Results
main <- list("Baseline" = m_base, "Controls" = m_control, "Lagged" = m_lag)
writeLines(capture.output(etable(main)), file.path(output_dir, "baseline_models.txt"))
writeLines(capture.output(etable(robust)), file.path(output_dir, "robustness_models.txt"))
writeLines(capture.output(summary(m_sa, agg = "att")), file.path(output_dir, "sun_abraham_att.txt"))
writeLines(capture.output(etable(m_event, m_sa)), file.path(output_dir, "event_study_models.txt"))

png(file.path(output_dir, "twfe_event_study.png"), width = 1200, height = 800, res = 140)
iplot(m_event, xlab = "Years relative to adoption", ylab = "Recipients per 1,000 residents")
dev.off()
png(file.path(output_dir, "sun_abraham_event_study.png"), width = 1200, height = 800, res = 140)
iplot(m_sa, xlab = "Years relative to adoption", ylab = "Recipients per 1,000 residents")
dev.off()

# ADM cohort dates remain provisional until the survey data are reviewed.
