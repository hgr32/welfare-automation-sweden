# Municipal social assistance and ADM in Sweden, 2012-2024
library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args)) args[1] else Sys.getenv("WELFARE_DATA_DIR", "data/raw")
output_dir <- if (length(args) > 1) args[2] else Sys.getenv("WELFARE_OUTPUT_DIR", "data/derived")
years <- as.character(2012:2024)

# Keep Swedish characters and the actual hyphens in municipality names.
norm_name <- function(x) {
  x <- stringi::stri_trans_nfc(as.character(x))
  x <- str_replace_all(x, "[\\u00AD\\u2010\\u2011\\u2012\\u2013\\u2014]", "-")
  str_squish(str_replace_all(x, "[\\u00A0\\u202F]", " "))
}

clean_number <- function(x) {
  x <- norm_name(x)
  x[x %in% c("", "X", "--", "..", ".", "NA", "N/A")] <- NA
  x <- str_replace_all(x, " ", "")
  x <- str_replace(x, ",", ".")
  value <- suppressWarnings(as.numeric(x))
  if (any(!is.na(x) & !is.finite(value))) stop("Unrecognised numeric value in the source data")
  value
}

# 1. Population
# The source has separate rows for men and women, with merged region labels.
pop_raw <- read_excel(file.path(data_dir, "population_municipality_total_2012_2024.xlsx"),
                      sheet = "BE0101A9", skip = 2, col_names = FALSE,
                      col_types = "text")
stopifnot(identical(as.character(unlist(pop_raw[1, 4:16], use.names = FALSE)), years))
pop_wide <- pop_raw[-1, 1:16]
names(pop_wide) <- c("region", "age", "sex", years)

pop_wide <- fill(pop_wide, region, age)
pop_wide <- pop_wide %>%
  filter(str_detect(region, "^[0-9]{4} "), tolower(age) == "total",
         tolower(sex) %in% c("men", "women"))

pop_wide$kommun_code <- str_sub(pop_wide$region, 1, 4)
pop_wide$kommun_name <- norm_name(str_sub(pop_wide$region, 6))
pop_wide$sex <- tolower(pop_wide$sex)

pop_long <- select(pop_wide, kommun_code, kommun_name, sex, all_of(years))
pop_long <- pivot_longer(pop_long, all_of(years),
                         names_to = "year", values_to = "population")
pop_long$year <- as.integer(pop_long$year)
pop_long$population <- clean_number(pop_long$population)

pop <- pivot_wider(pop_long, names_from = sex, values_from = population,
                   names_prefix = "pop_")
pop$pop_total <- pop$pop_men + pop$pop_women
kommun_map <- distinct(pop, kommun_code, kommun_name)
stopifnot(nrow(pop) == 3770, nrow(kommun_map) == 290,
          !anyDuplicated(kommun_map$kommun_code),
          !anyDuplicated(kommun_map$kommun_name),
          !anyNA(pop$pop_total), all(pop$pop_total > 0))

# 2. Number of social assistance recipients (published all-age total)
rec_raw <- read_excel(file.path(data_dir, "Antal_bistandsmottagare_inklusive_barn_0-65plus.xlsx"),
                      sheet = "Tabell", skip = 1, col_types = "text")

rec_wide <- select(rec_raw, Region, all_of(years))
rec_wide$kommun_name <- norm_name(rec_wide$Region)
rec_wide <- inner_join(rec_wide, kommun_map, by = "kommun_name")
rec_wide <- select(rec_wide, kommun_code, all_of(years))

recipients <- pivot_longer(rec_wide, -kommun_code,
                           names_to = "year", values_to = "recipients")
recipients$year <- as.integer(recipients$year)
recipients$recipients <- clean_number(recipients$recipients)

# 3. Registered unemployment, measured in percent
# Check the saved workbook's update-date metadata before final inference.
u_raw <- read_excel(file.path(data_dir, "2012-2024.xlsx"), sheet = "000001TC",
                    skip = 1, col_types = "text")
names(u_raw)[1] <- "region"
u_wide <- filter(u_raw, str_detect(region, "^[0-9]{4} "))
u_wide$kommun_code <- str_sub(u_wide$region, 1, 4)
u_wide <- filter(u_wide, kommun_code %in% kommun_map$kommun_code)

unemp <- select(u_wide, kommun_code, all_of(years))
unemp <- pivot_longer(unemp, -kommun_code,
                      names_to = "year", values_to = "unemployment_rate")
unemp$year <- as.integer(unemp$year)
unemp$unemployment_rate <- clean_number(unemp$unemployment_rate)
stopifnot(all(is.na(unemp$unemployment_rate) | between(unemp$unemployment_rate, 0, 100)))

# 4. Adoption years, including the manually documented early adopters
# Adoption years are provisional; NA means no recorded adoption by 2024.
cohorts <- read_csv(file.path(data_dir, "adm_adoption_cohorts.csv"),
                    col_types = cols(kommun_code = col_character(),
                                     adoption_year = col_integer()),
                    show_col_types = FALSE)
stopifnot(nrow(problems(cohorts)) == 0,
          nrow(cohorts) == 290, !anyDuplicated(cohorts$kommun_code),
          setequal(cohorts$kommun_code, kommun_map$kommun_code),
          all(is.na(cohorts$adoption_year) | cohorts$adoption_year %in% c(2017, 2019:2024)))
if (!"coding_status" %in% names(cohorts)) cohorts$coding_status <- "not_revalidated"

# 5. Combine the sources by municipality and year.
# Keep the complete panel; missing outcomes are handled during estimation.
keys <- c("kommun_code", "year")
# Check matching keys before merging.
stopifnot(!anyDuplicated(pop[keys]), !anyDuplicated(recipients[keys]),
          !anyDuplicated(unemp[keys]))
stopifnot(nrow(recipients) == nrow(pop), nrow(unemp) == nrow(pop),
          nrow(anti_join(pop, recipients, by = keys)) == 0,
          nrow(anti_join(pop, unemp, by = keys)) == 0)

panel <- left_join(pop, recipients, by = keys)
panel <- left_join(panel, unemp, by = keys)
panel <- left_join(panel, select(cohorts, kommun_code, adoption_year, coding_status),
                   by = "kommun_code")

# Use verified household totals only; do not sum suppressed category counts.
hh_path <- file.path(data_dir, "household_totals_2012_2024.csv")
if (file.exists(hh_path)) {
  hh <- read_csv(hh_path, col_types = cols(kommun_code = col_character()),
                 show_col_types = FALSE)
  hh <- select(hh, all_of(keys), households)
  stopifnot(!anyDuplicated(hh[keys]),
            all(is.na(hh$households) | (is.finite(hh$households) & hh$households >= 0)),
            nrow(hh) == nrow(panel),
            nrow(anti_join(panel, hh, by = keys)) == 0)
  panel <- left_join(panel, hh, by = keys)
} else {
  panel$households <- NA_real_
}

# Calculate the outcome and keep treatment on from the year of adoption.
panel$recip_rate <- 1000 * panel$recipients / panel$pop_total
panel$treatment_adm <- 0L
treated_rows <- !is.na(panel$adoption_year) & panel$year >= panel$adoption_year
panel$treatment_adm[treated_rows] <- 1L
panel <- arrange(panel, kommun_code, year)

stopifnot(nrow(panel) == 3770, !anyDuplicated(panel[keys]),
          all(panel$pop_total == panel$pop_men + panel$pop_women))

# Inspect the merged panel.
cat("Municipality-year observations:", nrow(panel), "\n")
cat("Observed recipiency rates:", sum(!is.na(panel$recip_rate)), "\n")

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(panel, file.path(output_dir, "panel_clean.csv"), na = "")
