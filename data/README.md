# Data sources

The scripts use municipality-level inputs from Socialstyrelsen, Statistics Sweden (SCB), and the E-hälsa surveys.

Place the following inputs in `data/raw/`:

- `population_municipality_total_2012_2024.xlsx` — SCB population by municipality, sex and year.
- `Antal_bistandsmottagare_inklusive_barn_0-65plus.xlsx` — Socialstyrelsen recipient counts.
- `2012-2024.xlsx` — registered unemployment from SCB STATIV. Check the workbook's update-date metadata against the 2024 column.
- `adm_adoption_cohorts.csv` — municipality code and provisional first observed adoption year. A blank year means no recorded adoption by 2024.
- `household_totals_2012_2024.csv` — optional verified municipality-year household totals.

Input datasets and analysis outputs are not distributed in this repository.
