library(RPostgres)
library(tidyverse)
library(readxl)
library(janitor)
library(tigris)
options(tigris_use_cache = TRUE)

# Connect to postgres
source("W:\\RDA Team\\R\\credentials_source.R")
con <- connect_to_db("eqb_hr1_tracker")
con_shared <-connect_to_db("rda_shared_data")

########### Copied code from rel_calfresh_enrollment.R ----
filepath <- "W:/Project/ECI/HR 1 Tracker/Data/CalFresh/Master data PUBLIC ACCESSIBLE.xlsx"
calfresh_raw <- read_excel(filepath, sheet="Monthly", skip=1, guess_max = Inf) %>%
  clean_names()

before<-"2025_06"
after<-"2026_08"

# Filter for CalFresh data June 2025/August 2026 (Sept 2026 is all NA values)
calfresh_25_26 <- calfresh_raw %>%
  filter(calendar_year %in% c(2025,2026)) %>% # most recent data is August 2026
  filter((calendar_year == 2025 & month == "June") |
           (calendar_year == 2026 & month == "August"))%>%
  mutate(month_year=ifelse(calendar_year == 2025 & month == "June", before,
                           ifelse(calendar_year == 2026 & month == "August", after, "Did not recode"
                           )))

# Data on number of persons in CalFresh and percent change from June 2025 to August 2026
enrollment <- calfresh_25_26 %>%
  select(county, month_year, cal_fresh_persons) %>%
  pivot_wider(
    names_from = month_year,
    values_from = cal_fresh_persons,
    names_prefix = "calfresh_enrollment_persons_",
    names_glue = "calfresh_enrollment_persons_{month_year}") %>%
  mutate(calfresh_enrollment_persons_pct_change = (calfresh_enrollment_persons_2026_08 / calfresh_enrollment_persons_2025_06 - 1)  * 100)

# QA: Looking at data on number of households, and caseloads by age + race. Note that
# the households is always much greater than the number of caseloads. I do not understand
# why so I don't trust the age+race columns.

enrollment_cases <- calfresh_25_26 %>%
  select(county, month_year, caseload_race_ethnicity_total) %>%
  pivot_wider(
    names_from = month_year,
    values_from = caseload_race_ethnicity_total,
    names_glue = "calfresh_enrollment_caseload_{month_year}") %>%
  mutate(calfresh_enrollment_caseload_pct_change = (calfresh_enrollment_caseload_2026_08 / calfresh_enrollment_caseload_2025_06 - 1)  * 100)

# Percent change in enrollment by persons is very different from percent change in 
# enrollment by caseloads

enrollment_households <- calfresh_25_26 %>%
  select(county, month_year, cal_fresh_households) %>%
  pivot_wider(
    names_from = month_year,
    values_from = cal_fresh_households,
    names_glue = "calfresh_enrollment_household_{month_year}") %>%
  mutate(calfresh_enrollment_household_pct_change = (calfresh_enrollment_household_2026_08 / calfresh_enrollment_household_2025_06 - 1)  * 100)

# Percent change in enrollment by persons and households are both mostly negative
compare <- enrollment %>%
  left_join(enrollment_cases) %>%
  left_join(enrollment_households) %>%
  select(county, contains("pct_change"))

########### Read in raw CalFresh data, master file ----

# Data from https://www.cdss.ca.gov/inforesources/data-portal/research-and-data/calfresh-data-dashboard
filepath <- "W:/Project/ECI/HR 1 Tracker/Data/CalFresh/Master data PUBLIC ACCESSIBLE.xlsx"
calfresh_master_raw <- read_excel(filepath, sheet="Monthly", skip=1, guess_max = Inf) %>%
  clean_names()

# Filter for CalFresh data July 2026
calfresh_master <- calfresh_master_raw %>%
  select(county, date, month, calendar_year, 
         cal_fresh_households, # looks similar to totals (cell 459) for "household contacts" in race/ethnicity file
         contains("caseload_race_ethnicity")) %>%
  filter(calendar_year == 2026  & month == "July") %>%
  mutate(across(
    starts_with("caseload_race_ethnicity_") & !ends_with("_total"),
    ~ if_else(caseload_race_ethnicity_total > 0,
              .x / caseload_race_ethnicity_total * 100,
              NA_real_),
    .names = "{.col}_rate"
  ))

# QA: Summing across the nine race/ethnicity columns basically gives the same number as the total.
calfresh_check <- calfresh_master_raw %>%
  select(county, date, month, calendar_year, 
         contains("caseload_race_ethnicity")) %>%
  filter(calendar_year == 2026  & month == "July") %>%
  mutate(
    race_sum = rowSums(
      across(starts_with("caseload_race_ethnicity_") & !ends_with("_total")),
      na.rm = TRUE
    ),
    race_diff = race_sum - caseload_race_ethnicity_total,
    matches = race_sum == caseload_race_ethnicity_total
  )

aian_master <- calfresh_master %>%
  select(county, caseload_race_ethnicity_total, contains("american_indian"))

########### Read in raw CalFresh data, race/ethnicity file, July 2026 ----

# Data from https://www.cdss.ca.gov/inforesources/data-portal/research-and-data/calfresh-data-dashboard
filepath <- "W:/Project/ECI/HR 1 Tracker/Data/CalFresh/CF358F July 2026.xlsx"
calfresh_race_raw <- read_excel(filepath, sheet="Data_External 358F", skip=5, guess_max = Inf) %>%
  clean_names()

aian_race <- calfresh_race_raw %>%
  select(county_name, cell_3, cell_9) %>%
  rename(county=county_name,
         total = cell_3,
         aian_count = cell_9) %>%
  mutate(across(c(total, aian_count), as.numeric)) %>%
  mutate(aian_rate = aian_count/total*100)

########### Compare CalFresh master file and race/ethnicity file, July 2026 ----
aian_compare <- full_join(aian_master, aian_race)  

# Let's use the race/ethnicity file so there's less NAs for the rates. The rates across
# both files are somewhat similar.