# Set up workspace------------------------------------------

library(dplyr)
library(RPostgres)
library(tidyr)
library(tidycensus)
library(readxl)
library(stringr)
library(sf)
library(tigris)
library(rpostgis)
library(purrr)
library(readr)
library(ggplot2)
library(lubridate)

# Connect to postgres

source("W:\\RDA Team\\R\\credentials_source.R")

con <- connect_to_db("eqb_hr1_tracker")
con_shared<-connect_to_db("rda_shared_data")
drv <- dbDriver("PostgreSQL")

# Read in tables from postgres:

medical_race_raw<-dbGetQuery(con_shared, "SELECT * FROM health.cchs_medical_eligibles_race_age_county_2010_26")

# Read in california counties using tigris so I can join to my relational table: 
ca_counties <- counties(
  state = "CA",
  year = 2026,
  cb = FALSE
)

# Get total enrollment not by race:

medical_enrollment<-medical_race_raw%>%
  group_by(month_of_eligibility, county)%>%
  summarise(total=sum(total_eligibles))%>%
  ungroup()

# Set up projection analysis--------------------------------------

# Set baseline date variables

baseline_date <- as.Date("2025-06-01") # same baseline used in all our analysis tables
model_start <- as.Date("2024-01-01") # start date: note this was validated by EQB/Cal Budget Center
end_date <- as.Date("2026-10-01") # end date: most recent month/year of data


# Prep df for regression

enrollment_df <- medical_enrollment %>%
  mutate(month = ym(month_of_eligibility)) %>% # convert column to ym date format
  select(county, month, enrollment = total) %>% # select columns of interest
  group_by(county) %>%
  complete(month = seq.Date(as.Date("2010-01-01"),end_date, by = "month")) %>% # creates a row for every month for every county, including October 2025, with NA for missing enrollment values. This way the month/years that have NA values are not completely missing
  arrange(month) %>%
  ungroup() %>%
  mutate(
    time = (year(month) - 2010) * 12 + month(month) - 1) # number of months that have elapsed since January 1 2024, which is earliest month/year in our data. We want the calendar dates to be a continuous numeric variable that can be used in a regression model to estimate how Medi-Cal enrollment changes over time.

# Analysis: Projection using historical rate of change----------------------------------

df <- enrollment_df %>%
  group_by(county) %>% # model for each county separately
  group_modify(~ {
    
    # Select the window of historical enrollment data to base trends off of, or the 'before HR 1' window of time
    pre_data <- .x %>%
      filter(
        month >= model_start,
        month <= baseline_date,
        !is.na(enrollment) # exclude NA enrollment data
      )
    
    # Get actual enrollment at baseline:  number of Medi-Cal enrollees in June 2025 for each county
    
    baseline <- .x %>%
      filter(month == baseline_date) %>%
      pull(enrollment)
    
    # Skip counties with insufficient data
    if (nrow(pre_data) < 12 || # Does the county have fewer than 12 months of valid enrollment values
        length(baseline) != 1 || # Is there not exactly one enrollment observation for June 2025 (baseline)?
        anyNA(baseline)) { # 	Is the June 2025 (baseline) enrollment count missing?
      
      return(.x %>%
               mutate(
                 projected_enrollment = NA_real_,
                 enrollment_gap = NA_real_,
                 enrollment_gap_pct = NA_real_
               ))
    }
    
    # Now create simple linear regression to identify the straight line that best describes the relationship between time and Medi-Cal enrollment during the historical period.
    
    pre_model <- lm(
      enrollment ~ time,
      data = pre_data
    )
    
    # Extract monthly enrollment trend or the slope of the linear regression line: This will tell us how many enrollees the county historically gained or lost per month, on average, according to the fitted linear trend.
    
    monthly_trend <- unname(coef(pre_model)["time"])
    
    # Get baseline time: How many months passed between the pre-data (Jan 2024) and the baseline time (June 2025) 
    baseline_time <- .x %>%
      filter(month == baseline_date) %>%
      pull(time)
    
    # Project enrollment starting at June 2025:
    # the formula is essentially: baseline enrollment +  monthly trend (the slope of the linear regression) * months since baseline) to essentially say, using the rate generated from our linear model, and we apply that rate to subsequent time after our baseline, what would projected enrollment be? 
    
    .x %>%
      mutate(
        projected_enrollment = if_else(
          month >= baseline_date,
          baseline + monthly_trend * (time - baseline_time),
          NA_real_
        ),
        
        # Then calculate gaps between projected enrollment and the real enrollment data
        enrollment_gap =
          enrollment - projected_enrollment,
        # enrollment gap percentage is better because takes into account diff population sizes for the counties
        enrollment_gap_pct =
          100 * enrollment_gap / projected_enrollment
      ) }) %>%
  ungroup()%>%
  left_join(ca_counties%>%select(GEOID, NAME), by=c("county"="NAME"))%>% # get county GEOIDs
  mutate(geolevel="county")%>%
  rename("county_name"="county",
         "county_geoid"="GEOID")%>%
  select(-geometry)%>% # Remove geom column
  select(county_geoid, county_name, geolevel, everything())

# Push table to postgres----------------------------

# make sure no trailing spaces anywhere

names(df) <- gsub(" ", "", names(df))

df <- df %>%
  mutate(across(where(is.character), ~ replace(.x, .x == " ", "")))

# set column types

charvect <- rep("numeric", ncol(df))
charvect <- replace(charvect, c(1, 2, 3,4), c("varchar"))
names(charvect) <- names(df)

# set table info

table_name <- "analysis_medical_enrollment_projection_jan27"
schema <- "data"
indicator <- "Analysis of medi-cal enrollment versus projection based on regression modeling."
source <- "R script:W:\\Project\\ECI\\HR 1 Tracker\\Github\\JZ\\HR1_Tracker\\Analysis\\rel_medical_totenrollment_county_jan27.R"
qa_filepath <- "W:\\Project\\ECI\\HR 1 Tracker\\Documentation\\QA_analysis_medical_enrollment_projection.docx"
table_comment <- paste0(indicator, source)

# push to postgres

dbWriteTable(con,     
             DBI::Id(schema = schema, table = table_name),
             df,
             overwrite = TRUE, row.names = FALSE,
             field.types = charvect)

# add meta data

column_names <- colnames(df) # Get column names

column_comments <- c(
  'county geoid',
  'county name',
  'geolevel',
  'month of enrollment',
  'number of months that have elapsed since January 1 2024, which is earliest month/year in our data. We want the calendar dates to be a continuous numeric variable that can be used in a regression model to estimate how Medi-Cal enrollment changes over time',
  'Projected medi-cal enrollment after June 2025',
  'Gap in enrollees projected and actual medi-cal enrollment after June 2025',
  'Percent gap in enrollees from projected and actual enrollment after June 2025')

add_table_comments(con, schema, table_name, indicator, source, qa_filepath, column_names, column_comments)

# Explore summary stats to add to publication-----------------------------------

statewide_stats <- df %>%
  filter(
    county_name == "STATEWIDE",
    month > baseline_date,
    month <= end_date
  ) %>%
  summarise(
    n_months = sum(!is.na(enrollment_gap)),
    
    # Enrollment gap (number of enrollees)
    min_gap = min(enrollment_gap, na.rm = TRUE),
    max_gap = max(enrollment_gap, na.rm = TRUE),
    mean_gap = mean(enrollment_gap, na.rm = TRUE),
    median_gap = median(enrollment_gap, na.rm = TRUE),
    sd_gap = sd(enrollment_gap, na.rm = TRUE),
    
    # Enrollment gap (percent)
    min_gap_pct = min(enrollment_gap_pct, na.rm = TRUE),
    max_gap_pct = max(enrollment_gap_pct, na.rm = TRUE),
    mean_gap_pct = mean(enrollment_gap_pct, na.rm = TRUE),
    median_gap_pct = median(enrollment_gap_pct, na.rm = TRUE),
    sd_gap_pct = sd(enrollment_gap_pct, na.rm = TRUE)
  )

