# Libraries
library(tidyverse)
library(here)
library(DBI)
library(duckdb)
library(assertthat)

# Parameters
file_schedule <- here("data-raw/eoir/EOIR Case Data 2026-0901/EOIR Case Data/tbl_schedule.csv")
file_schedule_clean <- here("data-raw/eoir/clean_tbl_schedule.csv")
file_judge_directory <- here("data-output/intermediate/judge_directory_production.csv")
file_schedule_type <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tbllookupSchedule_Type.csv")
file_out <- here("data-output/intermediate/hearings.rds")

# Code

## Read in the schedule type
schedule_type <- read_tsv(file_schedule_type)
assert_that(nrow(problems(schedule_type)) == 0)

## Read in judge_directory
judge_directory <- read_csv(file_judge_directory) 

## Query the schedule data as a DB
con <- dbConnect(duckdb())

status <- system(
  paste(
    "LC_ALL=C tr -d '\\000\\r' <",
    shQuote(file_schedule),
    "| LC_ALL=C awk -F '\\t'",
    shQuote('
      NR == 1 {expected = NF}
      NF == expected {print; next}
      NF == 11 {pending = $0; next}
      NF == 20 && pending != "" {
        print pending $0
        pending = ""
        repaired++
        next
      }
      {exit 1}
      END {
        if (pending != "" || repaired != 1) exit 1
      }
    '),
    ">",
    shQuote(file_schedule_clean)
  )
)

assert_that(status == 0)

dbExecute(con, sprintf("
  CREATE TABLE schedule AS
  SELECT * FROM read_csv(
    '%s',
    delim = '\t',
    header = true,
    all_varchar = true,
    null_padding = true,
    strict_mode = false,
    store_rejects = TRUE,
    rejects_limit = 0
  )
", file_schedule_clean))

## Inspect the rejects
reject_errors <- dbGetQuery(con, "SELECT * from reject_errors")

## Confirm there are no errors
assert_that(reject_errors |> nrow() == 0)

## Confirm the record count is as expected
schedule_row_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM schedule") |> pull(n)
assert_that(
  schedule_row_count == 48049347
)

## Results
result <- 
  dbGetQuery(
    con, 
    "SELECT
      trim(upper(IJ_CODE)) AS IJ_CODE,
      trim(upper(SCHEDULE_TYPE)) AS SCHEDULE_TYPE,
      trim(upper(ADJ_MEDIUM)) AS ADJ_MEDIUM,
      trim(upper(ADJ_RSN)) AS ADJ_RSN,
      try_cast(ADJ_DATE AS DATE) AS adjournment_date,
      NULLIF(TRIM(EOIRAttorneyID), '') IS NOT NULL AS represented,
      COUNT(*) AS n
    FROM schedule
    WHERE try_cast(ADJ_DATE AS DATE) >= '2025-01-20'
    GROUP BY IJ_CODE, SCHEDULE_TYPE, ADJ_MEDIUM, ADJ_RSN, adjournment_date, represented"
  )

schedule_check <- dbGetQuery(con, "
  SELECT
    COUNT(*) AS n,
    COUNT(DISTINCT NULLIF(TRIM(IDNSCHEDULE), ''))
      AS unique_ids
  FROM schedule
")

assert_that(
  schedule_check$n == schedule_check$unique_ids
)

dbDisconnect(con, shutdown = TRUE)

## Merge and select columns for readability
merged <-
  result |> 
  mutate(IJ_CODE = str_trim(IJ_CODE)) |> 
  left_join(
    judge_directory |> mutate(JUDGE_CODE = str_trim(JUDGE_CODE)),
    by = c("IJ_CODE" = "JUDGE_CODE"),
    relationship = "many-to-one"
  ) |> 
  left_join(
    schedule_type |> select(strCode, strDescription),
    by = c("SCHEDULE_TYPE" = "strCode"),
    relationship = "many-to-one"
  ) |> 
  mutate(
    medium = 
      case_when(
        ADJ_MEDIUM == "P" ~ "In person",
        ADJ_MEDIUM == "T" ~ "Telephone",
        ADJ_MEDIUM == "V" ~ "Video link",
        ADJ_MEDIUM == "A" ~ "Internet, alt, or web",
        ADJ_MEDIUM == "W" ~ "Internet, alt, or web",
        ADJ_MEDIUM == "C" ~ "Internet court",
        ADJ_MEDIUM == "H" ~ "Hearing did not occur",
        ADJ_MEDIUM == "'" ~ "Missing",
        is.na(ADJ_MEDIUM) ~ "Missing",
        ADJ_MEDIUM == "" ~ "Missing",
        TRUE ~ "Unknown medium"
      ),
    judge_category = 
      case_when(
        is.na(is_jag) ~ "Unknown",
        is_jag & date_permanent > adjournment_date ~ "Military attorney",
        is_jag & date_permanent <= adjournment_date ~ "Other new appointee",
        is_new_appointee_lookup ~ "Other new appointee",
        is_press_release ~ "Other new appointee",
        TRUE ~ "Pre-existing judge"
    )
  ) |> 
  select(
    judge_code = IJ_CODE,
    judge_name = JUDGE_NAME, 
    judge_category,
    schedule_type = strDescription,
    medium,
    represented,
    adjournment_date,
    is_dummy_judge,
    ADJ_RSN,
    ADJ_MEDIUM,
    n
  )

assert_that(
  sum(result$n) == sum(merged$n)
)

write_rds(merged, file_out)
