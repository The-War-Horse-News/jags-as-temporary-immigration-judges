# Purpose: Clean, aggregate, and classify proceeding outcomes

# Libraries
library(tidyverse)
library(here)
library(DBI)
library(duckdb)
library(assertthat)

# Parameters
file_judge_directory <- here("data-output/intermediate/judge_directory_production.csv")
file_case <- here("data-raw/eoir/EOIR Case Data 2026-0901/EOIR Case Data/A_TblCase.csv")
file_proceedings <- here("data-raw/eoir/repaired_B_TblProceeding.csv")
file_nationality <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupAlienNat.csv")
file_lookup_base <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupBaseCity.csv")
file_out <- here("data-output/intermediate/proceeding.rds")

# Code

## Load all data
con <- dbConnect(duckdb())

### Load case table
### Store rejected rows so that we can inspect them.
dbExecute(con, sprintf("
  CREATE TABLE cases AS
  SELECT IDNCASE, CASE_TYPE FROM read_csv(
    '%s',
    delim = '\t',
    header = true,
    ignore_errors = true,
    store_rejects = true,
    strict_mode = false,
    all_varchar = true
  )
", file_case))

## Assert that case row count matches the total in Count.txt
case_row_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM cases") |> pull(n)
assert_that(case_row_count == 12821531)

## There are no rejected rows in the case data
reject_errors <- dbGetQuery(con, "SELECT * from reject_errors")
assert_that(
  nrow(reject_errors) == 0
)

dbGetQuery(con, "DROP TABLE IF EXISTS reject_errors")

dbExecute(con, sprintf("
  CREATE TABLE proceedings AS
  FROM read_csv(
    '%s',
    delim = '\t',
    header = true,
    ignore_errors = true,
    store_rejects = true,
    rejects_limit = 0,
    strict_mode = false,
    all_varchar = true,
    null_padding = true
  )
", file_proceedings))


## Inspect the rejects
reject_errors <- dbGetQuery(con, "SELECT * from reject_errors")

## Assert that there are no errors
assert_that(nrow(reject_errors)  == 0)

## There is one more line than expected, likely due to a single split record
## But the overall row count is now roughly as expected
proceeding_row_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM proceedings") |> pull(n)
assert_that(
  proceeding_row_count - 16817336 == 1
)

### Load judge_directory
dbGetQuery(con, "DROP TABLE IF EXISTS reject_errors")
dbExecute(con, sprintf("
  CREATE TABLE judge_directory AS
  SELECT * FROM read_csv(
    '%s',
    delim = ',',
    header = true,
    store_rejects = TRUE
  )
", file_judge_directory))

## Inspect the rejects
reject_errors <- dbGetQuery(con, "SELECT * from reject_errors")

## Confirm there are no errors
assert_that(nrow(reject_errors) == 0)

### Load nationality Lookup
dbGetQuery(con, "DROP TABLE IF EXISTS reject_errors")
dbExecute(con, sprintf("
  CREATE TABLE nationality AS
  SELECT 
    TRIM(strCode) AS strCode, 
    TRIM(strDescription) AS strDescription
  FROM read_csv(
    '%s',
    delim = '\t',
    header = true,
    store_rejects = true
  )
", file_nationality))

## Inspect the rejects
reject_errors <- dbGetQuery(con, "SELECT * from reject_errors")

## Confirm there are no errors
assert_that(nrow(reject_errors) == 0)

### Load base cities, map courts to circuits
dbGetQuery(con, "DROP TABLE IF EXISTS reject_errors")
dbExecute(con, sprintf("
  CREATE TABLE lookup_base AS
  SELECT
    UPPER(TRIM(BASE_CITY_CODE)) AS BASE_CITY_CODE,
    UPPER(TRIM(BASE_STATE)) AS BASE_STATE, 
    CASE
        WHEN UPPER(TRIM(BASE_STATE)) IN ('ME', 'NH', 'MA', 'RI', 'PR') THEN 'First Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('VT', 'NY', 'CT') THEN 'Second Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('PA', 'NJ', 'DE', 'VI') THEN 'Third Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('WV', 'VA', 'MD', 'NC', 'SC') THEN 'Fourth Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('TX', 'LA', 'MS') THEN 'Fifth Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('MI', 'OH', 'KY', 'TN') THEN 'Sixth Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('WI', 'IL', 'IN') THEN 'Seventh Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('ND', 'SD', 'MN', 'NE', 'IA', 'MO', 'AR') THEN 'Eighth Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('WA', 'MT', 'OR', 'ID', 'CA', 'NV', 'AZ', 'AK', 'GU', 'HI', 'MP') THEN 'Ninth Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('UT', 'WY', 'CO', 'KS', 'NM', 'OK') THEN 'Tenth Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) IN ('AL', 'GA', 'FL') THEN 'Eleventh Circuit'
        WHEN UPPER(TRIM(BASE_STATE)) = 'DC' THEN 'DC Circuit'
        ELSE UPPER(TRIM(BASE_STATE))
      END AS circuit_court
  FROM read_csv(
    '%s',
    delim = '\t',
    header = true,
    store_rejects = TRUE
  )
", file_lookup_base))

## Inspect the rejects
reject_errors <- dbGetQuery(con, "SELECT * from reject_errors")

## Confirm there are no errors
assert_that(nrow(reject_errors) == 0)

## Clean all data tables, merge them, and then aggregate counts at the case level
result <- dbGetQuery(con, "
  WITH cleaned_cases AS (
    SELECT 
      NULLIF(TRIM(IDNCASE), '') AS IDNCASE_clean,
      TRIM(CASE_TYPE) AS CASE_TYPE
    FROM cases
  ),
  cleaned_proceedings AS (
    SELECT 
      NULLIF(TRIM(IDNCASE), '') AS IDNCASE_clean,
      NULLIF(TRIM(IDNPROCEEDING), '') AS IDNPROCEEDING_clean,
      UPPER(TRIM(IJ_CODE)) AS IJ_CODE_clean,
      UPPER(TRIM(BASE_CITY_CODE)) AS BASE_CITY_CODE,
      TRY_CAST(COMP_DATE AS DATE) AS COMP_DATE,
      TRY_CAST(INPUT_DATE AS DATE) AS INPUT_DATE,
      NULLIF(UPPER(TRIM(DEC_CODE)), '') AS DEC_CODE,
      NULLIF(UPPER(TRIM(OTHER_COMP)), '') AS OTHER_COMP,
      UPPER(TRIM(CASE_TYPE)) AS proceeding_case_type,
      TRIM(ABSENTIA) AS ABSENTIA,
      TRIM(NAT) AS NAT,
      TRIM(CUSTODY) AS CUSTODY
    FROM proceedings
  ),
  joined_data AS (
    SELECT
      c.IDNCASE_clean,
      p.IDNPROCEEDING_clean,
      p.IJ_CODE_clean AS judge_code,
      j.JUDGE_NAME AS judge_name,
      j.is_dummy_judge,
      p.COMP_DATE,
      p.DEC_CODE,
      p.OTHER_COMP,
      p.proceeding_case_type,
      p.ABSENTIA,
      n.strDescription AS nationality,
      p.CUSTODY,
      CASE
          WHEN j.is_jag IS NULL THEN 'Unknown'
          WHEN j.is_jag = TRUE
              AND TRY_CAST(j.date_permanent AS DATE) > p.COMP_DATE
              THEN 'Military attorney'
          WHEN j.is_jag = TRUE
              AND TRY_CAST(j.date_permanent AS DATE) <= p.COMP_DATE
              THEN 'Other new appointee'
          WHEN j.is_new_appointee_lookup = TRUE THEN 'Other new appointee'
          WHEN j.is_press_release = TRUE THEN 'Other new appointee'
          ELSE 'Pre-existing judge'
      END AS judge_category,
      b.circuit_court,
      b.BASE_CITY_CODE
    FROM cleaned_cases c
    INNER JOIN cleaned_proceedings p
      ON c.IDNCASE_clean = p.IDNCASE_clean
    LEFT JOIN judge_directory j
      ON p.IJ_CODE_clean = TRIM(j.JUDGE_CODE)
    LEFT JOIN lookup_base b
      ON p.BASE_CITY_CODE = b.BASE_CITY_CODE
    LEFT JOIN nationality n
      ON p.NAT = n.strCode
    WHERE c.CASE_TYPE = 'RMV'
      AND p.COMP_DATE >= DATE '2025-01-20'
      AND COALESCE(p.DEC_CODE, p.OTHER_COMP) IS NOT NULL
  )
  SELECT
      IDNCASE_clean AS case_id,
      IDNPROCEEDING_clean AS proceeding_id,
      judge_code,
      judge_name,
      judge_category,
      is_dummy_judge,
      DEC_CODE,
      OTHER_COMP,
      proceeding_case_type,
      COALESCE(DEC_CODE, OTHER_COMP) AS outcome_code,
      CASE
          WHEN DEC_CODE IS NOT NULL THEN 'DEC_CODE'
          ELSE 'OTHER_COMP'
      END AS outcome_source,
      CUSTODY,
      ABSENTIA,
      nationality,
      COMP_DATE,
      circuit_court,
      BASE_CITY_CODE
  FROM joined_data
")

dbDisconnect(con, shutdown = TRUE)

nrow(result)

# Final processing in R
merged <- result |> 
  mutate(
    DEC_CODE = str_to_upper(str_trim(DEC_CODE)),
    # Outcome flags
  # See tblLookupCourtDecision.csv in EOIR bulk data for code definitions
  is_voluntary_departure = outcome_source == "DEC_CODE" & outcome_code == "V",
  is_removal_order = outcome_source == "DEC_CODE" & outcome_code == "X",
  is_withdrawn = outcome_source == "DEC_CODE" & outcome_code == "W",
  is_relief_granted = outcome_source == "DEC_CODE" & outcome_code == "R",
  is_remain_no_relief =
    case_when(
      outcome_source == "DEC_CODE" &
        outcome_code %in% c("E", "G", "Z", "U", "T") ~ TRUE,
      outcome_source == "OTHER_COMP" &
        outcome_code %in% c("F", "A", "M", "Y", "K") ~ TRUE,
      TRUE ~ FALSE
    ),
  is_other_comp_only = is.na(DEC_CODE) & !is.na(OTHER_COMP),
  is_no_dec_code = is.na(DEC_CODE),
  is_all_other =
    !is_voluntary_departure &
    !is_removal_order &
    !is_withdrawn &
    !is_relief_granted &
    !is_remain_no_relief,
  case_outcome =
    case_when(
      is_voluntary_departure ~ "Voluntary departure",
      is_removal_order ~ "Removal order",
      is_relief_granted ~ "Relief Granted",
      is_remain_no_relief ~ "Other case closure allowing immigrant to remain in the U.S.",
      is_withdrawn ~ "Withdrawn",
      is_all_other ~ "Other outcome",
      TRUE ~ "Unsure"
    ),
    # Custody codes
    is_detained = 
      case_when(
        is.na(CUSTODY) | CUSTODY == "" ~ NA,
        CUSTODY == "D" ~ TRUE,
        TRUE ~ FALSE
      ),
    ever_detained = 
      case_when(
        is.na(CUSTODY) | CUSTODY == "" ~ NA,
        CUSTODY %in% c("D", "R") ~ TRUE,
        TRUE ~ FALSE
      ),
    # Absentia
    absentia = 
      case_when(
        ABSENTIA == "Y" ~ TRUE,
        ABSENTIA == "N" ~ FALSE,
        # Blank indicates not in absentia, per DDP
        # https://deportationdata.org/docs/eoir/codebook-original.html
        TRUE ~ FALSE 
      ),
  ) |> 
  select(
    case_id,
    proceeding_id,
    judge_code,
    judge_name,
    judge_category,
    COMP_DATE,
    is_removal_order,
    is_voluntary_departure,
    is_withdrawn,
    is_relief_granted,
    is_remain_no_relief,
    is_no_dec_code,
    case_outcome,
    is_detained,
    ever_detained,
    custody = CUSTODY,
    absentia,
    nationality,
    DEC_CODE,
    circuit_court,
    BASE_CITY_CODE,
    is_dummy_judge,
    OTHER_COMP,
    is_other_comp_only,
    is_all_other,
    outcome_code,
    outcome_source,
    proceeding_case_type
  )

assert_that(
  !anyNA(merged$proceeding_id),
  anyDuplicated(merged$proceeding_id) == 0,
  !anyNA(merged$outcome_code),
  all(merged$outcome_code != "")
)

## Write out file
write_rds(merged, file_out)
