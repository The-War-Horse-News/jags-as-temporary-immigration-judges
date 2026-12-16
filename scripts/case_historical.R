# Purpose: Clean, aggregate, and classify immigration case outcomes

# Libraries
library(tidyverse)
library(here)
library(DBI)
library(duckdb)
library(assertthat)

# Parameters
file_judge_directory <- here("data-output/intermediate/judge_directory_production.csv")
file_case <- here("data-raw/eoir/EOIR Case Data 2026-0901/EOIR Case Data/A_TblCase.csv")
file_proceedings_repaired <- here("data-raw/eoir/repaired_B_TblProceeding.csv")
file_nationality <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupAlienNat.csv")
file_lookup_base <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupBaseCity.csv")
file_out <- here("data-output/intermediate/case.rds")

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

### Load proceedings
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
", file_proceedings_repaired))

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
      TRIM(DEC_CODE) AS DEC_CODE,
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
      p.COMP_DATE,
      p.INPUT_DATE,
      p.DEC_CODE,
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
      j.is_dummy_judge,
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
  ),
  ranked_records AS (
    SELECT
        *,
        ROW_NUMBER() OVER (
            PARTITION BY IDNCASE_clean
            ORDER BY
                COMP_DATE DESC NULLS LAST,
                INPUT_DATE DESC NULLS LAST,
                TRY_CAST(IDNPROCEEDING_clean AS BIGINT) DESC NULLS LAST
        ) AS rn
    FROM joined_data
    WHERE COMP_DATE IS NOT NULL
  )
  SELECT
    CASE
        WHEN COMP_DATE < DATE '2025-01-20'
            THEN 'Pre-Trump second term'
        ELSE 'Trump second term'
    END AS period,
    COUNT(*) AS n_completed,
    COUNT(*) FILTER (
        WHERE UPPER(TRIM(DEC_CODE)) = 'X'
    ) AS n_removal,
    COUNT(*) FILTER (
        WHERE UPPER(TRIM(DEC_CODE)) = 'V'
    ) AS n_voluntary,
    COUNT(*) FILTER (
        WHERE UPPER(TRIM(DEC_CODE)) = 'X'
    )::DOUBLE / COUNT(*) AS pct_removal,
    COUNT(*) FILTER (
        WHERE UPPER(TRIM(DEC_CODE)) = 'V'
    )::DOUBLE / COUNT(*) AS pct_voluntary,
    COUNT(*) FILTER (
        WHERE UPPER(TRIM(DEC_CODE)) IN ('X', 'V')
    )::DOUBLE / COUNT(*) AS pct_removal_vd
  FROM ranked_records
  WHERE rn = 1
      AND COMP_DATE >= DATE '2015-01-20'
      AND COMP_DATE <= DATE '2026-08-31'
      AND DEC_CODE IS NOT NULL
      AND TRIM(DEC_CODE) != ''
  GROUP BY period
  ORDER BY period
")

print(result)

dbDisconnect(con, shutdown = TRUE)
