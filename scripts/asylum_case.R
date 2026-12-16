# Libraries
library(tidyverse)
library(here)
library(DBI)
library(duckdb)
library(assertthat)

# Parameters
file_application <- here("data-raw/eoir/EOIR Case Data 2026-0901/EOIR Case Data/tbl_Court_Appln.csv")
file_application_clean <- here("data-raw/eoir/clean_tbl_Court_Appln.csv")
file_proceedings <- here("data-raw/eoir/repaired_B_TblProceeding.csv")
file_judge_directory <- here("data-output/intermediate/judge_directory_production.csv")
file_nationality <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupAlienNat.csv")
file_lookup_base <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupBaseCity.csv")
file_case <- here("data-raw/eoir/EOIR Case Data 2026-0901/EOIR Case Data/A_TblCase.csv")
file_out <- here("data-output/intermediate/asylum_case.rds")

# Code

## Read base city file
lookup_base <- read_tsv(file_lookup_base)

## Read nationality file
nationality <- read_tsv(file_nationality)

## Read judge file
judge_directory <- read_csv(file_judge_directory)

## Query the proceedings data as a DB
con <- dbConnect(duckdb())

# Remove NUL bytes and carriage returns, then repair extra tabs
status <- 
  system(
    paste(
      # Remove NUL bytes and carriage returns
      "tr -d '\\000\\r' <",
      shQuote(file_application),
      # Pipe the output into the next command, reading the file as tab-delimited
      "| awk -F '\\t'",
      # If line has seven fields (should be six) and the fourth field is empty and the sixth is a date
      # then we omit the fourth field, which is empty
      shQuote('
        BEGIN {OFS=FS}
        NF==7 && $4=="" && $6 ~ /^[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]/ {
          print $1,$2,$3,$5,$6,$7
          next
        }
        {print}
      '),
      ">",
      shQuote(file_application_clean)
    )
)

assert_that(status == 0)

## Read in the application table
dbExecute(con, sprintf("
  CREATE TABLE application AS
  SELECT * FROM read_csv(
    '%s',
    delim = '\t',
    header = true,
    ignore_errors = true,
    store_rejects = true,
    strict_mode = false,
    all_varchar = true,
    null_padding = true,
    rejects_limit = 0
  )
", file_application_clean))

## Inspect the rejects
reject_errors <- dbGetQuery(con, "SELECT * FROM reject_errors")

## Assert that there are no errors
assert_that(nrow(reject_errors) == 0)

## Row count is as expected
app_row_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM application") |> pull(n)
assert_that(app_row_count == 16370141)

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
", file_proceedings))

## Inspect the rejects
reject_errors <- dbGetQuery(con, "SELECT * from reject_errors")

## Assert that there are no errors
assert_that(nrow(reject_errors) == 0)

## There is one more line than expected, likely due to a single split record
## But the overall row count is now roughly as expected
proceeding_row_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM proceedings") |> pull(n)
assert_that(proceeding_row_count - 16817336 == 1)

## Read case table
dbGetQuery(con, "DROP TABLE IF EXISTS reject_errors")
dbExecute(con, sprintf("
  CREATE TABLE df_case AS
  SELECT IDNCASE, E_28_DATE, CASE_TYPE FROM read_csv(
    '%s',
    delim = '\t',
    header = true,
    ignore_errors = true,
    store_rejects = true,
    strict_mode = false,
    all_varchar = true
  )
", file_case))

reject_errors_case <- dbGetQuery(con, "SELECT * FROM reject_errors")
assert_that(nrow(reject_errors_case) == 0)

## Assert that case row count matches the total in Count.txt
case_row_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM df_case") |> pull(n)
assert_that(case_row_count == 12821531)

result <- 
  dbGetQuery(con, "
  WITH cleaned_cases AS (
    SELECT 
      NULLIF(TRIM(IDNCASE), '') AS IDNCASE_clean,
      NULLIF(TRIM(E_28_DATE), '') IS NOT NULL AS represented,
      CASE_TYPE 
    FROM df_case
  ),
  ranked_proceedings AS (
    SELECT
      NULLIF(TRIM(IDNCASE), '') AS IDNCASE_clean,
      NULLIF(TRIM(IDNPROCEEDING), '') AS IDNPROCEEDING_clean,
      TRIM(UPPER(IJ_CODE)) AS IJ_CODE_clean,
      TRIM(UPPER(DEC_CODE)) AS DEC_CODE,
      TRIM(UPPER(NAT)) AS NAT,
      TRIM(UPPER(CUSTODY)) AS CUSTODY,
      TRIM(UPPER(ABSENTIA)) AS ABSENTIA,
      TRIM(UPPER(BASE_CITY_CODE)) AS BASE_CITY_CODE,
      TRY_CAST(COMP_DATE AS DATE) AS max_comp_date,
      ROW_NUMBER() OVER (
        PARTITION BY NULLIF(TRIM(IDNCASE), '')
        ORDER BY
          TRY_CAST(COMP_DATE AS DATE) DESC NULLS LAST,
          TRY_CAST(INPUT_DATE AS DATE) DESC NULLS LAST,
          TRY_CAST(IDNPROCEEDING AS BIGINT) DESC NULLS LAST
      ) AS rn
    FROM proceedings
    WHERE TRY_CAST(COMP_DATE AS DATE) >= DATE '2025-01-20'
  ),
  cleaned_proceedings AS (
    SELECT * EXCLUDE (rn)
    FROM ranked_proceedings
    WHERE rn = 1
  ),
  ranked_applications AS (
    SELECT
      NULLIF(TRIM(IDNPROCEEDING), '') AS IDNPROCEEDING_clean,
      NULLIF(TRIM(IDNPROCEEDINGAPPLN), '') AS IDNPROCEEDINGAPPLN_clean,
      UPPER(TRIM(APPL_DEC)) AS APPL_DEC,
      ROW_NUMBER() OVER (
        PARTITION BY NULLIF(TRIM(IDNPROCEEDING), '')
        ORDER BY
          TRY_CAST(APPL_RECD_DATE AS TIMESTAMP) DESC NULLS LAST,
          TRY_CAST(IDNPROCEEDINGAPPLN AS BIGINT) DESC NULLS LAST
      ) AS rn
    FROM application
    WHERE
      TRIM(UPPER(APPL_CODE)) = 'ASYL'
      AND NULLIF(TRIM(APPL_DEC), '') IS NOT NULL
  ),
  cleaned_application AS (
    SELECT
      IDNPROCEEDING_clean,
      IDNPROCEEDINGAPPLN_clean,
      APPL_DEC
    FROM ranked_applications
    WHERE rn = 1
  ),
  joined_data AS (
    SELECT
      c.IDNCASE_clean,
      p.IDNPROCEEDING_clean,
      q.IDNPROCEEDINGAPPLN_clean,
      p.IJ_CODE_clean AS judge_code,
      p.max_comp_date,
      p.DEC_CODE,
      p.ABSENTIA,
      p.BASE_CITY_CODE,
      p.CUSTODY,
      q.APPL_DEC,
      p.NAT,
      c.represented,
      c.CASE_TYPE
    FROM cleaned_cases c
    INNER JOIN cleaned_proceedings p
      ON c.IDNCASE_clean = p.IDNCASE_clean
    LEFT JOIN cleaned_application q
      ON p.IDNPROCEEDING_clean = q.IDNPROCEEDING_clean
  )
  SELECT
    *
  FROM joined_data
  WHERE APPL_DEC IS NOT NULL
    AND TRIM(APPL_DEC) != ''
")

## Shut down the DB connection
dbDisconnect(con, shutdown = TRUE)

asylum <-
  result |> 
  left_join(
    judge_directory, 
    by = c("judge_code" = "JUDGE_CODE"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |> 
  left_join(
    lookup_base |> 
      transmute(
        BASE_CITY_CODE = str_to_upper(str_trim(BASE_CITY_CODE)), 
        BASE_STATE = str_to_upper(str_trim(BASE_STATE))
    ), 
    by = c("BASE_CITY_CODE" = "BASE_CITY_CODE"),
    # Enforce that there should only be one unique base city code in lookup_base
    relationship = "many-to-one",
    na_matches = "never"
  ) |> 
  left_join(
    nationality |> 
      select(strCode, strDescription), 
    by = c("NAT" = "strCode"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |> 
  mutate(
    # Additional background regarding outcomes: https://www.congress.gov/crs-product/IN12638
    is_granted = APPL_DEC == "G",
    is_denied = APPL_DEC == "D",
    is_abandoned = APPL_DEC == "A",
    is_withdrawn = APPL_DEC == "W",
    is_ac = APPL_DEC == "S",
    is_not_adjudicated = APPL_DEC == "M",
    is_other = !is_granted & !is_denied & !is_abandoned & !is_withdrawn & !is_ac & !is_not_adjudicated,
    judge_category = 
      case_when(
        is.na(is_jag) ~ "Unknown",
        is_jag & date_permanent > max_comp_date ~ "Military attorney",
        is_jag & date_permanent <= max_comp_date ~ "Other new appointee",
        is_new_appointee_lookup ~ "Other new appointee",
        is_press_release ~ "Other new appointee",
        TRUE ~ "Pre-existing judge"
    ),
    circuit_court =
      case_when( 
        BASE_STATE %in% c('ME', 'NH', 'MA', 'RI', 'PR') ~ 'First Circuit',
        BASE_STATE %in% c('VT', 'NY', 'CT') ~ 'Second Circuit',
        BASE_STATE %in% c('PA', 'NJ', 'DE', 'VI') ~ 'Third Circuit',
        BASE_STATE %in% c('WV', 'VA', 'MD', 'NC', 'SC') ~ 'Fourth Circuit',
        BASE_STATE %in% c('TX', 'LA', 'MS') ~ 'Fifth Circuit',
        BASE_STATE %in% c('MI', 'OH', 'KY', 'TN') ~ 'Sixth Circuit',
        BASE_STATE %in% c('WI', 'IL', 'IN') ~ 'Seventh Circuit',
        BASE_STATE %in% c('ND', 'SD', 'MN', 'NE', 'IA', 'MO', 'AR') ~ 'Eighth Circuit',
        BASE_STATE %in% c('WA', 'MT', 'OR', 'ID', 'CA', 'NV', 'AZ', 'AK', 'GU', 'HI', 'MP') ~ 'Ninth Circuit',
        BASE_STATE %in% c('UT', 'WY', 'CO', 'KS', 'NM', 'OK') ~ 'Tenth Circuit',
        BASE_STATE %in% c('AL', 'GA', 'FL') ~ 'Eleventh Circuit',
        BASE_STATE == 'DC' ~ 'DC Circuit',
        TRUE ~ BASE_STATE
      ),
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
    absentia = 
      case_when(
        ABSENTIA == "Y" ~ TRUE,
        ABSENTIA == "N" ~ FALSE,
        # Blank indicates not in absentia, per DDP
        # https://deportationdata.org/docs/eoir/codebook-original.html
        TRUE ~ FALSE 
      ),
    nationality = strDescription
  ) |> 
  select(-NAT, -strDescription, -ABSENTIA)

assert_that(
  !anyNA(asylum$IDNCASE_clean),
  anyDuplicated(asylum$IDNCASE_clean) == 0
)

write_rds(asylum, file_out)

