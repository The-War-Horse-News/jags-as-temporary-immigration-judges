# Libraries
library(tidyverse)
library(here)
library(DBI)
library(duckdb)
library(assertthat)

# Parameters
file_appeal <- here("data-raw/eoir/EOIR Case Data 2026-0901/EOIR Case Data/tblAppeal.csv")
file_proceedings <- here("data-raw/eoir/repaired_B_TblProceeding.csv")
file_judge_directory <- here("data-output/intermediate/judge_directory_production.csv")
file_out <- here("data-output/intermediate/appeal.rds")
date_start <- mdy("01/20/2025")
file_lookup_base <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupBaseCity.csv")

codes_denial <- 
  c(
    'DEN', 'DIS', 'DUT', 'DMO', 'SAD', 
    'SED', 'SDG', 'SND', 'SOD', 'SUD', 
    'SAF', 'SAV', 'D30', 'DVD', 'DNS', 
    'DSO', 'FMD', 'CFD', 'CFV', 'NJU', 'REJ'
  )

codes_grant <-
  c(
    'GRN', 'GNR', 'GRS', 'CGR', 'CPC',
    'SCC', 'CFG', 'BVD', 'DED', 'SUP', 'SUS'
  )

codes_remand <-
  c('REM', 'ADR', 'BCR', 'ACR')

codes_positive_admin <-
  c('ABC', 'ADM', 'APD', 'CTM', 'TER', 'TPD')

codes_other_admin <-
  c(
    'CON', 'MBD', 'S-L', 'NAN', 'SNC',
    'CPG', 'OTH', 'OTS', 'TPS'
  )

codes_withdrawal <- c('WDL', 'WPD')

# Code

## Read lookup_base
lookup_base <- read_tsv(file_lookup_base)

## Read judge file
judge_directory <- read_csv(file_judge_directory)

## Read the appeal data and confirm there are no problems
appeal_raw <- read_tsv(file_appeal, col_types = cols(.default = col_character())) 
assert_that(nrow(problems(appeal_raw)) == 0)

## Expected row count from data-raw/eoir/EOIR Case Data 2026-0901/Count.txt is 1569505
assert_that(nrow(appeal_raw) == 1569505)

## Check that no dates will be misparsed
assert_that(
  appeal_raw |>  
    transmute(datAppealFiled, d = as_date(datAppealFiled)) |>
    filter(!is.na(datAppealFiled), is.na(d)) |> 
    nrow() == 0
)
assert_that(
  appeal_raw |>  
    transmute(datBIADecision, d = as_date(datBIADecision)) |>
    filter(!is.na(datBIADecision), is.na(d)) |> 
    nrow() == 0
)

## Filter the appeal data
appeal <-
  appeal_raw |>
  mutate(
    datAppealFiled = as_date(datAppealFiled),
    datBIADecision = as_date(datBIADecision),
    across(where(is.character), ~ str_to_upper(str_trim(.)))
  ) |>
  filter(
    strCaseType == "RMV",
    strAppealType == "CASE APPEAL",
    strAppealCategory == "IJ"
  ) |>
  select(
    datAppealFiled,
    datBIADecision,
    strBIADecision,
    strNat,
    strCustody,
    datAttorneyE27,
    strFiledBy,
    idnAppeal,
    idnProceeding,
    idncase
  )

assert_that(
  !anyNA(appeal$idnAppeal),
  all(appeal$idnAppeal != ""),
  anyDuplicated(appeal$idnAppeal) == 0
)

## Query the proceedings data as a DB
con <- dbConnect(duckdb())

### Load proceedings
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
assert_that(
  nrow(reject_errors) == 0
)

## There is one more line than expected, likely due to a single split record
## But the overall row count is now roughly as expected
proceeding_row_count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM proceedings") |> pull(n)
assert_that(
  proceeding_row_count - 16817336 == 1
)


## Find the most-recent completion date for a proceeding
max_comp_date <-
  dbGetQuery(con, "SELECT MAX(TRY_CAST(COMP_DATE AS DATE)) AS max FROM proceedings") |> 
  pull(max) |> 
  as_date()

## Appeals must be filed within 30 calendar days of a decision, so any decisions rendered
## in the past 30 days shouldn't be counted yet since an appeal could be forthcoming
## https://www.justice.gov/eoir/policy-manual-eoir/part-III/bia/chapter-3-5
comp_date_30 <- max_comp_date - days(30)
comp_date_60 <- max_comp_date - days(60)
comp_date_90 <- max_comp_date - days(90)

## Filter the table
proceedings <- dbGetQuery(con, "
  SELECT 
    trim(upper(IJ_CODE)) AS IJ_CODE, 
    NULLIF(UPPER(TRIM(DEC_CODE)), '') AS DEC_CODE,
    NULLIF(UPPER(TRIM(OTHER_COMP)), '') AS OTHER_COMP,
    NULLIF(TRIM(IDNCASE), '') AS IDNCASE,
    NULLIF(TRIM(IDNPROCEEDING), '') AS IDNPROCEEDING,
    TRY_CAST(COMP_DATE AS DATE) AS COMP_DATE, 
    UPPER(TRIM(CUSTODY)) AS CUSTODY, 
    UPPER(TRIM(ABSENTIA)) AS ABSENTIA,
    trim(upper(BASE_CITY_CODE)) AS BASE_CITY_CODE,
    TRY_CAST(DATE_APPEAL_DUE_STATUS AS DATE) AS DATE_APPEAL_DUE_STATUS,
    APPEAL_RSVD,
    APPEAL_NOT_FILED
  FROM proceedings
  WHERE  
    trim(upper(CASE_TYPE)) = 'RMV'
  "
)

dbDisconnect(con, shutdown = TRUE)

## Check for duplicates
assert_that(
  appeal |>
    count(idnAppeal) |>
    filter(n > 1) |>
    nrow() == 0
)

proceeding_appeals <-
  proceedings |> 
    left_join(
      appeal, 
      by = c(
        "IDNPROCEEDING" = "idnProceeding",
        "IDNCASE" = "idncase"
      ),
      na_matches = "never",
      relationship = "one-to-many"
    )

## Check whether a matched appeal is associated with a proceeding that lacks a completion date
assert_that(
  proceeding_appeals |> 
    filter(is.na(COMP_DATE), !is.na(idnAppeal), datAppealFiled >= date_start) |> 
    nrow() == 0
)

unmatched <- 
  appeal |> 
    anti_join(
      proceedings, 
      by = c(
        "idnProceeding" = "IDNPROCEEDING",
        "idncase" = "IDNCASE"
      ),
      na_matches = "never"
  )

## Only one is unmatched; we will leave it alone.
unmatched  |> 
  filter(datBIADecision >= mdy("01/01/2025")) |> 
  nrow() |> 
  are_equal(1) |> 
  assert_that()

unmatched  |> 
  filter(datAppealFiled >= mdy("01/01/2025")) |> 
  nrow() |> 
  are_equal(0) |> 
  assert_that()

## Join appeal data
## https://www.justice.gov/eoir/policy-manual-eoir/part-III/bia/chapter-3
## https://www.law.berkeley.edu/wp-content/uploads/2026/08/Exploratory-Data-Analysis-of-BIA-Case-for-website-final.pdf esp p. 42
appeal_joined <-
  proceeding_appeals |> 
  filter(
    # Remove proceedings missing initial judge decisions
    !is.na(DEC_CODE),
    DEC_CODE != "",
    # Remove proceedings that were completed before Inauguration Day 2025
    as_date(COMP_DATE) >= date_start
  ) |> 
  mutate(IJ_CODE = str_to_upper(str_trim(IJ_CODE))) |> 
  left_join(
    judge_directory |> mutate(JUDGE_CODE = str_to_upper(str_trim(JUDGE_CODE))),
    by = c("IJ_CODE" = "JUDGE_CODE"),
    relationship = "many-to-one",
    na_matches = "never"
  ) |> 
  left_join(
      lookup_base |> 
        mutate(BASE_CITY_CODE = str_trim(str_to_upper(BASE_CITY_CODE))) |> 
        select(BASE_CITY_CODE, BASE_STATE), 
      by = c("BASE_CITY_CODE" = "BASE_CITY_CODE"),
      relationship = "many-to-one",
      na_matches = "never"
  ) |> 
  mutate(
    # Initial flag for appeal status
    is_appealed = !is.na(idnAppeal),
    is_not_appealed = !is_appealed,
    
    # Appeal-window flags
    appeal_deadline_pending = DATE_APPEAL_DUE_STATUS >= max_comp_date,
    window_30 = as_date(COMP_DATE) >= comp_date_30,
    window_60 = as_date(COMP_DATE) >= comp_date_60,
    window_90 = as_date(COMP_DATE) >= comp_date_90,
    
    # Date anomaly flags
    # Appeal was filed before the proceeding occurred, indicating a problem
    appeal_before_proceeding = 
      case_when(
        is_not_appealed ~ FALSE, # Maintains unappealed decisions in the appeal_rate denominator
        datAppealFiled < as_date(COMP_DATE) ~ TRUE, 
        TRUE ~ FALSE
      ),
    bia_before_appeal = 
      case_when(
        is_not_appealed ~ FALSE, # Maintains unappealed decisions in the appeal_rate denominator
        datBIADecision < datAppealFiled ~ TRUE, 
        TRUE ~ FALSE
      ),
    appeal_date_missing = is_appealed & is.na(datAppealFiled),
    # Judge categories
    judge_category = 
      case_when(
        is.na(is_jag) ~ "Unknown",
        is_jag & date_permanent > COMP_DATE ~ "Military attorney",
        is_jag & date_permanent <= COMP_DATE ~ "Other new appointee",
        is_new_appointee_lookup ~ "Other new appointee",
        is_press_release ~ "Other new appointee",
        TRUE ~ "Pre-existing judge"
    ),
    
    # Outcome flags
    is_granted = str_to_upper(strBIADecision) %in% codes_grant,
    is_denied = str_to_upper(strBIADecision) %in% codes_denial,
    is_remand = str_to_upper(strBIADecision) %in% codes_remand,
    is_positive_admin = str_to_upper(strBIADecision) %in% codes_positive_admin,
    is_other_admin = str_to_upper(strBIADecision) %in% codes_other_admin,
    is_withdrawal = str_to_upper(strBIADecision) %in% codes_withdrawal,
    # There is no BIA decision, but the case has been appealed
    is_pending_appeal = is.na(datBIADecision) & is_appealed,
    is_decided_appeal = !is.na(datBIADecision) & is_appealed,
    filer = str_to_upper(str_trim(coalesce(strFiledBy, ""))),
    appealed_by_noncitizen = is_appealed & filer == "A",
    appealed_by_government = is_appealed & filer == "I",
    appealed_by_both = is_appealed & filer == "B",
    appealed_by_other = is_appealed & filer == "O",
    appealed_by_unknown = is_appealed & !filer %in% c("A", "I", "B", "O"),
    
    # More characteristics
    # Custody codes: https://deportationdata.org/docs/eoir/codebook-original.html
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
    month_outcome = floor_date(COMP_DATE, "month"),
    BASE_STATE = str_to_upper(str_trim(BASE_STATE)),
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
      )
  )

write_rds(appeal_joined, file_out)
