# Purpose: Create a clean crosswalk mapping EOIR judge identifiers, handmade 
# JAG directory metadata and press releases.

# Libraries
library(tidyverse)
library(here)
library(assertthat)

# Parameters
file_eoir <- here("data-raw/eoir/EOIR Case Data 2026-0901/Lookup/tblLookupJudge.csv")
file_handmade <- here("data-raw/handmade/jags.csv")
file_press_release <- here("data-raw/handmade/judge-press-release.csv")
file_out <- here("data-output/intermediate/judge_directory_production.csv")

# Code

## Read reference data and check for errors
press_release <- 
  read_csv(file_press_release) |> 
  mutate(JUDGE_CODE = na_if(str_to_upper(str_trim(JUDGE_CODE)), ""))

assert_that(nrow(problems(press_release)) == 0)

eoir <- read_tsv(file_eoir)

assert_that(nrow(problems(eoir)) == 0)

assert_that(
  inherits(eoir$datCreatedOn, "Date") |
    inherits(eoir$datCreatedOn, "POSIXt")
)

## Clean handmade data
handmade <- 
  read_csv(
    file_handmade, 
    col_types = cols(.default = col_character())
  ) |> 
  mutate(
    parsed_date = parse_date_time(`Permanent Appointment Date`, orders = "mdy"),
    # Default missing to far future
    date_permanent = if_else(is.na(parsed_date), ymd("2050-01-01"), as.Date(parsed_date)),
    # Normalize names for matching
    Name = str_trim(str_remove(Name, "III")),
    Name = 
        # Manually correct names
        case_when(
            Name == "Robert C. O’Neil" ~ "ROBERT C. O'NEIL",
            str_detect(Name, "Dishman") ~ "CHARLES DISHMAN",
            str_detect(Name, "Calandruccio") ~ "JON PAUL CALANDRUCCIO",
            str_detect(Name, "Baker, Mark D") ~ "MARK D. BAKER",
            str_detect(Name, "Belsky, Thomas P") ~ "THOMAS P. BELSKY",
            str_detect(Name, "Brooks, Jeremy R") ~ "JEREMY R. BROOKS",
            str_detect(Name, "Frees, Brian T") ~ "BRIAN T. FREES",
            str_detect(Name, "Hoffman, Kevin R") ~ "KEVIN R. HOFFMAN", 
            str_detect(Name, "Schaefer, Jesse") ~ "JESSE SCHAEFER",
            TRUE ~ Name
        ),
    first_name = word(Name, 1),
    last_name = word(Name, -1),
    clean_name = str_to_upper(paste(first_name, last_name)),
    is_jag = TRUE
  )

assert_that(nrow(problems(handmade)) == 0)

assert_that(
  !any(
    !is.na(handmade$`Permanent Appointment Date`) &
      is.na(handmade$parsed_date)
  ),
  msg = "One or more permanent appointment dates failed to parse."
)

## Modify base EOIR table with judge flags, clean judge names
eoir_base <- 
  eoir |> 
  mutate(
    JUDGE_NAME = str_to_upper(JUDGE_NAME),
    is_new_appointee_lookup = (datCreatedOn >= mdy("01/20/2025")),
    is_dummy_judge = case_when(
      JUDGE_NAME == "<ALL JUDGES>" ~ TRUE,
      str_detect(JUDGE_NAME, "VISITING") ~ TRUE,
      str_detect(JUDGE_NAME, "NEW IJ") ~ TRUE,
      str_detect(JUDGE_NAME, "DETAIL JUDGE") ~ TRUE,
      str_detect(JUDGE_NAME, "INCOMING JUDGE") ~ TRUE,
      str_detect(JUDGE_NAME, "TEST IJ") ~ TRUE,
      str_detect(JUDGE_NAME, "MASTER CALENDAR") ~ TRUE,
      str_detect(JUDGE_NAME, "STATUS") ~ TRUE,
      str_detect(JUDGE_NAME, "YORK 1|YORK 2") ~ TRUE,
      TRUE ~ FALSE
    )
  ) |> 
  filter(!is.na(idnJudge)) |> # There are none missing anyway
  mutate(
    last_name  = str_remove(word(JUDGE_NAME, 1), ","),
    first_name = word(str_trim(str_extract(JUDGE_NAME, "(?<=,).*")), 1),
    clean_name = paste(first_name, last_name),
    JUDGE_CODE = na_if(str_to_upper(str_trim(JUDGE_CODE)), "")
  )

## Match handmade records using name heuristics
handmade_matched <-
  handmade |>
  left_join(
    eoir_base,
    by = "clean_name",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  select(
    Name,
    clean_name,
    JUDGE_CODE,
    JUDGE_NAME,
    is_jag,
    date_permanent
  )

# Assemble final directory file
merged <-
  eoir_base |>
  left_join(
    handmade_matched |>
      select(JUDGE_CODE, is_jag, date_permanent),
    by = "JUDGE_CODE",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  left_join(
    press_release |> select(-JUDGE_NAME),
    by = "JUDGE_CODE",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    is_new_appointee_lookup = replace_na(is_new_appointee_lookup, FALSE),
    is_jag = replace_na(is_jag, FALSE),
    is_press_release = !is.na(link_eoir)
  ) |>
  select(
    JUDGE_CODE,
    JUDGE_NAME,
    is_jag,
    is_new_appointee_lookup,
    date_permanent,
    link_eoir,
    is_dummy_judge,
    is_press_release
  )

# Quality assurance checks

## Confirm that all judge codes are valid and unique
assert_that(
  !anyNA(merged$JUDGE_CODE),
  msg = "Missing JUDGE_CODE detected."
)

assert_that(
  all(str_trim(merged$JUDGE_CODE) != ""),
  msg = "Blank JUDGE_CODE detected."
)

assert_that(
  anyDuplicated(merged$JUDGE_CODE) == 0,
  msg = "Duplicate JUDGE_CODE detected."
)

# Confirm that none of the key flags needed downstream are missing
assert_that(
  !anyNA(merged$is_jag),
  !anyNA(merged$is_dummy_judge),
  !anyNA(merged$is_new_appointee_lookup),
  !anyNA(merged$is_press_release),
  !any(is.na(merged$date_permanent[merged$is_jag]))
)

## Check unmatched handmade records
unmatched_handmade <- 
  handmade_matched |> filter(is.na(JUDGE_CODE))

if (nrow(unmatched_handmade) > 0) {
  message(sprintf("Notice: %d records were not matched by name and require manual review.", nrow(unmatched_handmade)))
}

## Check row preservation
stopifnot("Row count mismatch against master EOIR table" = nrow(merged) == nrow(eoir_base))

# Export output
write_csv(merged, file_out)
