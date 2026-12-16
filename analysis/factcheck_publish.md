---
title: Factcheck
format:
  gfm:
    variant: +yaml_metadata_block
execute:
  warning: false
  message: false
  echo: false
---


## Introduction

This analysis uses immigration court data from the Executive Office for
Immigration Review’s (EOIR) September 2026 monthly release. For more
information about how the data was preprocessed, please see our
methodology.

## Setup

``` r
## Libraries
library(tidyverse)
library(here)
library(knitr)
library(arrow)
library(scales)
library(assertthat)

## Parameters

### Removal cases and proceedings
file_case <- here("data-output/intermediate/case.rds")
file_proceeding <- here("data-output/intermediate/proceeding.rds")

### Asylum
file_asylum_case <- here("data-output/intermediate/asylum_case.rds")
file_asylum_app <- here("data-output/intermediate/asylum_application.rds")

### Other files
file_judge_directory <- here("data-output/intermediate/judge_directory_production.csv")
file_ddp <- here("data-raw/ddp/cases_october.parquet")
file_appeal <- here("data-output/intermediate/appeal.rds")
file_hearings <- here("data-output/intermediate/hearings.rds")

## Code

### Removal
case <- 
    read_rds(file_case) |> 
    # We drop non-final decisions.
    filter(!is.na(DEC_CODE))

proceeding <- 
    read_rds(file_proceeding) |> 
    filter(!is.na(DEC_CODE))

### Asylum
asylum_case <- read_rds(file_asylum_case)
asylum_app <- read_rds(file_asylum_app)

### Other files
ddp <- open_dataset(file_ddp)
appeal <- read_rds(file_appeal)
hearings <- read_rds(file_hearings)
judge_directory <- read_csv(file_judge_directory)
```

## Factcheck

### Since October 2025, military attorneys serving as immigration judges have ordered deportations in more than 10,000 court cases, according to an analysis conducted by The War Horse.

The following analysis uses data preprocessed in the script `case.R`,
which summarizes the characteristics of the most recently completed
proceeding in each immigration court case. As a first check, the
following code shows that we have one row per unique case in this data
set.

``` r
nrow_distinct <- case |> distinct(case_id) |> nrow()
nrow_total <- nrow(case)

assertthat::assert_that(nrow_distinct == nrow_total)
```

    [1] TRUE

Unless otherwise noted, we limit our analysis to the period since
October 2025, the month the Trump administration
[announced](https://www.justice.gov/eoir/media/1415981/dl?inline) the
first group of military attorneys detailed as temporary immigration
judges identified in our research. Because the legal and political
landscape surrounding immigration policy is dynamically changing, this
allows us to compare judges on a more equal footing.

Throughout the analysis, we compare three groups of judges: military
attorneys serving as temporary immigration judges, other new judges
appointed since President Donald Trump returned to the White House in
January 2025, and pre-existing judges, or those whose service began
before 2025. In some instances, we collapse these categories to just two
for simplicity: the military attorneys serving as temporary immigration
judges, and all civilian judges.

We remove generic, non-individual EOIR judge codes such as “Visiting
Judge” and “Detail Judge” throughout using the True/False flag
`is_dummy_judge`. These codes may be used to refer to different judges
over time.

We use data through the end of August 2026.

The calculation below filters to military attorneys serving as temporary
immigration judges, then counts the number of cases that ended with a
removal order.

``` r
case |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
        judge_category == "Military attorney"
    ) |> 
    summarize(
        min_date = min(COMP_DATE),
        max_date = max(COMP_DATE),
        removal_orders = sum(is_removal_order)
    ) |> 
    kable()
```

| min_date   | max_date   | removal_orders |
|:-----------|:-----------|---------------:|
| 2025-10-22 | 2026-08-31 |          10707 |

### In more than 3,000 cases, military judges have denied immigrants’ asylum claims.

Much like the `case` table above, we summarized asylum applications at
the case level in the table `asylum_case`. See the script
`asylum_case.R` for additional preprocessing.

The following code confirms that we have only one asylum application per
case in this data.

``` r
nrow_distinct_asylum <- asylum_case |> distinct(IDNCASE_clean) |> nrow()
nrow_total_asylum <- nrow(asylum_case)

assert_that(nrow_distinct_asylum == nrow_total_asylum)
```

    [1] TRUE

To determine how many cases contain a denied asylum application, we
filter `asylum_case` as follows.

``` r
asylum_case |> 
    filter(
        max_comp_date >= mdy("10/01/2025"),
        judge_category == "Military attorney",
        is_denied
    ) |> 
    nrow()
```

    [1] 3102

### The War Horse found that the Trump administration has disproportionately assigned military lawyers to cases involving immigrants in detention centers, often conducting hearings remotely by video, which may impact their case outcomes.

In the calculation below, `is_detained` is a True/False field indicating
whether the immigrant was recorded as detained by ICE as of the most
recently completed proceeding and hearing in each case. As a result,
`pct_detained` gives the percentage of cases in which an immigrant was
held in ICE custody at the time of their most-recent proceeding.

``` r
case |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025")
    ) |> 
    group_by(judge_category) |> 
    summarize(
        detained = sum(is_detained, na.rm = TRUE),
        missing_detained = sum(is.na(is_detained)),
        total = n()
    ) |> 
    mutate(
        total_less_missing = total - missing_detained,
        pct_detained = percent(detained / total_less_missing),
    ) |> 
    kable()
```

| judge_category | detained | missing_detained | total | total_less_missing | pct_detained |
|:---|---:|---:|---:|---:|:---|
| Military attorney | 14413 | 0 | 17140 | 17140 | 84.1% |
| Other new appointee | 20747 | 1 | 83743 | 83742 | 24.8% |
| Pre-existing judge | 123272 | 5 | 752656 | 752651 | 16.4% |

The typical medium of hearings can be confirmed by using the table
`hearings`, which was created using the script `hearings.R`. This table
allows us to analyze individual hearing mediums, and shows that JAGs
were scheduled to hear fewer hearings in person than other judges and
were expected to hold more over the internet and similar remote formats.

``` r
hearings |> 
    filter(
        adjournment_date >= mdy("10/01/2025"),
        !is_dummy_judge,
        # See GAO methodology here:
        # https://www.gao.gov/assets/890/887685.pdf#page=28
        !medium %in% c("Hearing did not occur", "Missing", "Unknown medium"),
        !ADJ_RSN %in% c("59", "74", "99", "8A"),
        !is.na(ADJ_RSN),
        ADJ_RSN != ""
    ) |> 
    count(judge_category, medium, wt = n) |> 
    group_by(judge_category) |> 
    mutate(pct = percent(n / sum(n))) |> 
    select(-n) |> 
    pivot_wider(names_from = medium, values_from = pct) |> 
    kable()
```

| judge_category | In person | Internet court | Internet, alt, or web | Telephone | Video link |
|:---|:---|:---|:---|:---|:---|
| Military attorney | 21.3% | 33.7% | 40.1% | 0.0% | 4.9% |
| Other new appointee | 55.15% | 19.40% | 24.58% | 0.01% | 0.86% |
| Pre-existing judge | 69.4% | 21.5% | 6.6% | 0.2% | 2.2% |

### But our analysis suggests that rulings from military lawyers—like other immigration judges appointed since 2025—are more frequently appealed than decisions made by their longer-serving counterparts.

The script `appeal.R` shows how the table `appeal` was preprocessed. The
following code confirms that it contains just one row per unique
proceeding.

``` r
nrow_distinct_appeal <- appeal |> distinct(IDNPROCEEDING) |> nrow()
nrow_total_appeal <- nrow(appeal)

assert_that(nrow_distinct_appeal == nrow_total_appeal)
```

    [1] TRUE

``` r
# Also check for missing identifiers
assert_that(!anyNA(appeal$IDNPROCEEDING))
```

    [1] TRUE

``` r
assert_that(anyDuplicated(appeal$IDNPROCEEDING) == 0)
```

    [1] TRUE

For this analysis, we drop several categories of proceedings that aren’t
eligible to be appealed or that contain data anomalies. These include
rows for which immigration court data indicates an appeal occurred
before the immigration court proceeding was completed, rows in which the
Board of Immigration Appeals (BIA) was reported to have ruled before an
appeal was filed, and rows indicating that the 30-day period to appeal a
decision has not yet elapsed.

Finally, we exclude proceedings that involve an “in absentia” ruling,
those in which the immigrant was not present, because these cannot be
directly appealed to the board. This matters because a far smaller share
of JAGs’ rulings were made in absentia compared to other judges. This is
likely to be, in part, a consequence of the types of cases that they are
assigned and will skew the number of appeals recorded. More
specifically, military attorneys are assigned more cases involving
detained immigrants, which account for only a small sliver of all in
absentia rulings.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30
    ) |> 
    group_by(judge_category) |> 
    summarize(
        abs_not_detained = sum(absentia & !is_detained, na.rm = TRUE),
        abs_detained = sum(absentia & is_detained, na.rm = TRUE),
        absentia = sum(absentia, na.rm = TRUE),
        total = n()
    ) |> 
    mutate(
        pct_abs_not_detained = percent(abs_not_detained / absentia),
        pct_abs_detained = percent(abs_detained / absentia),
        pct_abs_of_total = percent(absentia / total)
    ) |> 
    kable()
```

| judge_category | abs_not_detained | abs_detained | absentia | total | pct_abs_not_detained | pct_abs_detained | pct_abs_of_total |
|:---|---:|---:|---:|---:|:---|:---|:---|
| Military attorney | 1028 | 10 | 1038 | 14501 | 99.04% | 0.96% | 7.2% |
| Other new appointee | 26241 | 88 | 26329 | 60416 | 99.67% | 0.33% | 43.6% |
| Pre-existing judge | 312742 | 311 | 313055 | 688319 | 99.90% | 0.10% | 45.5% |

The below calculations show the appeal rate, the number of appeals of
eligible proceedings, divided by total eligible proceedings.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30,
        !absentia
    ) |> 
    group_by(judge_category) |> 
    summarize(
        appealed = sum(is_appealed),
        total = n()
    ) |> 
    mutate(
        pct_appealed = percent(appealed / total)
    ) |> 
    kable()
```

| judge_category      | appealed |  total | pct_appealed |
|:--------------------|---------:|-------:|:-------------|
| Military attorney   |     4346 |  13463 | 32.28%       |
| Other new appointee |    11116 |  34087 | 32.61%       |
| Pre-existing judge  |    99539 | 375264 | 26.53%       |

To be thorough, we also tested whether adjusting our initial 30-day
window alters the results substantially. It is possible that due to
reporting and data entry delays, some decisions that were appealed
appear to have not been appealed in the data. Applying these alternate
flags also suggests JAGs’ appeal rates are roughly as high or higher
than those of other new appointees and higher than those of judges who
were serving before 2025.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_60,
        !absentia
    ) |> 
    group_by(judge_category) |> 
    summarize(
        appealed = sum(is_appealed),
        total = n()
    ) |> 
    mutate(
        pct_appealed = percent(appealed / total)
    ) |> 
    kable()
```

| judge_category      | appealed |  total | pct_appealed |
|:--------------------|---------:|-------:|:-------------|
| Military attorney   |     3810 |  11793 | 32.3%        |
| Other new appointee |     7255 |  23330 | 31.1%        |
| Pre-existing judge  |    90418 | 342683 | 26.4%        |

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_90,
        !absentia
    ) |> 
    group_by(judge_category) |> 
    summarize(
        appealed = sum(is_appealed),
        total = n()
    ) |> 
    mutate(
        pct_appealed = percent(appealed / total)
    ) |> 
    kable()
```

| judge_category      | appealed |  total | pct_appealed |
|:--------------------|---------:|-------:|:-------------|
| Military attorney   |     3030 |   9770 | 31.01%       |
| Other new appointee |     3776 |  14817 | 25.48%       |
| Pre-existing judge  |    80532 | 308794 | 26.08%       |

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !appeal_deadline_pending,
        !absentia
    ) |> 
    group_by(judge_category) |> 
    summarize(
        appealed = sum(is_appealed),
        total = n()
    ) |> 
    mutate(
        pct_appealed = percent(appealed / total)
    ) |> 
    kable()
```

| judge_category      | appealed |  total | pct_appealed |
|:--------------------|---------:|-------:|:-------------|
| Military attorney   |     4336 |  13396 | 32.37%       |
| Other new appointee |    11013 |  33705 | 32.67%       |
| Pre-existing judge  |    99214 | 373176 | 26.59%       |

Note that in the sensitivity analysis above, other new appointees have a
slightly lower appeal rate than pre-existing judges using a 90-day
window only, though the appeal rate for military attorneys remains
higher than the rates of the civilian judges.

Sticking with the 30-day window, we see that JAGs’ appeal rates are at
least as high if not higher than other judges when we limit the analysis
to decisions likely to be appealed by a given party. The calculation
below shows that government attorneys appealed 25% of JAGs’ decisions to
grant an immigrant some form of legal relief.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30,
        !absentia,
        DEC_CODE == "R"
    ) |> 
    group_by(judge_category) |> 
    summarize(
        appealed_by_government = sum(appealed_by_government),
        total = n()
    ) |> 
    mutate(
        pct_appealed = percent(appealed_by_government / total)
    ) |> 
    kable()
```

| judge_category      | appealed_by_government | total | pct_appealed |
|:--------------------|-----------------------:|------:|:-------------|
| Military attorney   |                    174 |   694 | 25.1%        |
| Other new appointee |                    111 |   770 | 14.4%        |
| Pre-existing judge  |                   1270 | 14888 | 8.5%         |

The difference is smaller but also noticeable among noncitizens.
Immigrants appealed 48% of JAGs’ decisions to issue a removal order,
compared to rates of roughly 46% among both groups of civilian judges.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30,
        !absentia,
        DEC_CODE == "X"
    ) |> 
    group_by(judge_category) |> 
    summarize(
        appealed_by_noncitizen = sum(appealed_by_noncitizen),
        total = n()
    ) |> 
    mutate(
        pct_appealed = percent(appealed_by_noncitizen / total)
    ) |> 
    kable()
```

| judge_category      | appealed_by_noncitizen |  total | pct_appealed |
|:--------------------|-----------------------:|-------:|:-------------|
| Military attorney   |                   3732 |   7754 | 48.13%       |
| Other new appointee |                  10546 |  22901 | 46.05%       |
| Pre-existing judge  |                  94752 | 203183 | 46.63%       |

### That sometimes forces the cases back to immigration court for further consideration.

For this calculation, we divide the number of proceedings remanded, or
returned by the appeal board to the immigration judge for further
proceedings, by the number of total appeal proceedings decided. We use
the same definition of remanded rulings as the Global Rights Innovation
Lab (GRIL) Clinic at UC Berkeley Law did in a [2026
analysis](https://www.law.berkeley.edu/wp-content/uploads/2026/08/Exploratory-Data-Analysis-of-BIA-Case-for-website-final.pdf):
standard remands (REM), administrative returns (ADR), background check
remands (BCR), and returns to court to correct record deficiencies
(ACR).

However, it should be noted that the rates for standard remands alone
follow a similar pattern, with military attorneys’ remand rates
exceeding those of other judges.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30,
        !absentia,
        is_decided_appeal
    ) |> 
    group_by(judge_category) |> 
    summarize(
        remanded = sum(is_remand, na.rm = TRUE),
        std_remanded = sum(strBIADecision == "REM", na.rm = TRUE),
        decided = sum(is_decided_appeal)
    ) |> 
    mutate(
        pct_remanded = percent(remanded / decided),
        pct_std_remanded = percent(std_remanded / decided)
    ) |> 
    kable()
```

| judge_category | remanded | std_remanded | decided | pct_remanded | pct_std_remanded |
|:---|---:|---:|---:|:---|:---|
| Military attorney | 73 | 47 | 474 | 15.40% | 9.92% |
| Other new appointee | 24 | 16 | 322 | 7.45% | 4.97% |
| Pre-existing judge | 276 | 211 | 3982 | 6.93% | 5.30% |

### The War Horse found that JAGs ordered immigrants to be deported 62% of the time, less than other new appointees since 2025 and longer-serving judges.

``` r
case |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
    ) |> 
    group_by(judge_category) |> 
    summarize(
        removal = sum(is_removal_order),
        total = n()
    ) |> 
    mutate(
        pct_removal = percent(removal / total),
    ) |> 
    kable()
```

| judge_category      | removal |  total | pct_removal |
|:--------------------|--------:|-------:|:------------|
| Military attorney   |   10707 |  17140 | 62.5%       |
| Other new appointee |   68689 |  83743 | 82.0%       |
| Pre-existing judge  |  568392 | 752656 | 75.5%       |

### But JAGs also granted voluntary departure—when an immigrant leaves the country at their own expense to avoid a formal deportation order—in 31% of cases.

``` r
case |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
    ) |> 
    group_by(judge_category) |> 
    summarize(
        voluntary = sum(is_voluntary_departure),
        total = n()
    ) |> 
    mutate(
        pct_voluntary = percent(voluntary / total)
    ) |> 
    kable()
```

| judge_category      | voluntary |  total | pct_voluntary |
|:--------------------|----------:|-------:|:--------------|
| Military attorney   |      5247 |  17140 | 30.6%         |
| Other new appointee |     10470 |  83743 | 12.5%         |
| Pre-existing judge  |     75159 | 752656 | 10.0%         |

### That rate exceeds other judges, likely because JAGs’ caseloads mostly consist of people held in ICE custody who may be more willing to leave voluntarily to avoid further detention.

The calculation below shows that JAGs’ caseload is unusual because it is
dominated by immigrants held in ICE custody. It also shows that most
grants of voluntary departure involve a person in detention.

``` r
case |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
    ) |> 
    group_by(judge_category) |> 
    summarize(
        detained = sum(is_detained, na.rm = TRUE),
        voluntary = sum(is_voluntary_departure, na.rm = TRUE),
        detained_and_vd = sum(is_voluntary_departure & is_detained, na.rm = TRUE),
        total = n()
    ) |> 
    mutate(
        pct_detained = percent(detained / total),
        pct_of_voluntary = percent(detained_and_vd / voluntary)
    ) |> 
    kable()
```

| judge_category | detained | voluntary | detained_and_vd | total | pct_detained | pct_of_voluntary |
|:---|---:|---:|---:|---:|:---|:---|
| Military attorney | 14413 | 5247 | 5165 | 17140 | 84.1% | 98.4% |
| Other new appointee | 20747 | 10470 | 7710 | 83743 | 24.8% | 73.6% |
| Pre-existing judge | 123272 | 75159 | 48811 | 752656 | 16.4% | 64.9% |

We can also see that there is a difference by comparing rates of
voluntary departure across immigrants who are detained and those who are
not.

``` r
case |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
    ) |> 
    group_by(judge_category, is_detained) |> 
    summarize(
        voluntary = sum(is_voluntary_departure, na.rm = TRUE),
        total = n()
    ) |> 
    mutate(
        pct_voluntary_departure = percent(voluntary / total),
    ) |> 
    kable()
```

| judge_category      | is_detained | voluntary |  total | pct_voluntary_departure |
|:--------------------|:------------|----------:|-------:|:------------------------|
| Military attorney   | FALSE       |        82 |   2727 | 3%                      |
| Military attorney   | TRUE        |      5165 |  14413 | 36%                     |
| Other new appointee | FALSE       |      2760 |  62995 | 4.4%                    |
| Other new appointee | TRUE        |      7710 |  20747 | 37.2%                   |
| Other new appointee | NA          |         0 |      1 | 0.0%                    |
| Pre-existing judge  | FALSE       |     26348 | 629379 | 4.2%                    |
| Pre-existing judge  | TRUE        |     48811 | 123272 | 39.6%                   |
| Pre-existing judge  | NA          |         0 |      5 | 0.0%                    |

### Taken together, both types of rulings show that JAGs ordered immigrants to leave the U.S. in 93% of cases, similar to 94% among other judges appointed since 2025. That’s compared with 85% among judges appointed before Trump’s return to office.

In the calculation below, we sum the percentage of cases in which a
judge granted voluntary departure (`pct_voluntary`) and the percentage
of cases in which a judge ordered removal (`pct_removal`) to calculate
`pct_voluntary_and_removal`.

``` r
case |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025")
    ) |> 
    group_by(judge_category) |> 
    summarize(
        voluntary = sum(is_voluntary_departure, na.rm = TRUE),
        removal = sum(is_removal_order),
        total = n()
    ) |> 
    mutate(
        pct_voluntary = percent(voluntary / total),
        pct_removal = percent(removal / total),
        pct_voluntary_and_removal = percent((voluntary + removal) / total)
    ) |> 
    kable()
```

| judge_category | voluntary | removal | total | pct_voluntary | pct_removal | pct_voluntary_and_removal |
|:---|---:|---:|---:|:---|:---|:---|
| Military attorney | 5247 | 10707 | 17140 | 30.6% | 62.5% | 93.1% |
| Other new appointee | 10470 | 68689 | 83743 | 12.5% | 82.0% | 94.5% |
| Pre-existing judge | 75159 | 568392 | 752656 | 10.0% | 75.5% | 85.5% |

### These rates are historically high. In the decade before Trump returned to office in 2025, about half of removal cases ended in deportation or voluntary departure orders.

For this statement, we calculate typical rates of removal and voluntary
departure in the decade before 2025 and since 2025 using immigration
court data processed by the [Deportation Data
Project](https://deportationdata.org/docs/eoir/codebook-processed.html).
It is current as of October 2026.

The query below shows the removal and voluntary departure rates between
2015 and 2024.

``` r
pre_trump_rates <-
    ddp |> 
    filter(
        ij_completion_date_last >= mdy("01/01/2015"),
        ij_completion_date_last < mdy("01/01/2025"),
    ) |> 
   mutate(
        is_removal = case_outcome == "Remove",
        is_voluntary_departure = case_outcome == "Voluntary Departure",
        is_blank = is.na(case_outcome) | str_trim(case_outcome) == ""
   ) |> 
    summarize(
        n_removal = sum(is_removal, na.rm = TRUE),
        n_voluntary = sum(is_voluntary_departure, na.rm = TRUE),
        n_completed = n(),
        n_blank = sum(is_blank, na.rm = TRUE)
    ) |> 
    mutate(
        pct_removal = n_removal / n_completed,
        pct_voluntary = n_voluntary / n_completed,
        pct_removal_vd = pct_removal + pct_voluntary
    )

pre_trump_rates |> 
    collect() |> 
    mutate(across(matches("pct_"), percent)) |> 
    kable()
```

| n_removal | n_voluntary | n_completed | n_blank | pct_removal | pct_voluntary | pct_removal_vd |
|---:|---:|---:|---:|:---|:---|:---|
| 1370351 | 125242 | 3174572 | 1 | 43% | 4% | 47% |

The query below calculates the rates of removal and voluntary departure
since Jan. 20, 2025, which has risen substantially from the previous
10-year period.

``` r
post_trump_rates <-
    ddp |> 
    filter(
        ij_completion_date_last >= mdy("01/20/2025"),
    ) |> 
   mutate(
        is_removal = case_outcome == "Remove",
        is_voluntary_departure = case_outcome == "Voluntary Departure",
        is_blank = is.na(case_outcome) | str_trim(case_outcome) == ""
   ) |> 
    summarize(
        n_removal = sum(is_removal, na.rm = TRUE),
        n_voluntary = sum(is_voluntary_departure, na.rm = TRUE),
        n_completed = n(),
        n_blank = sum(is_blank, na.rm = TRUE)
    ) |> 
    mutate(
        pct_removal = n_removal / n_completed,
        pct_voluntary = n_voluntary / n_completed,
        pct_removal_vd = pct_removal + pct_voluntary
    )

post_trump_rates |>
    collect() |> 
    mutate(across(matches("pct_"), percent)) |> 
    kable()
```

| n_removal | n_voluntary | n_completed | n_blank | pct_removal | pct_voluntary | pct_removal_vd |
|---:|---:|---:|---:|:---|:---|:---|
| 1107149 | 132221 | 1643015 | 0 | 67% | 8% | 75% |

Note that DDP’s methodology and ours differ in several substantial ways.
However, the file `case_historical.R` shows that our methodology
produces a similar result, insofar as it confirms that removals and
voluntary departure have increased and that “about half” is consistent.

### Military attorneys and other newly appointed judges also denied asylum more often than longer-serving immigration judges.

As when we calculated appeal rates, we remove in absentia decisions from
this calculation, because when an immigrant is not present, the judge
almost always issues a removal order, or otherwise dismisses or
terminates their application for asylum. This prevents a judge’s asylum
rates from being skewed by the mixture of cases judges are assigned.

The discussion to follow explains more about the distinction between
merits decisions and all asylum applications.

``` r
asylum_case |> 
    filter(
        !is_dummy_judge,
        max_comp_date >= mdy("10/01/2025"),
        !absentia,
    ) |> 
    group_by(judge_category) |>
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        total = n()
    ) |> 
    mutate(
        pct_deny_merits = percent(denied / (denied + granted)),
        pct_deny_all =  percent(denied / total)
    ) |> 
    kable()
```

| judge_category      | denied | granted |  total | pct_deny_merits | pct_deny_all |
|:--------------------|-------:|--------:|-------:|:----------------|:-------------|
| Military attorney   |   3078 |     191 |   4559 | 94.2%           | 67.51%       |
| Other new appointee |  14173 |     549 |  20804 | 96.3%           | 68.13%       |
| Pre-existing judge  |  98639 |    8548 | 192484 | 92.0%           | 51.25%       |

### Military attorneys and other newly-appointed judges also denied asylum more often than longer-serving immigration judges. JAGs rejected about 67% of the 4,500 asylum cases analyzed, a percentage similar to other newly-appointed peers. Judges appointed before 2025 denied 51% of asylum cases analyzed—a difference of more than 16 percentage points.

The War Horse excluded cases handled in an immigrant’s absence because
their outcomes may not reflect the merits of their asylum claim.

``` r
asylum_case |> 
    filter(
        !is_dummy_judge,
        max_comp_date >= mdy("10/01/2025"),
        !absentia
    ) |>  
    group_by(judge_category) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        total = n()
    ) |> 
    mutate(
        pct_denied =  percent(denied / total)
    ) |> 
    kable()
```

| judge_category      | denied | granted |  total | pct_denied |
|:--------------------|-------:|--------:|-------:|:-----------|
| Military attorney   |   3078 |     191 |   4559 | 67.51%     |
| Other new appointee |  14173 |     549 |  20804 | 68.13%     |
| Pre-existing judge  |  98639 |    8548 | 192484 | 51.25%     |

And 67.51 - 51.25 = 16.26 percentage points.

### When considering only cases decided on their merits, JAGs denied 94% of cases, compared with 92% among longer-serving judges. Other new judges appointed during Trump’s second term denied asylum in 96% of cases.

The previous figures in `pct_denied` include procedural outcomes, such
as cases in which immigrants miss hearings and their asylum applications
are deemed abandoned. Such outcomes are on the rise due to the increased
use of “mega” master hearings, in which one judge is assigned dozens or
hundreds of immigrants’ cases in a day.

``` r
asylum_case |> 
    filter(
        !is_dummy_judge,
        max_comp_date >= mdy("10/01/2025"),
        !absentia
    ) |> 
    group_by(judge_category) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        total = n()
    ) |> 
    mutate(
        pct_deny_merits = percent(denied / (denied + granted)),
        pct_deny_all =  percent(denied / total)
    ) |> 
    kable()
```

| judge_category      | denied | granted |  total | pct_deny_merits | pct_deny_all |
|:--------------------|-------:|--------:|-------:|:----------------|:-------------|
| Military attorney   |   3078 |     191 |   4559 | 94.2%           | 67.51%       |
| Other new appointee |  14173 |     549 |  20804 | 96.3%           | 68.13%       |
| Pre-existing judge  |  98639 |    8548 | 192484 | 92.0%           | 51.25%       |

### While those percentages are fairly similar, they make a real-world difference, given the number of migrant cases being processed under the Trump administration. If judges appointed before 2025 denied asylum at the same rate as the military judges when ruling on the merits, they would have denied asylum 2,285 more times in the period we analyzed.

``` r
pct_deny_jags <-
    asylum_case |> 
    filter(
        !is_dummy_judge,
        max_comp_date >= mdy("10/01/2025"),
        !absentia,
        judge_category == "Military attorney"
    ) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        total = n()
    ) |> 
    mutate(
        pct_deny_merits = (denied / (denied + granted))  
    ) |> 
    pull(pct_deny_merits)

n_merits_existing <-
    asylum_case |> 
    filter(
        !is_dummy_judge,
        max_comp_date >= mdy("10/01/2025"),
        !absentia,
        judge_category == "Pre-existing judge"
    ) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        merits = denied + granted
    ) 

# We multiply the JAGs' denial rate by the number of cases longer-serving judges resolved on the merits.
# Then, we subtract that total from the number of denials the judges actually made. 
comma((pct_deny_jags * n_merits_existing$merits) - n_merits_existing$denied)
```

    [1] "2,285"

### That pattern continues across different nationalities of migrants and circuit courts.

For the next few findings, we used unique asylum applications from the
table `asylum_app`. This enables us to do a more fine-grained analysis
of each ruling on an asylum application, rather than summarizing to the
case level. We limited the analysis to nationalities for which at least
25 applications were decided on the merits.

Here’s the comparison by nationality. We find that for 22 of 23
nationalities with sufficient data, JAGs’ asylum denial rates exceeded
those of longer serving judges. We find that other new appointees’
denial rates exceeded those of pre-2025 judges for 39 of 44 have
nationalities with sufficient data.

`jag_diff` and `new_diff` show that the median difference with
longer-serving judges was 3.4% for JAGs and 4% for other new appointees.

``` r
asylum_app |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
        !absentia
    ) |> 
    group_by(judge_category, nationality) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        merits = denied + granted
    ) |> 
    ungroup() |> 
    filter(merits >= 25) |> 
    mutate(pct_deny = denied / merits) |> 
    select(-denied, -merits, -granted) |> 
    pivot_wider(names_from = judge_category, values_from = pct_deny) |> 
    mutate(
        jag_greater_than_existing = `Military attorney` > `Pre-existing judge`,
        new_greater_than_existing = `Other new appointee` > `Pre-existing judge`,
        jag_diff = `Military attorney` - `Pre-existing judge`,
        new_diff = `Other new appointee` - `Pre-existing judge`
    ) |> 
    summarize(
        jag_total = sum(!is.na(jag_greater_than_existing)),
        jag_greater_than_existing = sum(jag_greater_than_existing, na.rm = TRUE),
        new_total = sum(!is.na(new_greater_than_existing)),
        new_greater_than_existing = sum(new_greater_than_existing, na.rm = TRUE),
        jag_diff = median(jag_diff, na.rm = TRUE),
        new_diff = median(new_diff, na.rm = TRUE)
    ) |>  
    kable()
```

| jag_total | jag_greater_than_existing | new_total | new_greater_than_existing | jag_diff | new_diff |
|---:|---:|---:|---:|---:|---:|
| 23 | 22 | 44 | 39 | 0.0342394 | 0.0401855 |

And here is the equivalent calculation for circuit courts.

``` r
asylum_app |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
        !absentia
    ) |> 
    group_by(judge_category, circuit_court) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        merits = denied + granted
    ) |> 
    ungroup() |> 
    filter(merits >= 25) |> 
    mutate(pct_deny = denied / merits) |> 
    select(-denied, -merits, -granted) |> 
    pivot_wider(names_from = judge_category, values_from = pct_deny) |> 
    mutate(
        jag_greater_than_existing = `Military attorney` > `Pre-existing judge`,
        new_greater_than_existing = `Other new appointee` > `Pre-existing judge`,
        jag_diff = `Military attorney` - `Pre-existing judge`,
        new_diff = `Other new appointee` - `Pre-existing judge`
    ) |> 
    summarize(
        jag_total = sum(!is.na(jag_greater_than_existing)),
        jag_greater_than_existing = sum(jag_greater_than_existing, na.rm = TRUE),
        new_total = sum(!is.na(new_greater_than_existing)),
        new_greater_than_existing = sum(new_greater_than_existing, na.rm = TRUE),
        jag_diff = median(jag_diff, na.rm = TRUE),
        new_diff = median(new_diff, na.rm = TRUE)
    ) |>  
    kable()
```

| jag_total | jag_greater_than_existing | new_total | new_greater_than_existing | jag_diff | new_diff |
|---:|---:|---:|---:|---:|---:|
| 8 | 6 | 11 | 11 | 0.0307153 | 0.0333977 |

### Army Reserve Lt. Col. Christopher Day, a member of the first group of military lawyers assigned to immigration courts in October 2025, was fired after deciding just nine removal proceedings. He granted some form of relief in seven of them.

For this calculation, we used `proceeding`, which measures each
adjudication a judge makes in a case, rather than summarizing to the
case level.

The following shows that he granted relief in seven of nine decided
removal cases.

``` r
proceeding |> 
    filter(judge_code == "CHD") |> 
    summarize(
        relief_granted = sum(is_relief_granted),
        total = n()
    ) |> 
    kable()
```

| relief_granted | total |
|---------------:|------:|
|              7 |     9 |

### Together, \[JAGs\] issued decisions in more than 17,000 cases.

``` r
case |>  
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
        judge_category == "Military attorney"
    ) |> 
    summarize(
        total = n()
    ) |> 
    kable()
```

| total |
|------:|
| 17140 |

### \[Johnson\] granted asylum at a rate of about four times the average since Trump’s return to office.

``` r
asylum_app |> 
    filter(
        judge_code == "JVJ",
        !absentia
    ) |> 
    summarize(
        min_date = min(COMP_DATE),
        max_date = max(COMP_DATE),
        decided = n(),
        granted = sum(is_granted)
    ) |> 
    mutate(
        grant_rate = percent(granted / decided)
    ) |> 
    kable()
```

| min_date   | max_date   | decided | granted | grant_rate |
|:-----------|:-----------|--------:|--------:|:-----------|
| 2025-01-21 | 2026-04-09 |     360 |     117 | 32%        |

The average during the same period was about 8%. 32% / 8% = 4.

``` r
asylum_app |> 
    filter(
        !absentia,
        COMP_DATE <= mdy("04/09/2026")
    ) |> 
    summarize(
        min_date = min(COMP_DATE),
        max_date = max(COMP_DATE),
        decided = n(),
        granted = sum(is_granted)
    ) |> 
    mutate(
        grant_rate = percent(granted / decided)
    ) |> 
    kable()
```

| min_date   | max_date   | decided | granted | grant_rate |
|:-----------|:-----------|--------:|--------:|:-----------|
| 2025-01-20 | 2026-04-09 |  326203 |   26837 | 8%         |

For completeness, here’s how Johnson compared to other judges as a share
of grants and denials on the merits only.

``` r
asylum_app |> 
    filter(
        judge_code == "JVJ",
        !absentia
    ) |> 
    summarize(
        min_date = min(COMP_DATE),
        max_date = max(COMP_DATE),
        granted = sum(is_granted),
        denied = sum(is_denied)
    ) |> 
    mutate(
        grant_rate_merits = percent(granted / (denied + granted))
    ) |> 
    kable()
```

| min_date   | max_date   | granted | denied | grant_rate_merits |
|:-----------|:-----------|--------:|-------:|:------------------|
| 2025-01-21 | 2026-04-09 |     117 |     54 | 68%               |

The `grant_rate_merits` average during the same period was about 16%.
68% / 16% = 4.25.

``` r
asylum_app |> 
    filter(
        !absentia,
        COMP_DATE <= mdy("04/09/2026")
    ) |> 
    summarize(
        min_date = min(COMP_DATE),
        max_date = max(COMP_DATE),
        granted = sum(is_granted),
        denied = sum(is_denied)
    ) |> 
    mutate(
        grant_rate_merits = percent(granted / (denied + granted))
    ) |> 
    kable()
```

| min_date   | max_date   | granted | denied | grant_rate_merits |
|:-----------|:-----------|--------:|-------:|:------------------|
| 2025-01-20 | 2026-04-09 |   26837 | 143297 | 16%               |

### The War Horse found that since October 2025, military attorneys’ decisions have been appealed more frequently than those of judges appointed before Trump’s second term and have been returned to immigration courts at higher rates. About 32% of proceedings decided by JAGs were appealed, nearly six percentage points higher than the rate for longer-serving judges and roughly equal to that of other judges appointed since 2025.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30,
        !absentia
    ) |> 
    group_by(judge_category) |> 
    summarize(
        appealed = sum(is_appealed),
        total = n()
    ) |> 
    mutate(
        pct_appealed = percent(appealed / total)
    ) |>
    kable()
```

| judge_category      | appealed |  total | pct_appealed |
|:--------------------|---------:|-------:|:-------------|
| Military attorney   |     4346 |  13463 | 32.28%       |
| Other new appointee |    11116 |  34087 | 32.61%       |
| Pre-existing judge  |    99539 | 375264 | 26.53%       |

### Still, The War Horse found that JAGs’ decisions were remanded to immigration courts at roughly twice the rates of those issued by judges appointed before Trump’s second term and fellow new appointees.

This calculation measures remands as a share of all decided appeals.

``` r
appeal |> 
    filter(
        !is_dummy_judge, 
        month_outcome >= mdy("10/01/2025"),
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30,
        !absentia,
        is_decided_appeal
    ) |> 
    group_by(judge_category) |> 
    summarize(
        remanded = sum(is_remand, na.rm = TRUE),
        decided = sum(is_decided_appeal)
    ) |> 
    mutate(
        pct_remanded = percent(remanded / decided)
    ) |> 
    kable()
```

| judge_category      | remanded | decided | pct_remanded |
|:--------------------|---------:|--------:|:-------------|
| Military attorney   |       73 |     474 | 15.40%       |
| Other new appointee |       24 |     322 | 7.45%        |
| Pre-existing judge  |      276 |    3982 | 6.93%        |

## Data visuals

The following code snippets reproduce the data used in published
graphics for this story.

### Sankey diagram: Case outcomes

``` r
case |> 
    filter(
        !is_dummy_judge, 
        judge_category == "Military attorney",
        COMP_DATE >= mdy("10/01/2025"),
    ) |> 
    group_by(case_outcome) |> 
    summarize(
        n = n()
    ) |> 
    arrange(desc(n)) |> 
    mutate(
        target = "decided removal cases",
        case_outcome = paste0(str_to_sentence(case_outcome), ":")
    ) |> 
    write_csv(here("data-output/flourish/military_outcomes.csv"))
```

### 100% bars: Asylum overall outcomes and merits decisions

``` r
all_outcomes2 <-
    asylum_case |> 
    filter(
        !is_dummy_judge,
        max_comp_date >= mdy("10/01/2025"),
        !absentia
    ) |> 
    mutate(
        judge_category =
            case_when(
                judge_category == "Military attorney" ~ "Military attorneys serving as temporary judges",
                judge_category == "Other new appointee" ~ "Other judges appointed since 2025",
                judge_category == "Pre-existing judge" ~ "Longer-serving judges"
            )
    ) |> 
    group_by(judge_category) |> 
    summarize(
        Denied = sum(is_denied),
        Granted = sum(is_granted),
        total = n()
    ) |> 
    mutate(
        `Non-merits outcomes, incl. withdrawn, not adjudicated, abandoned, and admin. closure` = 
            total - Denied - Granted,
        across(2:5, ~ (. / total) * 100),
        Facet = "All outcomes: What happens to immigrants who apply for asylum"
    ) |> 
    select(Facet, judge_category, everything(), -total)

merits_outcomes2 <-
    asylum_case |> 
    filter(
        !is_dummy_judge,
        max_comp_date >= mdy("10/01/2025"),
        !absentia
    ) |> 
    mutate(
        judge_category =
            case_when(
                judge_category == "Military attorney" ~ "Military attorneys serving as temporary judges",
                judge_category == "Other new appointee" ~ "Other judges appointed since 2025",
                judge_category == "Pre-existing judge" ~ "Longer-serving judges"
            )
    ) |> 
    group_by(judge_category) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted)
    ) |> 
    mutate(
        Denied = (denied / (denied + granted)) * 100,
        Granted = (granted / (denied + granted)) * 100,
        Facet = "Merits decisions only: What happens if an immigrant gets a full asylum hearing"
    ) |> 
    select(Facet, judge_category, Denied, Granted)

bind_rows(
    all_outcomes2,
    merits_outcomes2
    ) |> 
    replace_na(list(`Non-merits outcomes, incl. withdrawn, not adjudicated, abandoned, and admin. closure` = 0)) |> 
    write_csv(here("data-output/flourish/asylum_outcomes2.csv"))
```

### Asylum by nationality, difference bars

``` r
asylum_by_nationality <-
    asylum_app |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
        !absentia
    ) |> 
    mutate(
        judge_category =
            case_when(
                judge_category == "Military attorney" ~ "Military attorneys serving as temporary judges",
                judge_category == "Other new appointee" ~ "Other judges appointed since 2025",
                judge_category == "Pre-existing judge" ~ "Longer-serving judges"
            ),
        nationality = str_to_title(nationality)
    ) |> 
    group_by(judge_category, nationality) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        merits = denied + granted
    ) |> 
    ungroup() |> 
    filter(merits >= 25) |> 
    mutate(pct_deny = denied / merits) |> 
    group_by(nationality) |> 
    mutate(n = n()) |> 
    filter(n == 3) |> 
    ungroup() 

asylum_by_nationality |> 
    filter(judge_category != "Longer-serving judges") |> 
    left_join(
        asylum_by_nationality |> 
            filter(judge_category == "Longer-serving judges") |> 
            select(nationality, "longer_pct_deny" = pct_deny),
        by = "nationality",
        relationship = "many-to-one"
    ) |> 
    mutate(
        diff = pct_deny - longer_pct_deny
    ) |> 
    filter(!is.na(diff)) |> 
    select(-denied, -granted, -merits, -pct_deny, -n) |> 
    pivot_wider(names_from = judge_category, values_from = diff) |> 
    arrange(desc(`Military attorneys serving as temporary judges`)) |> 
    write_csv(here("data-output/flourish/asylum_denial_rates_nationality_difference.csv"))
```

### Asylum by circuit court, difference bars

``` r
asylum_by_circuit_court <-
    asylum_app |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
        !absentia
    ) |> 
    mutate(
        judge_category =
            case_when(
                judge_category == "Military attorney" ~ "Military attorneys serving as temporary judges",
                judge_category == "Other new appointee" ~ "Other judges appointed since 2025",
                judge_category == "Pre-existing judge" ~ "Longer-serving judges"
            )
    ) |> 
    group_by(judge_category, circuit_court) |> 
    summarize(
        denied = sum(is_denied),
        granted = sum(is_granted),
        merits = denied + granted
    ) |> 
    ungroup() |> 
    filter(merits >= 25) |> 
    mutate(pct_deny = denied / merits) |> 
    group_by(circuit_court) |> 
    mutate(n = n()) |> 
    filter(n == 3) |> 
    ungroup() 

asylum_by_circuit_court |> 
    filter(judge_category != "Longer-serving judges") |> 
    left_join(
        asylum_by_circuit_court |> 
            filter(judge_category == "Longer-serving judges") |> 
            select(circuit_court, "longer_pct_deny" = pct_deny),
        by = "circuit_court",
        relationship = "many-to-one"
    ) |> 
    mutate(
        diff = pct_deny - longer_pct_deny
    ) |> 
    filter(!is.na(diff)) |> 
    select(-denied, -granted, -merits, -pct_deny, -n) |> 
    pivot_wider(names_from = judge_category, values_from = diff) |> 
    arrange(desc(`Military attorneys serving as temporary judges`)) |> 
    write_csv(here("data-output/flourish/asylum_denial_rates_circuit_court_difference.csv"))
```

### Appeals by circuit court, difference bars

``` r
appeals_by_circuit <-
    appeal |> 
    filter(
        !is_dummy_judge,
        COMP_DATE >= mdy("10/01/2025"),
        !absentia,
        !appeal_before_proceeding,
        !bia_before_appeal,
        !window_30
    ) |> 
    mutate(
        judge_category =
            case_when(
                judge_category == "Military attorney" ~ "Military attorneys serving as temporary judges",
                judge_category == "Other new appointee" ~ "Other judges appointed since 2025",
                judge_category == "Pre-existing judge" ~ "Longer-serving judges"
            )
    ) |> 
    group_by(judge_category, circuit_court) |> 
     summarize(
        total = n(),
        appealed = sum(is_appealed),
    ) |> 
    ungroup() |> 
    filter(total >= 25) |> 
    group_by(circuit_court) |> 
    mutate(n = n()) |> 
    ungroup() |> 
    filter(n == 3) |> 
    mutate(
        appeal_rate = if_else(total > 0, appealed / total, 0),
    ) |> 
    select(-total, -appealed, -n)

appeals_by_circuit |> 
    filter(judge_category != "Longer-serving judges") |> 
    left_join(
        appeals_by_circuit |> 
            filter(judge_category == "Longer-serving judges") |> 
            select(circuit_court, "longer_pct_appeal" = appeal_rate),
        by = "circuit_court",
        relationship = "many-to-one"
    ) |> 
    mutate(diff = appeal_rate - longer_pct_appeal) |> 
    filter(!is.na(diff)) |> 
    select(-appeal_rate, -longer_pct_appeal) |> 
    pivot_wider(names_from = judge_category, values_from = diff) |>
    arrange(desc(`Military attorneys serving as temporary judges`)) |> 
    write_csv(here("data-output/flourish/appeal_rates_circuit_difference.csv"))
```
