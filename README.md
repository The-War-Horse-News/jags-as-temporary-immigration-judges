# Trump Sent Military Lawyers to Immigration Courts. They’ve Ordered More Than 10,000 Deportations.

This repository contains the code to re-create the data findings and visuals from The War Horse story, ["Trump Sent Military Lawyers to Immigration Courts. They’ve Ordered More Than 10,000 Deportations."](https://thewarhorse.org/trump-military-lawyers-immigration-judges-deportations/)

## Data

Our reporting uses immigration court data from the Executive Office for Immigration Review’s (EOIR) September 2026 monthly release. We also used processed removal case data published by the [Deportation Data Project at UC Berkeley and UCLA](https://deportationdata.org/docs/eoir/codebook-processed.html). Additionally, we referenced research by [Mobile Pathways](https://www.mobilepathways.org/), a nonprofit that analyzes immigration court data, as a sanity check of our work.

In EOIR [immigration court data](https://www.justice.gov/eoir/foia-library-0), a single case may involve multiple court proceedings and appeals, and a single proceeding may include multiple hearings and applications for legal relief. Each level is tracked in a separate table, which can be linked by unique identifiers.

The Deportation Data Project has compiled a codebook documenting the original dataset, which is [available here](https://deportationdata.org/docs/eoir.html). We are additionally grateful for research by the [Vera Institute of Justice](https://www.vera.org/), [Mobile Pathways](https://www.mobilepathways.org/), [bklg](https://bklg.org/blog/), [The Transactional Records Access Clearinghouse (TRAC)](https://tracreports.org/immigration/), and the [Global Rights Innovation Lab Clinic at UC Berkeley](https://www.law.berkeley.edu/wp-content/uploads/2026/08/Exploratory-Data-Analysis-of-BIA-Case-for-website-final.pdf), which also informed our analysis.

## Methodology

### Judge directory

We compiled data about temporary immigration judges using EOIR [press releases](https://www.justice.gov/eoir/notices-and-press-releases). We then matched judges to EOIR’s judge lookup table using their first and last names. We identified temporary immigration judges as service members based on their official biography. We further verified JAGs’ service with the relevant branch where the records did not precisely state their duty status. Our directory includes JAGs named to serve as temporary immigration judges through July 2026.

We also created a True/False flag that identifies what we call “dummy judges”, which are [generic, non-individual EOIR judge codes](https://storage.googleapis.com/pf-methodology/judge-profile-methodology.pdf) such as “Visiting Judge” and “Detail Judge.” We removed these judges from downstream analysis. 

In addition, judges who previously served in immigration court but received new positions during President Trump's second term were classified as new appointees throughout the analysis.

We grouped judges into three categories based on the date they were added to EOIR’s lookup table and information from EOIR press releases: military attorneys, other judges appointed since President Donald Trump’s second inauguration in 2025, and longer-serving judges who served in the same role before 2025. Where a military attorney serving as a temporary immigration judge later became a permanent immigration judge as their civilian job, we labeled them as a post-2025 appointee following the announcement of their permanent appointment. 

In some instances, we simplified the analysis from three to two judge categories in order to directly compare military attorneys to all of their civilian peers combined.

For further details, please see the script `judge_directory_production.R`. 

### Removal cases

To analyze judges' case outcomes, we combined immigration court data on cases and court proceedings with our hand-compiled directory of JAGs serving as temporary immigration judges. Each row represents one unique removal case, which may include multiple [court proceedings](https://deportationdata.org/docs/eoir/codebook-original.html#:~:text=investigated%20this%20table.-,Proceeding,transfer%2C%20or%20if%20an%20immigration%20judge%20decision%20is%20remanded%20on%20appeal.,-Reps%20Assigned) and [hearings](https://deportationdata.org/docs/eoir/codebook-original.html#:~:text=with%20a%20case.-,Schedule,other%20potentially%20relevant%20information%20(e.g.%2C%20immigration%20judge%2C%20hearing%20location%2C%20etc.).,-Three%20Member%20Referrals). 

We included only cases with proceeding completion dates on or after Inauguration Day 2025. In analysis downstream, we further filtered only to records containing a recorded decision code (`DEC_CODE`). This excluded nonfinal, administrative decisions such as changes of venue, transfers, failure to prosecute, zero bond and a small number of administrative closures.

Cases are matched to the most recently completed proceeding, regardless of whether other proceedings in the same case remain pending.

We largely categorized case outcomes according to the same definitions applied in the [Vera Institute of Justice’s May 2026 research note, “Newly Appointed Judges and the Rise of Voluntary Departure in Immigration Court”](https://vera-institute.files.svdcdn.com/production/downloads/publications/Newly-Appointed-Judges-and-the-Rise-of-Voluntary-Departure-in-Immigration-Court_2026-05-07-200943_qkho.pdf?dm=1778184583). However, we report withdrawn cases separately from removal orders and exclude the nonfinal decisions listed above.

For further details, please see the script `case.R`.

### Removal proceedings

For more fine-grained analysis, we also created a table in which each row represents a removal case court proceeding, which is [“a single adjudication in a single immigration court”](https://deportationdata.org/docs/eoir/codebook-original.html#:~:text=investigated%20this%20table.-,Proceeding,transfer%2C%20or%20if%20an%20immigration%20judge%20decision%20is%20remanded%20on%20appeal.,-Reps%20Assigned). This means that multiple rows may describe the same immigration case. For further details, please see the script `proceeding.R`.

### Asylum cases

To analyze the outcomes of cases that included an application for asylum, we merged the case, proceeding, and application tables with our judge directory. 

We included only applications for asylum and excluded all other forms of relief. We also limited the analysis to asylum applications that have a recorded outcome and proceedings that were completed on or after Inauguration Day 2025. We included all case types and retained cases even if other proceedings in the same case remain pending. Each row represents a case linked to its most recently completed proceeding, which is subsequently linked to its most recently received application meeting the above criteria. 

We used the same asylum outcome definitions as those described in [Mobile Pathways’ Asylum Navigator methodology](https://storage.googleapis.com/pf-methodology/asylum-navigator-methodology.pdf).

We removed cases in which the immigrant did not appear in court ([_in absentia_ rulings](https://www.justice.gov/eoir/policy-manual-eoir/part-II/icpm/chapter-3-16)) from downstream analysis of asylum rates because judges typically issue removal orders, dismiss, or terminate applications for asylum under these circumstances. This helps us to compare judges on a more equal footing, because such orders might not represent a judge’s specific assessment of a case. 

For further details, please see the script `asylum_case.R`.

### Asylum applications

For some downstream analysis, we wished to analyze decisions on individual asylum applications. This dataset retains all applications within a given case, so long as it had proceedings completed on or after January 20, 2025. Each application is counted as a separate row. For further details, please see the script `asylum_application.R`.

### Hearings

To analyze the prevalence of remote hearings, we combined immigration court data on scheduled hearings with our judge directory. We kept rows with hearing dates scheduled on or after January 20, 2025. 

To approximate hearings that actually occurred, in downstream analysis we excluded hearings that did not specify a hearing medium, those with an explicit indicator that they did not occur, and those listing the following four adjournment reason codes (59, 74, 99 and 8A). This methodology is similar to the process used by the [Government Accountability Office](https://www.gao.gov/assets/890/887685.pdf#page=28) (GAO) in a July 2026 analysis of immigration court data. However, we lack GAO’s access to digital audio recordings of court hearings.

To compress the data for ease of use in later analysis, we grouped and summarized, retaining a count that we use to weight downstream calculations. 

For further details, please see the script `hearings.R`.

### Appeals

To analyze the rate at which parties to an immigration court case appealed judges’ decisions, and decisions by the Board of Immigration Appeals (BIA), we combined the appeal table and the proceeding table. Each row represents either an unappealed proceeding or an individual appeal linked to a proceeding.

We limited the analysis to case appeals that challenged an immigration judge's decision in removal cases and involved a proceeding completed on or after Inauguration Day 2025. As with our case-level analysis, we included only cases with a recorded decision code (`DEC_CODE`).

Because parties have 30 days to appeal a judge's decision, we flagged all proceedings completed within the most recent 30-day period covered by EOIR data. We also flagged rows with anomalous dates indicating that an appeal was filed before a proceeding occurred. These flags enable us to drop these rows in downstream analysis.

We refactored appeal outcome codes according to the same logic used by the [Global Rights Innovation Lab Clinic at UC Berkeley](https://www.law.berkeley.edu/wp-content/uploads/2026/08/Exploratory-Data-Analysis-of-BIA-Case-for-website-final.pdf) in an August 2026 study of BIA case appeal outcomes.

We excluded [_in absentia_ rulings](https://www.justice.gov/eoir/policy-manual-eoir/part-II/icpm/chapter-3-16) from later analysis calculating appeal rates, because those decisions [cannot be directly appealed](https://www.justice.gov/eoir/reference-materials/ic/chapter-5/9) to the Board of Immigration Appeals.

Our analysis did not explore immigration judge’s subsequent decisions following remand by the Board of Immigration Appeals.

### Factcheck document

Our [factcheck document](https://github.com/The-War-Horse-News/jags-as-temporary-immigration-judges/blob/main/analysis/factcheck_publish.md) reproduces each of the data findings in our story. Unless otherwise noted, we limited all downstream analysis to the period since October 2025, the month the Trump administration announced the first group of military attorneys detailed as temporary immigration judges identified in our research.

### Limitations and caveats

EOIR data [records immigration court outcomes](https://deportationdata.org/docs/eoir/codebook-processed.html), not whether a person was actually deported from the U.S. 

TRAC, a nonpartisan data research center, has [documented](https://tracreports.org/immigration/reports/580/) numerous irregularities in EOIR court data. Our analysis sought to minimize their impact by using command-line utilities to repair EOIR files, comparing row counts to those reported in EOIR’s `Count.txt` file, and sanity checking final outputs against those produced by other authors.

There are also [documented issues](https://storage.googleapis.com/pf-methodology/judge-profile-methodology.pdf) with the accuracy and timeliness of EOIR court data.

### License

This repository is released under a [Creative Commons BY-NC 4.0 license](https://creativecommons.org/licenses/by-nc/4.0/). You can use it for noncommercial purposes if you attribute it to The War Horse and [link to our reporting](https://thewarhorse.org/trump-military-lawyers-immigration-judges-deportations/).


