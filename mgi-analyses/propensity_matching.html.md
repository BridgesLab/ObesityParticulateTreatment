---
title: "Propensity Matching for Pneumonia Incidence"
author: "Dave Bridges"
date: "2025-12-01"
editor: source
format:
  html:
    toc: true
    toc-location: right
    keep-md: true
    code-fold: true
    code-summary: "Show the code"
  gfm:
    html-math-method: webtex

theme: journal

execute:
  echo: true
  warning: false

knitr:
  opts_chunk:
    fig-path: "figures/"          # folder for all figure files
    dev: ["png", "pdf"]           # both formats for every plot
    dpi: 300                      # ← this is the correct place for resolution
    dev.args:
      png:
        type: "cairo-png"         # better anti-aliasing / font rendering (optional but recommended)
      pdf:
        family: "sans"            # font family (optional)
---



::: {.cell}

```{.r .cell-code}
# hide this code chunk
#| echo: false
#| message: false

# defines the se function
se <- function(x) {
  sd(x, na.rm = TRUE) / sqrt(length(x))
}

#load these packages, nearly always needed
library(tidyverse)
library(knitr)

# sets maize and blue color scheme
color_scheme <- c("#00274c", "#ffcb05")
```
:::


## Data Entry


::: {.cell}

```{.r .cell-code}
library(readr)
filename <- 'Case_Control_Pneumonia_Incidence.csv'
data <- read_csv(filename) |>
  mutate(Race.Ethnicity = case_when(RaceName=="African American" ~ "Black",
                                    RaceName=="Caucasian"~"White",
                                    RaceName=="Asian"~"Asian",
                                    EthnicityName=="Hispanic or Latino"~"Hispanic or Latino",
                                    is.na(RaceName)~"Other",
                                    is.na(EthnicityName)~"Other",
                                    .default="Other")) 

library(janitor)

tabyl(data, Race.Ethnicity,CaCo_Incidence)|>
  adorn_percentages("col") %>%          # row percentages (each row sums to 100%)
  adorn_pct_formatting(digits = 0) %>%  # show as 23% instead of 0.23
  adorn_ns(position = "front") %>%      # puts counts in front: 45 (23%)
  adorn_title("combined") |> kable(caption="Counts by race/ethnicity prior to matching")
```

::: {.cell-output-display}


Table: Counts by race/ethnicity prior to matching

|Race.Ethnicity/CaCo_Incidence |0            |1           |
|:-----------------------------|:------------|:-----------|
|Asian                         |2,711  (4%)  |32  (1%)    |
|Black                         |5,232  (7%)  |195  (9%)   |
|Hispanic or Latino            |1,255  (2%)  |17  (1%)    |
|Other                         |2,980  (4%)  |53  (2%)    |
|White                         |64,705 (84%) |1,994 (87%) |


:::

```{.r .cell-code}
tabyl(data, GenderCode,CaCo_Incidence)|>
  adorn_percentages("col") %>%          # row percentages (each row sums to 100%)
  adorn_pct_formatting(digits = 0) %>%  # show as 23% instead of 0.23
  adorn_ns(position = "front") %>%      # puts counts in front: 45 (23%)
  adorn_title("combined") |> kable(caption="Counts by gender prior to matching")
```

::: {.cell-output-display}


Table: Counts by gender prior to matching

|GenderCode/CaCo_Incidence |0            |1           |
|:-------------------------|:------------|:-----------|
|F                         |41,887 (54%) |1,063 (46%) |
|M                         |34,996 (46%) |1,228 (54%) |


:::

```{.r .cell-code}
data |>
  group_by(CaCo_Incidence) |>
  summarise(Mean = mean(AgeInYears,na.rm=T),
            SD = sd(AgeInYears, na.rm=T),
            n = length(AgeInYears)) -> age.summary.pre

age.summary.pre |>
  kable(caption="mean age by gender prior to matching")
```

::: {.cell-output-display}


Table: mean age by gender prior to matching

| CaCo_Incidence|     Mean|       SD|     n|
|--------------:|--------:|--------:|-----:|
|              0| 56.63170| 17.50158| 76883|
|              1| 57.34236| 16.58197|  2291|


:::
:::


Loaded in case-control unmatched file Case_Control_Pneumonia_Incidence.csv.  This input file was most recently updated on 2026-12-23.  This script was most recently updated on Wed Dec 23 15:14:08 2026.

## Propensity Matching

The goal is to try to match cases by BMI, age, race, ethnicity and gender, with exact matches on the last three.


::: {.cell}

```{.r .cell-code}
library(MatchIt)

# ---------------------------------------------------------------------------
# MATCHING APPROACH.  Set this, and only this, to switch methods.
#
#   "continuous" : Mahalanobis nearest neighbour on BMI + age,
#                  exact on sex and race/ethnicity
#   "agegroup"   : nearest neighbour on BMI only, exact on sex,
#                  race/ethnicity and 10-year age band
#
# The choice is echoed in the tables, in the narrative, and as a column in the
# written-out matched data, so any downstream file states the method that
# produced it.  Do not override matched_data_final further down.
# ---------------------------------------------------------------------------
matching_approach <- "continuous"

stopifnot(matching_approach %in% c("continuous", "agegroup"))

approach_label <- c(continuous = "continuous age matching",
                    agegroup   = "age-group exact matching")[[matching_approach]]

# ---------------------------------------------------------------------------
# BMI VALIDITY BOUNDS.  A BMI outside these bounds is treated as a data-entry
# error rather than a real measurement, and the patient cannot be matched.
# demographic-summary.qmd reads the same bounds from its own header - keep the
# two in step, or better, read EligibleForMatching.csv (written below) instead
# of re-deriving eligibility anywhere downstream.
# ---------------------------------------------------------------------------
bmi.min <- 10
bmi.max <- 100

# PRISMA counts - before any exclusions
n_cases_initial    <- sum(data$CaCo_Incidence == 1, na.rm = TRUE)
n_controls_initial <- sum(data$CaCo_Incidence == 0, na.rm = TRUE)

# Flag each eligibility criterion separately so that exclusions can be counted
# by reason in BOTH arms.  These flags mirror the filter used to build
# match_data_proposed below - keep the two in step if either is edited.
eligibility <- data |>
  filter(!is.na(CaCo_Incidence)) |>
  mutate(
    Arm       = if_else(CaCo_Incidence == 1, "Cases", "Controls"),
    fail_bmi  = is.na(BMI) | BMI <= bmi.min | BMI >= bmi.max,
    fail_age  = !is.finite(AgeInYears),
    fail_race = is.na(Race.Ethnicity),
    fail_sex  = is.na(GenderCode),
    fail_any  = fail_bmi | fail_age | fail_race | fail_sex
  )

# Reasons are reported hierarchically (BMI first) so that the individual
# reasons sum to the total excluded rather than double-counting patients who
# fail more than one criterion.
exclusions_by_arm <- eligibility |>
  group_by(Arm) |>
  summarise(
    Identified                   = n(),
    `Missing or implausible BMI` = sum(fail_bmi),
    `Missing or non-finite age`  = sum(fail_age & !fail_bmi),
    `Missing race/ethnicity`     = sum(fail_race & !fail_bmi & !fail_age),
    `Missing sex`                = sum(fail_sex & !fail_bmi & !fail_age & !fail_race),
    `Excluded, any reason`       = sum(fail_any),
    Eligible                     = sum(!fail_any),
    .groups = "drop"
  )

exclusions_by_arm |>
  kable(caption = "Exclusions from the matching pool, by arm")
```

::: {.cell-output-display}


Table: Exclusions from the matching pool, by arm

|Arm      | Identified| Missing or implausible BMI| Missing or non-finite age| Missing race/ethnicity| Missing sex| Excluded, any reason| Eligible|
|:--------|----------:|--------------------------:|-------------------------:|----------------------:|-----------:|--------------------:|--------:|
|Cases    |       2291|                        275|                         0|                      0|           0|                  275|     2016|
|Controls |      76883|                         23|                         0|                      0|           0|                   23|    76860|


:::

```{.r .cell-code}
# Scalars used in the PRISMA table and the narrative below
n_cases_no_bmi      <- sum(eligibility$fail_bmi & eligibility$Arm == "Cases")
n_controls_no_bmi   <- sum(eligibility$fail_bmi & eligibility$Arm == "Controls")
n_cases_excluded    <- sum(eligibility$fail_any & eligibility$Arm == "Cases")
n_controls_excluded <- sum(eligibility$fail_any & eligibility$Arm == "Controls")

match_data_proposed <- data |>
  filter(
    !is.na(CaCo_Incidence),
    !is.na(BMI),
    BMI > bmi.min, BMI < bmi.max,   # exclude implausible values
    is.finite(AgeInYears),
    !is.na(Race.Ethnicity),
    !is.na(GenderCode)
  ) |>
  mutate(
    GenderCode     = factor(GenderCode),
    Race.Ethnicity = factor(Race.Ethnicity),
    AgeGroup       = factor(case_when(
      AgeInYears <  40 ~ "0-40",
      AgeInYears <  50 ~ "40-50",
      AgeInYears <  60 ~ "50-60",
      AgeInYears <  70 ~ "60-70",
      TRUE             ~ "70+"),
      levels = c("0-40","40-50","50-60","60-70","70+"))
  )

n_cases_eligible    <- sum(match_data_proposed$CaCo_Incidence == 1)
n_controls_eligible <- sum(match_data_proposed$CaCo_Incidence == 0)

# Record who was eligible for matching, so that downstream scripts can report
# the matching pool without re-implementing the eligibility rule.  Table 1 in
# demographic-summary.qmd reads this to define its Controls column.
match_data_proposed |>
  select(DeID_PatientID, CaCo_Incidence) |>
  write_csv("EligibleForMatching.csv")

# Continuous age matching (original)
m.out.all <- matchit(CaCo_Incidence ~ BMI + AgeInYears,
                   data = match_data_proposed,
                   method = "nearest",
                   distance = "mahalanobis",
                   exact = c("GenderCode", "Race.Ethnicity"),
                   ratio = 3)

# Age-group exact matching (new) - exact on age band, nearest on BMI only
m.out.agegroup <- matchit(CaCo_Incidence ~ BMI,
                   data = match_data_proposed,
                   method = "nearest",
                   distance = "mahalanobis",
                   exact = c("GenderCode", "Race.Ethnicity", "AgeGroup"),
                   ratio = 3)

matched_data         <- match.data(m.out.all)
matched_data_agegroup <- match.data(m.out.agegroup)

# PRISMA counts - continuous age matching
n_cases_matched    <- sum(matched_data$CaCo_Incidence == 1)
n_controls_matched <- sum(matched_data$CaCo_Incidence == 0)
n_cases_unmatched  <- n_cases_eligible - n_cases_matched

# PRISMA counts - age-group matching
n_cases_matched_ag    <- sum(matched_data_agegroup$CaCo_Incidence == 1)
n_controls_matched_ag <- sum(matched_data_agegroup$CaCo_Incidence == 0)
n_cases_unmatched_ag  <- n_cases_eligible - n_cases_matched_ag

# Compare matching approaches
tibble(
  Approach       = c("Continuous age", "Age-group exact"),
  Key            = c("continuous", "agegroup"),
  Cases_matched  = c(n_cases_matched, n_cases_matched_ag),
  Controls       = c(n_controls_matched, n_controls_matched_ag),
  Cases_lost     = c(n_cases_unmatched, n_cases_unmatched_ag)
) |>
  mutate(Used = if_else(Key == matching_approach, "<-- used in this run", "")) |>
  select(-Key) |>
  kable(caption = paste0("Comparison of matching approaches. This run used ",
                         approach_label, "."))
```

::: {.cell-output-display}


Table: Comparison of matching approaches. This run used continuous age matching.

|Approach        | Cases_matched| Controls| Cases_lost|Used                 |
|:---------------|-------------:|--------:|----------:|:--------------------|
|Continuous age  |          2016|     6048|          0|<-- used in this run |
|Age-group exact |          2016|     6048|          0|                     |


:::

```{.r .cell-code}
# Select the set named by matching_approach, and stamp the method onto the data
# so that every file derived from it carries its own provenance.
matched_data_final <- switch(matching_approach,
    continuous = matched_data,
    agegroup   = matched_data_agegroup
  ) |>
  mutate(MatchingApproach = matching_approach)

write_csv(matched_data_final, "MatchedData.csv")

#summary(m.out.all, standardize = TRUE)  # Balance statistics

tabyl(matched_data_final, Race.Ethnicity, CaCo_Incidence) |>
  adorn_percentages("col") %>%
  adorn_pct_formatting(digits = 0) %>%
  adorn_ns(position = "front") %>%
  adorn_title("combined") |> kable(caption="Counts by race/ethnicity after matching")
```

::: {.cell-output-display}


Table: Counts by race/ethnicity after matching

|Race.Ethnicity/CaCo_Incidence |0           |1           |
|:-----------------------------|:-----------|:-----------|
|Asian                         |72  (1%)    |24  (1%)    |
|Black                         |513  (8%)   |171  (8%)   |
|Hispanic or Latino            |48  (1%)    |16  (1%)    |
|Other                         |147  (2%)   |49  (2%)    |
|White                         |5,268 (87%) |1,756 (87%) |


:::

```{.r .cell-code}
tabyl(matched_data_final, GenderCode, CaCo_Incidence) |>
  adorn_percentages("col") %>%
  adorn_pct_formatting(digits = 0) %>%
  adorn_ns(position = "front") %>%
  adorn_title("combined") |> kable(caption="Counts by gender after matching")
```

::: {.cell-output-display}


Table: Counts by gender after matching

|GenderCode/CaCo_Incidence |0           |1           |
|:-------------------------|:-----------|:-----------|
|F                         |2,712 (45%) |904 (45%)   |
|M                         |3,336 (55%) |1,112 (55%) |


:::

```{.r .cell-code}
matched_data_final |>
  group_by(CaCo_Incidence) |>
  summarise(Mean = mean(AgeInYears, na.rm=T),
            SD   = sd(AgeInYears, na.rm=T),
            n    = n()) -> age.summary

age.summary |>
  kable(caption="Mean age after matching")
```

::: {.cell-output-display}


Table: Mean age after matching

| CaCo_Incidence|     Mean|       SD|    n|
|--------------:|--------:|--------:|----:|
|              0| 58.39071| 15.81106| 6048|
|              1| 58.29960| 16.05584| 2016|


:::
:::


**This run used continuous age matching** (`matching_approach = "continuous"`). The matched data written to `MatchedData.csv` carries this in its `MatchingApproach` column.

## PRISMA Flow


::: {.cell}

```{.r .cell-code}
# Derive final counts from whichever approach was selected
n_cases_final    <- sum(matched_data_final$CaCo_Incidence == 1)
n_controls_final <- sum(matched_data_final$CaCo_Incidence == 0)
n_unmatched_final <- n_cases_eligible - n_cases_final
# approach_label is set from matching_approach in the matching chunk above

tibble(
  Step = c(
    "Identified (genotyped, in case-control file)",
    "Excluded: missing or implausible BMI",
    "Excluded: other missing matching covariates",
    "Eligible for matching",
    "Not selected by matching",
    "In final analytic sample"
  ),
  Cases = c(
    n_cases_initial,
    n_cases_no_bmi,
    n_cases_excluded - n_cases_no_bmi,
    n_cases_eligible,
    n_cases_eligible - n_cases_final,
    n_cases_final
  ),
  Controls = c(
    n_controls_initial,
    n_controls_no_bmi,
    n_controls_excluded - n_controls_no_bmi,
    n_controls_eligible,
    n_controls_eligible - n_controls_final,
    n_controls_final
  )
) |> kable(caption = "PRISMA flow by arm, for the CONSORT diagram (Figure 1)")
```

::: {.cell-output-display}


Table: PRISMA flow by arm, for the CONSORT diagram (Figure 1)

|Step                                         | Cases| Controls|
|:--------------------------------------------|-----:|--------:|
|Identified (genotyped, in case-control file) |  2291|    76883|
|Excluded: missing or implausible BMI         |   275|       23|
|Excluded: other missing matching covariates  |     0|        0|
|Eligible for matching                        |  2016|    76860|
|Not selected by matching                     |     0|    70812|
|In final analytic sample                     |  2016|     6048|


:::
:::


For the PRISMA diagram, case arm: of 2291 cases identified, 275 were excluded due to missing or implausible BMI, leaving 2016 eligible for matching. Of these, 0 could not be matched due to insufficient controls within their demographic stratum (continuous age matching, exact matching on sex and race/ethnicity).

Control arm: of 76883 genotyped controls, 23 were excluded for missing or implausible matching covariates (23 for BMI), leaving 76860 in the matching pool. Of these, 6048 were selected as matched controls and 70812 were not selected.

The final analytic sample comprised 2016 cases and 6048 matched controls.

### Love Plot


::: {.cell}

```{.r .cell-code}
library(cobalt)
library(ggplot2)

love.plot(m.out.all, stats="mean.diffs",
          threshold=0.1,
          abs=TRUE,
          stars="none") +
  theme_classic(base_size=16) +
    labs(title = "Love Plot: continuous age matching",
         x = "Standardized Mean Difference",
         color = "Stage") +
    scale_color_grey() +
    theme(legend.position = c(0.45,0.25))
```

::: {.cell-output-display}
![](figures/love-plots-1.png){width=2100}
:::

```{.r .cell-code}
love.plot(m.out.agegroup, stats="mean.diffs",
          threshold=0.1,
          abs=TRUE,
          stars="none") +
  theme_classic(base_size=16) +
    labs(title = "Love Plot: age-group exact matching",
         x = "Standardized Mean Difference",
         color = "Stage") +
    scale_color_grey() +
    theme(legend.position = c(0.45,0.25))
```

::: {.cell-output-display}
![](figures/love-plots-2.png){width=2100}
:::

```{.r .cell-code}
write_csv(matched_data_final, 'Case_Control_Pneumonia_Incidence_Matched.csv')
```
:::


## Matching Notes for Manuscript


::: {.cell}

```{.r .cell-code}
library(epitools)
tabyl(data, GenderCode,CaCo_Incidence)|>
  adorn_title("combined") -> gender.differences

gender.or <- fisher.test(gender.differences)
gender.chisq <- chisq.test(gender.differences)

tabyl(data, Race.Ethnicity,CaCo_Incidence)|>
  adorn_title("combined") -> re.differences

race.omni <- chisq.test(re.differences)
race.glm <- glm(CaCo_Incidence ~ RE, 
             data = data |> mutate(RE = relevel(factor(Race.Ethnicity), ref = "White"),), family = binomial)
```
:::


- Males were more likely to be cases (OR = 1.3826755 95% CI 1.2710737, 1.5043115; p=2.33e-14. 
- There were also differences by race (omnibus chi-squared test p=1.66e-13) details in the tables below


::: {.cell}

```{.r .cell-code}
library(broom)
tidy(race.glm, exponentiate = T) |> kable(caption="Logistic regression for race prior to matching")
```

::: {.cell-output-display}


Table: Logistic regression for race prior to matching

|term                 |  estimate| std.error|   statistic|   p.value|
|:--------------------|---------:|---------:|-----------:|---------:|
|(Intercept)          | 0.0308168| 0.0227367| -153.042875| 0.0000000|
|REAsian              | 0.3830303| 0.1792643|   -5.353219| 0.0000001|
|REBlack              | 1.2094267| 0.0763957|    2.488970| 0.0128114|
|REHispanic or Latino | 0.4395597| 0.2452290|   -3.351895| 0.0008026|
|REOther              | 0.5771282| 0.1404295|   -3.914354| 0.0000906|


:::

```{.r .cell-code}
exp(cbind(OR = coef(race.glm), confint(race.glm))) |> kable(caption="Confidence intercals for race effects")
```

::: {.cell-output-display}


Table: Confidence intercals for race effects

|                     |        OR|     2.5 %|    97.5 %|
|:--------------------|---------:|---------:|---------:|
|(Intercept)          | 0.0308168| 0.0294644| 0.0322112|
|REAsian              | 0.3830303| 0.2640330| 0.5343905|
|REBlack              | 1.2094267| 1.0381843| 1.4008811|
|REHispanic or Latino | 0.4395597| 0.2611353| 0.6870192|
|REOther              | 0.5771282| 0.4329855| 0.7516596|


:::
:::


- Age also differed with cases but did not reach significance 5.23e-02
- Matching was 


::: {.cell}

```{.r .cell-code}
summary_stats <- summary(m.out.all) 

# Combine 'All' (Before) and 'Matched' (After) SMDs
comparison_table <- data.frame(
  Variable = rownames(summary_stats$sum.all),
  SMD_Before = summary_stats$sum.all[, "Std. Mean Diff."],
  SMD_After  = summary_stats$sum.matched[, "Std. Mean Diff."],
  Var_Ratio_After = summary_stats$sum.matched[, "Var. Ratio"]
)

kable(comparison_table)
```

::: {.cell-output-display}


|                                 |Variable                         | SMD_Before|  SMD_After| Var_Ratio_After|
|:--------------------------------|:--------------------------------|----------:|----------:|---------------:|
|BMI                              |BMI                              | -0.0692993|  0.0001338|        1.013193|
|AgeInYears                       |AgeInYears                       |  0.1038542| -0.0056742|        1.031203|
|GenderCodeF                      |GenderCodeF                      | -0.1939311|  0.0000000|              NA|
|GenderCodeM                      |GenderCodeM                      |  0.1939311|  0.0000000|              NA|
|Race.EthnicityAsian              |Race.EthnicityAsian              | -0.2152099|  0.0000000|              NA|
|Race.EthnicityBlack              |Race.EthnicityBlack              |  0.0601639|  0.0000000|              NA|
|Race.EthnicityHispanic or Latino |Race.EthnicityHispanic or Latino | -0.0942814|  0.0000000|              NA|
|Race.EthnicityOther              |Race.EthnicityOther              | -0.0939390|  0.0000000|              NA|
|Race.EthnicityWhite              |Race.EthnicityWhite              |  0.0877497|  0.0000000|              NA|


:::
:::


## Session Information


::: {.cell}

```{.r .cell-code}
sessionInfo()
```

::: {.cell-output .cell-output-stdout}

```
R version 4.6.0 (2026-04-24)
Platform: x86_64-pc-linux-gnu
Running under: Red Hat Enterprise Linux 8.10 (Ootpa)

Matrix products: default
BLAS/LAPACK: FlexiBLAS NETLIB;  LAPACK version 3.12.1

locale:
 [1] LC_CTYPE=en_US.UTF-8       LC_NUMERIC=C              
 [3] LC_TIME=en_US.UTF-8        LC_COLLATE=en_US.UTF-8    
 [5] LC_MONETARY=en_US.UTF-8    LC_MESSAGES=en_US.UTF-8   
 [7] LC_PAPER=en_US.UTF-8       LC_NAME=C                 
 [9] LC_ADDRESS=C               LC_TELEPHONE=C            
[11] LC_MEASUREMENT=en_US.UTF-8 LC_IDENTIFICATION=C       

time zone: America/Detroit
tzcode source: system (glibc)

attached base packages:
[1] stats     graphics  grDevices utils     datasets  methods   base     

other attached packages:
 [1] broom_1.0.13      epitools_0.5-10.1 cobalt_5.1.0      MatchIt_4.7.2    
 [5] janitor_2.2.1     knitr_1.51        lubridate_1.9.5   forcats_1.0.1    
 [9] stringr_1.6.0     dplyr_1.2.1       purrr_1.2.2       readr_2.2.0      
[13] tidyr_1.3.2       tibble_3.3.1      ggplot2_4.0.3     tidyverse_2.0.0  

loaded via a namespace (and not attached):
 [1] generics_0.1.4     stringi_1.8.7      hms_1.1.4          digest_0.6.39     
 [5] magrittr_2.0.5     evaluate_1.0.5     grid_4.6.0         timechange_0.4.0  
 [9] RColorBrewer_1.1-3 fastmap_1.2.0      jsonlite_2.0.0     backports_1.5.1   
[13] scales_1.4.0       cli_3.6.6          chk_0.10.0         rlang_1.3.0       
[17] crayon_1.5.3       bit64_4.8.2        withr_3.0.3        yaml_2.3.12       
[21] otel_0.2.0         tools_4.6.0        parallel_4.6.0     tzdb_0.5.0        
[25] vctrs_0.7.3        R6_2.6.1           lifecycle_1.0.5    snakecase_0.11.1  
[29] htmlwidgets_1.6.4  bit_4.6.0          arg_0.2.1          vroom_1.7.1       
[33] pkgconfig_2.0.3    pillar_1.11.1      gtable_0.3.6       glue_1.8.1        
[37] Rcpp_1.1.2         xfun_0.63          tidyselect_1.2.1   rstudioapi_0.19.0 
[41] farver_2.1.2       htmltools_0.5.9    labeling_0.4.3     rmarkdown_2.31    
[45] compiler_4.6.0     S7_0.2.2          
```


:::
:::

