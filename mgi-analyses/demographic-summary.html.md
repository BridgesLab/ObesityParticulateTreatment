---
title: "Participant Demographics"
author: "Dave Bridges"
date: "2026-002-08"
editor: source
format: 
  html:
    toc: true
    toc-location: right
    keep-md: true
    code-fold: true
    code-summary: "Show the code"
    fig-path: "figures/"
  gfm:
    html-math-method: webtex
theme: journal
execute:
  echo: true
  warning: false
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


This script analyses various demographic characteristics from patients from the three pools, controls, matched controls, and cases.  This script can be found in /nfs/turbo/precision-health/DataDirect/HUM00229632 - Genome-wide associations of bacteria/2026-02-08 and was most recently updated on Wed Dec 23 15:15:33 2026.


::: {.cell}

```{.r .cell-code}
case.datafile <- 'cases/DatasetComplete.csv'
control.datafile <- 'controls/DatasetComplete.csv'
matched.datafile <- 'MatchedData.csv'
eligible.datafile <- 'EligibleForMatching.csv'   # written by propensity_matching.qmd

# BMI validity bounds.  These must match bmi.min / bmi.max in
# propensity_matching.qmd; a looser rule here would put patients in Table 1 who
# could never have entered the matching pool.
bmi.min <- 10
bmi.max <- 100

demographics <- c("DeID_PatientID","AgeInYears","BMI","RaceName","EthnicityName","GenderCode","Group")
comorbidities <- c("Diabetes","COPD","Hypertension","CardiacArrhythmias","LiverDisease","MetastaticCancer","Dysphagia","HeartFailure","CKD")
cols.needed <- c(demographics,comorbidities)

case.data <- read_csv(case.datafile) |>
  arrange(DeID_AdmitDate) |> #filter for first case only
  distinct(DeID_PatientID, .keep_all=T) %>%
  mutate(Group="Cases") %>%
  mutate(IndexDate = as.Date(AdmitDate)) %>% #index pneumonia admission, kept for the Charlson window
  select(-all_of(comorbidities), -any_of(c("Obesity","ObesityFirst"))) %>% #remove all non-prior columns
  rename_with(~str_remove(., "^Prior"), starts_with("Prior")) %>% #rename all prior columns
  select(all_of(cols.needed), IndexDate)

# One index date per case; controls have none and get NA on the join below.
index.dates <- case.data %>% select(DeID_PatientID, IndexDate)


# The Controls column reports the matching pool, not every genotyped control:
# a control with no usable BMI had nothing to match on and could never have
# been selected.  The eligible IDs come from propensity_matching.qmd rather
# than from re-deriving the BMI rule here, so the two cannot drift apart.
if (!file.exists(eligible.datafile)) {
  stop("EligibleForMatching.csv not found - render propensity_matching.qmd first.")
}

eligible.control.ids <- read_csv(eligible.datafile, show_col_types = FALSE) %>%
  filter(CaCo_Incidence == 0) %>%
  pull(DeID_PatientID)

control.data <- read_csv(control.datafile)  %>%
  mutate(Group="Controls")%>%
  rename("AgeInYears"="LastAgeInYears",
         "BMI"="LastBMI") %>%
  select(all_of(cols.needed)) %>%
  mutate(IndexDate = as.Date(NA)) %>%   # controls have no index event
  filter(DeID_PatientID %in% eligible.control.ids)

#pull matched controls
matched.data <- read_csv(matched.datafile)

matched.case.ids <-
  matched.data %>%
  filter(CaCo_Incidence==1) %>%
  pull(DeID_PatientID)

matched.control.data.set.1 <-
  matched.data %>%
  filter(CaCo_Incidence==0)

matched.control.data <-
  control.data %>%
  filter(DeID_PatientID %in% matched.control.data.set.1$DeID_PatientID) %>%
  mutate(Group="Matched Controls")

# Restrict cases to only those successfully matched
case.data <- case.data %>%
  filter(DeID_PatientID %in% matched.case.ids)

genotype.datafile <- 'Q223R.txt'
genotype.data <- read_tsv(genotype.datafile)

# ---------------------------------------------------------------------------
# Charlson comorbidity score.
# The cleaning scripts only pull three Charlson *components* through to
# DatasetComplete.csv, not the total score, so the raw comprehensive files are
# read here.  Both are encounter-level, one row per encounter, with -99 as the
# missing-value sentinel.  Same ingestion pattern as curb65-genotype.qmd.
# ---------------------------------------------------------------------------
library(lubridate)

charlson.case.datafile     <- 'cases/ComorbiditiesCharlsonComprehensive.csv'
charlson.control.datafile  <- 'controls/ComorbiditiesCharlsonComprehensive.csv'
encounter.case.datafile    <- 'cases/EncounterAll.csv'
encounter.control.datafile <- 'controls/EncounterAll.csv'

# Which encounter supplies a patient's score, within the window defined below.
# "last" = the most recent qualifying encounter.
#
# The window differs by arm, mirroring how every other variable is defined:
#   Cases    - encounters strictly BEFORE the index pneumonia admission, the
#              same rule as PriorDiabetes / PriorObesity et al. in
#              cases/combined_data.Rmd.  This keeps comorbidity recorded
#              during or after the pneumonia admission out of the score.
#   Controls - all encounters, so the score is the most recent one, matching
#              LastBMI and LastAgeInYears.
#
# The encounter files are joined in purely to supply dates; without them
# "last" would mean last row in file order, not most recent.
charlson.reduction <- "last"

# helper: pull a column by name, ignoring case and punctuation
pick_col <- function(df, target) {
  norm <- function(x) tolower(gsub("[^a-z0-9]", "", tolower(x)))
  hit <- names(df)[norm(names(df)) == norm(target)]
  if (length(hit) == 0) stop(paste0("Could not find a column matching '", target, "'"))
  hit[1]
}

read_charlson <- function(charlson.file, encounter.file) {
  # Encounter dates are m/d/Y H:M.  As of the 2026-02-08 pull every row in both
  # EncounterAll.csv files carries a time component, so mdy_hm() alone suffices;
  # the bare-date fallback is defensive, in case a later pull does not.  What
  # the !is.na() filter below does discard is rows with no admit date at all -
  # 1,456,598 of them on the control side - which cannot be ordered in time.
  enc <- read_csv(encounter.file, show_col_types = FALSE) %>%
    mutate(EncounterDate = suppressWarnings(
             coalesce(mdy_hm(DeID_AdmitDate),
                      as.POSIXct(mdy(DeID_AdmitDate), tz = "UTC")))) %>%
    select(DeID_PatientID, DeID_EncounterID, EncounterDate)

  # Report what could not be parsed at all, so this never fails silently again.
  message(sprintf("%s: %s of %s encounter dates parsed, %s unparseable",
                  encounter.file,
                  format(sum(!is.na(enc$EncounterDate)), big.mark = ","),
                  format(nrow(enc), big.mark = ","),
                  format(sum(is.na(enc$EncounterDate)), big.mark = ",")))

  raw <- read_csv(charlson.file, na = "-99", show_col_types = FALSE)

  raw %>%
    rename(CharlsonTotalScore = all_of(pick_col(raw, "Total Score"))) %>%
    select(DeID_PatientID, DeID_EncounterID, CharlsonTotalScore) %>%
    mutate(CharlsonTotalScore = suppressWarnings(as.numeric(CharlsonTotalScore))) %>%
    filter(!is.na(DeID_PatientID), !is.na(CharlsonTotalScore)) %>%
    left_join(enc, by = c("DeID_PatientID", "DeID_EncounterID")) %>%
    filter(!is.na(EncounterDate))   # an undated encounter cannot be ordered
}

charlson.encounters <-
  bind_rows(read_charlson(charlson.case.datafile,    encounter.case.datafile),
            read_charlson(charlson.control.datafile, encounter.control.datafile))

charlson.patient <-
  charlson.encounters %>%
  left_join(index.dates, by = "DeID_PatientID") %>%
  # Cases: keep encounters up to and including the index admission day.
  #
  # Excluding the admission day left 1,528 of 2,685 cases (1,082 of the 2,016
  # matched) with no score at all, because the index admission is itself the
  # first encounter in most cases' records.  Every one of those 1,528 has a
  # score on the admission day exactly, so no wider post-index window recovers
  # anyone extra - day zero is the whole of it.  Charlson's components are
  # chronic conditions, which are not acquired during an admission; a score
  # coded that day is pre-existing history being written down.  This is
  # therefore a looser boundary than the Prior* variables use, deliberately.
  #
  # Controls have IndexDate NA and keep everything.
  filter(is.na(IndexDate) | as.Date(EncounterDate) <= IndexDate) %>%
  arrange(DeID_PatientID, EncounterDate) %>%
  group_by(DeID_PatientID) %>%
  summarise(CharlsonTotalScore = switch(charlson.reduction,
                                        last  = last(CharlsonTotalScore),
                                        first = first(CharlsonTotalScore),
                                        max   = max(CharlsonTotalScore, na.rm = TRUE),
                                        min   = min(CharlsonTotalScore, na.rm = TRUE),
                                        mean  = mean(CharlsonTotalScore, na.rm = TRUE)),
            CharlsonScoreDate     = last(EncounterDate),
            n.charlson.encounters = n(),
            .groups = "drop")


# combine into one large column
combined.data <-
  bind_rows(control.data,matched.control.data,case.data) %>%
  filter(DeID_PatientID %in% genotype.data$DeID_PatientID) %>% #filter for only patients with genotype data
  # left join: a patient with no Charlson encounter keeps their row and gets NA,
  # rather than being dropped from the whole table
  left_join(charlson.patient, by = "DeID_PatientID") %>%
  mutate(RaceEthnicity = case_when(RaceName=="African American" ~ "Black",
                                    RaceName=="Caucasian"~"White",
                                    RaceName=="Asian"~"Asian",
                                    EthnicityName=="Hispanic or Latino"~"Hispanic or Latino",
                                    is.na(RaceName)~"Other",
                                    is.na(EthnicityName)~"Other",
                                    .default="Other"))  %>%
  mutate(BMI = case_when(BMI >= bmi.max ~ NA,
                         BMI <= bmi.min ~ NA,
                         .default = BMI)) %>% #same bounds as the matching script
  mutate(Obesity = factor(if_else(BMI >= 30, "Obese", "Not Obese"), levels = c("Not Obese", "Obese"))) %>% # redefine from BMI (WHO threshold)
  mutate(AgeGroup = factor(case_when(
    AgeInYears <  40 ~ "0-40",
    AgeInYears <  50 ~ "40-50",
    AgeInYears <  60 ~ "50-60",
    AgeInYears <  70 ~ "60-70",
    TRUE             ~ "70+"),
    levels = c("0-40","40-50","50-60","60-70","70+")))
```
:::


The final dataset included:

- 2016 cases
- 76860 controls
- 6048 matched controls`


## Charlson Score Checks

The Charlson window is defined differently in the two arms, so two things are
worth confirming before the score is used as an adjustment covariate.


::: {.cell}

```{.r .cell-code}
# 1. Who has no usable score?  For a case this means no encounter at all before
#    the index admission, so the case drops out of the Charlson row entirely.
charlson.missing <-
  combined.data %>%
  group_by(Group) %>%
  summarise(N             = n(),
            With.Score    = sum(!is.na(CharlsonTotalScore)),
            Missing.Score = sum(is.na(CharlsonTotalScore)),
            Pct.Missing   = round(100 * sum(is.na(CharlsonTotalScore)) / n(), 1),
            .groups = "drop")

charlson.missing %>%
  kable(caption = "Patients with no Charlson score within their window. Expected to be zero in both arms now that the index admission day is included; a non-zero case count means something upstream changed.")
```

::: {.cell-output-display}


Table: Patients with no Charlson score within their window. Expected to be zero in both arms now that the index admission day is included; a non-zero case count means something upstream changed.

|Group            |     N| With.Score| Missing.Score| Pct.Missing|
|:----------------|-----:|----------:|-------------:|-----------:|
|Cases            |  2016|       2016|             0|           0|
|Controls         | 76860|      76860|             0|           0|
|Matched Controls |  6048|       6048|             0|           0|


:::

```{.r .cell-code}
# 2. When was the reported score recorded?  The windows are not symmetric in
#    time: a control's score may come from any date, while a case's is capped
#    at the day before the index admission.  Charlson accrues with age and
#    calendar time, so a large gap between the groups' median score dates would
#    depress case scores independently of true comorbidity.
charlson.timing <-
  combined.data %>%
  filter(!is.na(CharlsonScoreDate)) %>%
  group_by(Group) %>%
  summarise(N                 = n(),
            Earliest          = min(as.Date(CharlsonScoreDate)),
            Median.Date       = median(as.Date(CharlsonScoreDate)),
            Latest            = max(as.Date(CharlsonScoreDate)),
            Median.Encounters = median(n.charlson.encounters),
            .groups = "drop")

charlson.timing %>%
  kable(caption = "Date of the encounter supplying each Charlson score, by group")
```

::: {.cell-output-display}


Table: Date of the encounter supplying each Charlson score, by group

|Group            |     N|Earliest   |Median.Date |Latest     | Median.Encounters|
|:----------------|-----:|:----------|:-----------|:----------|-----------------:|
|Cases            |  2016|2000-01-24 |2018-02-18  |2024-10-25 |                 6|
|Controls         | 76860|2012-08-03 |2025-01-09  |2109-08-15 |               187|
|Matched Controls |  6048|2012-08-16 |2024-12-09  |2029-11-29 |               184|


:::

```{.r .cell-code}
# 3. Cases only: did the score come from the index admission itself, or from an
#    earlier encounter?  Now that the admission day is included, a lag table is
#    uninformative - almost every lag is zero.  The split is what matters, and
#    it is the figure to quote in the methods.
charlson.source <-
  combined.data %>%
  filter(Group == "Cases", !is.na(CharlsonScoreDate), !is.na(IndexDate)) %>%
  mutate(Lag.Days = as.numeric(IndexDate - as.Date(CharlsonScoreDate)),
         Source   = if_else(Lag.Days == 0,
                            "At index admission",
                            "Before index admission")) %>%
  group_by(Source) %>%
  summarise(N               = n(),
            Median.Lag.Days = median(Lag.Days),
            Max.Lag.Days    = max(Lag.Days),
            .groups = "drop") %>%
  mutate(Pct = round(100 * N / sum(N), 1))

charlson.source %>%
  kable(caption = "Whether each case's Charlson score came from the index admission or an earlier encounter")
```

::: {.cell-output-display}


Table: Whether each case's Charlson score came from the index admission or an earlier encounter

|Source             |    N| Median.Lag.Days| Max.Lag.Days| Pct|
|:------------------|----:|---------------:|------------:|---:|
|At index admission | 2016|               0|            0| 100|


:::

```{.r .cell-code}
# sum() guards an empty group: pull() on no rows gives integer(0), which would
# make the inline references below render as nothing at all.
n.at.index     <- charlson.source %>% filter(Source == "At index admission")     %>% pull(N) %>% sum()
n.before.index <- charlson.source %>% filter(Source == "Before index admission") %>% pull(N) %>% sum()
```
:::


Cases missing a score: 0 of 2016; matched controls: 0 of 6048. Of the cases with a score, 2016 took it from the index admission itself and 0 from an earlier encounter.

## Demographics Table


::: {.cell}

```{.r .cell-code}
library(tidyverse)
library(flextable)

# Get group sizes
group_sizes <- combined.data %>%
  count(Group) %>%
  deframe()

# Subset for p-values (Matched Controls vs Cases only)
df_matched_vs_cases <- combined.data %>%
  filter(Group %in% c("Matched Controls", "Cases"))

# Obesity is derived from BMI and handled as categorical; exclude from binary comorbidities
binary_comorbidities <- setdiff(comorbidities, "Obesity")

# Handle Inf values - convert to 0 for counting
df_clean <- combined.data %>%
  mutate(across(all_of(binary_comorbidities) & where(is.numeric), ~if_else(is.infinite(.), 0, .)))

df_matched_vs_cases_clean <- df_matched_vs_cases %>%
  mutate(across(all_of(binary_comorbidities) & where(is.numeric), ~if_else(is.infinite(.), 0, .)))

# Formatting helpers for the printed table.
#
# sprintf("%.3f", p) renders anything below 0.0005 as "0.000", which reads as
# p = 0 and is not publishable.  Report a threshold instead.
fmt_pval <- function(p) {
  if_else(p < 0.001, "<0.001", sprintf("%.3f", p))
}

# Anything written as "<0.001" is no longer numeric, so the significance
# highlighting below parses the threshold back off before comparing.
pval_numeric <- function(x) suppressWarnings(as.numeric(sub("^<", "", x)))

# Publication labels for the row names.  The analysis carries the raw variable
# names throughout; only the printed table is relabelled, so nothing upstream
# changes.  Add a line here rather than editing table1.docx by hand.
variable_labels <- c(
  CharlsonTotalScore = "Charlson Total Score"
)

# 1. CONTINUOUS VARIABLES (AgeInYears, BMI)
continuous_vars <- c("AgeInYears", "BMI", "CharlsonTotalScore")

continuous_table <- map_dfr(continuous_vars, function(var) {
  # Summary for all groups
  summary_stats <- df_clean %>%
    group_by(Group) %>%
    summarise(
      mean_val = mean(!!sym(var), na.rm = TRUE),
      sd_val = sd(!!sym(var), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Value = sprintf("%.1f (%.1f)", mean_val, sd_val)) %>%
    select(Group, Value) %>%
    pivot_wider(names_from = Group, values_from = Value)
  
  # P-value (Matched Controls vs Cases only)
  pval <- wilcox.test(
    df_matched_vs_cases_clean[[var]][df_matched_vs_cases_clean$Group == "Matched Controls"],
    df_matched_vs_cases_clean[[var]][df_matched_vs_cases_clean$Group == "Cases"]
  )$p.value
  
  summary_stats %>%
    mutate(
      Variable = var,
      pval = fmt_pval(pval),
      .before = 1
    )
})

# 2. CATEGORICAL VARIABLES (RaceEthnicity and GenderCode)
categorical_vars <- c("AgeGroup", "RaceEthnicity", "GenderCode", "Obesity")

categorical_table <- map_dfr(categorical_vars, function(var) {
  # Summary for all groups
  summary_stats <- df_clean %>%
    count(Group, !!sym(var)) %>%
    left_join(
      df_clean %>% count(Group, name = "total"),
      by = "Group"
    ) %>%
    mutate(
      pct = round(100 * n / total, 1),
      Value = sprintf("%d (%.1f%%)", n, pct)
    ) %>%
    select(Group, !!sym(var), Value) %>%
    pivot_wider(names_from = Group, values_from = Value) %>%
    rename(Variable = !!sym(var))
  
  # P-value (Matched Controls vs Cases only)
  pval <- tryCatch({
    chisq.test(table(df_matched_vs_cases_clean$Group, df_matched_vs_cases_clean[[var]]))$p.value
  }, error = function(e) {
    fisher.test(table(df_matched_vs_cases_clean$Group, df_matched_vs_cases_clean[[var]]))$p.value
  })
  
  summary_stats %>%
    mutate(pval = fmt_pval(pval))
})

# 3. COMBINE TABLES
# The individual comorbidity rows that used to sit below Obesity were dropped:
# they were candidate matching covariates, superseded by the Charlson total
# score, which is what the later models adjust for.
final_table <- bind_rows(
  continuous_table,
  categorical_table
) %>%
  select(Variable, Controls, `Matched Controls`, Cases, pval) %>%
  mutate(Variable = coalesce(unname(variable_labels[Variable]), Variable))

# Print with all rows
library(knitr)
kable(final_table)
```

::: {.cell-output-display}


|Variable             |Controls      |Matched Controls |Cases        |pval   |
|:--------------------|:-------------|:----------------|:------------|:------|
|AgeInYears           |56.6 (17.5)   |58.4 (15.8)      |58.3 (16.1)  |0.980  |
|BMI                  |29.7 (7.1)    |29.1 (8.0)       |29.1 (8.0)   |0.986  |
|Charlson Total Score |3.3 (3.6)     |3.5 (3.6)        |6.1 (4.3)    |<0.001 |
|0-40                 |15599 (20.3%) |861 (14.2%)      |285 (14.1%)  |0.999  |
|40-50                |10507 (13.7%) |673 (11.1%)      |227 (11.3%)  |0.999  |
|50-60                |13386 (17.4%) |1281 (21.2%)     |430 (21.3%)  |0.999  |
|60-70                |16585 (21.6%) |1704 (28.2%)     |563 (27.9%)  |0.999  |
|70+                  |20783 (27.0%) |1529 (25.3%)     |511 (25.3%)  |0.999  |
|Asian                |2709 (3.5%)   |72 (1.2%)        |24 (1.2%)    |1.000  |
|Black                |5231 (6.8%)   |513 (8.5%)       |171 (8.5%)   |1.000  |
|Hispanic or Latino   |1253 (1.6%)   |48 (0.8%)        |16 (0.8%)    |1.000  |
|Other                |2980 (3.9%)   |147 (2.4%)       |49 (2.4%)    |1.000  |
|White                |64687 (84.2%) |5268 (87.1%)     |1756 (87.1%) |1.000  |
|F                    |41878 (54.5%) |2712 (44.8%)     |904 (44.8%)  |1.000  |
|M                    |34982 (45.5%) |3336 (55.2%)     |1112 (55.2%) |1.000  |
|Not Obese            |45435 (59.1%) |3726 (61.6%)     |1241 (61.6%) |0.989  |
|Obese                |31425 (40.9%) |2322 (38.4%)     |775 (38.4%)  |0.989  |


:::

```{.r .cell-code}
# Export to CSV
write_csv(final_table, "table1.csv")

# Legend shared by the HTML and Word versions of the table
table1_legend <- paste(
  "Continuous variables are mean (SD); categorical variables are n (%).",
  "The Controls column is the matching pool: genotyped controls with a usable",
  "BMI, age, sex and race/ethnicity, i.e. those who could have been selected.",
  "Charlson Total Score is the score at the most recent qualifying encounter: for cases, the",
  "index pneumonia admission or the most recent encounter before it; for controls, the last",
  "encounter recorded.  Charlson components are chronic conditions, so a score coded at the",
  "index admission reflects pre-existing comorbidity rather than the acute episode.",
  "P-values compare Matched Controls with Cases, by Mann-Whitney test for continuous",
  "variables and chi-squared test for categorical variables."
)

# Pretty version with gt (HTML)
library(gt)

final_table %>%
  gt() %>%
  tab_header(
    title = "Table 1. Baseline Characteristics",
    subtitle = sprintf("Controls N=%s | Matched Controls N=%s | Cases N=%s",
                      format(group_sizes["Controls"], big.mark = ","),
                      format(group_sizes["Matched Controls"], big.mark = ","),
                      format(group_sizes["Cases"], big.mark = ","))
  ) %>%
  tab_source_note(table1_legend) %>%
  cols_label(
    Variable = "Characteristic",
    Controls = "Controls",
    `Matched Controls` = "Matched Controls",
    Cases = "Cases",
    pval = "P-value"
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = pval,
      rows = which(pval_numeric(pval) < 0.05)
    )
  ) %>%
  gtsave("table1.html")

# Export to Word using flextable
library(flextable)

ft <- final_table %>%
  flextable() %>%
  set_header_labels(
    Variable = "Characteristic",
    Controls = "Controls",
    `Matched Controls` = "Matched Controls",
    Cases = "Cases",
    pval = "P-value"
  ) %>%
  add_header_lines(
    values = c(
      "Table 1. Baseline Characteristics",
      sprintf("Controls N=%s | Matched Controls N=%s | Cases N=%s",
              format(group_sizes["Controls"], big.mark = ","),
              format(group_sizes["Matched Controls"], big.mark = ","),
              format(group_sizes["Cases"], big.mark = ","))
    )
  ) %>%
  add_footer_lines(values = table1_legend) %>%
  bold(i = ~ coalesce(pval_numeric(pval) < 0.05, FALSE), j = "pval") %>%
  theme_booktabs() %>%
  autofit()

# Save to Word
save_as_docx(ft, path = "table1.docx")
```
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
 [1] gt_1.4.0         flextable_0.10.5 knitr_1.51       lubridate_1.9.5 
 [5] forcats_1.0.1    stringr_1.6.0    dplyr_1.2.1      purrr_1.2.2     
 [9] readr_2.2.0      tidyr_1.3.2      tibble_3.3.1     ggplot2_4.0.3   
[13] tidyverse_2.0.0 

loaded via a namespace (and not attached):
 [1] sass_0.4.10             generics_0.1.4          fontLiberation_0.1.0   
 [4] xml2_1.6.0              stringi_1.8.7           hms_1.1.4              
 [7] digest_0.6.39           magrittr_2.0.5          evaluate_1.0.5         
[10] grid_4.6.0              timechange_0.4.0        RColorBrewer_1.1-3     
[13] fastmap_1.2.0           jsonlite_2.0.0          zip_3.0.1              
[16] scales_1.4.0            fontBitstreamVera_0.1.1 textshaping_1.0.5      
[19] cli_3.6.6               rlang_1.3.0             fontquiver_0.2.1       
[22] crayon_1.5.3            bit64_4.8.2             withr_3.0.3            
[25] yaml_2.3.12             otel_0.2.0              gdtools_0.6.0          
[28] officer_0.7.9           tools_4.6.0             parallel_4.6.0         
[31] uuid_1.2-2              tzdb_0.5.0              vctrs_0.7.3            
[34] R6_2.6.1                lifecycle_1.0.5         fs_2.1.0               
[37] htmlwidgets_1.6.4       bit_4.6.0               vroom_1.7.1            
[40] ragg_1.5.2              pkgconfig_2.0.3         pillar_1.11.1          
[43] gtable_0.3.6            glue_1.8.1              data.table_1.18.4      
[46] Rcpp_1.1.2              systemfonts_1.3.2       xfun_0.63              
[49] tidyselect_1.2.1        rstudioapi_0.19.0       farver_2.1.2           
[52] htmltools_0.5.9         rmarkdown_2.31          compiler_4.6.0         
[55] S7_0.2.2                askpass_1.2.1           openssl_2.4.2          
```


:::
:::
