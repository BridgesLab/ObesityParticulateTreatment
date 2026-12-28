---
title: "Demographic Summary for Bacterial Pneumonia Comparing Cases to Controls"
author: "Dave Bridges"
date: "June 18, 2024"
output:
  html_document:
    highlight: tango
    keep_md: yes
    number_sections: yes
    toc: yes
---

## Purpose

This script combines the cleaned datasets of cases of bactrial pneumonia and controls with no types of pneumonia and compares demographic characteristics.  This script can be found in /nfs/turbo/precision-health/DataDirect/HUM00229632 - Genome-wide associations of bacteria/2026-02-08/controls and was most recently run on Wed Dec 23 15:13:15 2026.


``` r
library(knitr)
#figures made will go to directory called figures, will make them as both png and pdf files 
opts_chunk$set(fig.path='figures-case-control/',
               echo=TRUE, warning=FALSE, message=FALSE,dev=c('png','pdf'))
options(scipen = 2, digits = 3)

library(readr)
library(dplyr)
```

```
## 
## Attaching package: 'dplyr'
```

```
## The following objects are masked from 'package:stats':
## 
##     filter, lag
```

```
## The following objects are masked from 'package:base':
## 
##     intersect, setdiff, setequal, union
```

``` r
library(tidyr)
library(knitr)
library(lubridate)
```

```
## 
## Attaching package: 'lubridate'
```

```
## The following objects are masked from 'package:base':
## 
##     date, intersect, setdiff, union
```

``` r
library(stringr)

control.filename <- 'DatasetComplete.csv'
control.data <- read_csv(control.filename) %>%
  mutate(Class="Controls") |>
  rename(BMI = LastBMI)
```

```
## Rows: 96675 Columns: 48
```

```
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: ","
## chr   (8): DeID_PatientID, GenderCode, RaceName, EthnicityName, MajorityAnce...
## dbl  (26): affluence13_17_qrtl, disadvantage13_17_qrtl, ethnicimmigrant13_17...
## dttm (14): CharlsonScoreDate, CerebrovascularDiseaseFirst, DiabetesWithChron...
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```

``` r
case.filename <- '../cases/DatasetComplete.csv'
case.data <- read_csv(case.filename) %>%
  filter(Type=="Bacterial") %>%
  arrange(AdmitDate) %>%
  distinct(DeID_PatientID,.keep_all = T) %>%
  mutate(Class="Cases") %>%
  select(-ends_with('First')) %>%
  select(-COPD,-Obesity,-MetastaticCancer,-LiverDisease,-CardiacArrhythmias,-CKD,-HeartFailure,-Dysphagia,-Diabetes,-Hypertension) %>%
  rename_with(~str_remove(., "^Prior"), starts_with("Prior"))  #rename all prior columns back to just the disease name
```

```
## Rows: 7782 Columns: 81
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: ","
## chr  (19): DeID_PatientID, DeID_EncounterID, TermNameMapped, TermCodeSource,...
## dbl  (43): AgeInYears, EmergencyVisit, HeightCM, WeightKG, BMI, Duration, Da...
## dttm (17): DeID_AdmitDate, DeID_DischargeDate, CerebrovascularDiseaseFirst, ...
## date  (2): AdmitDate, DischargeDate
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```

``` r
combined.data.initial <-
  bind_rows(case.data,control.data) 

genotype.datafile <- '../Q223R.txt'
genotype.data <- read_tsv(genotype.datafile)
```

```
## Rows: 88971 Columns: 2
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: "\t"
## chr (1): DeID_PatientID
## dbl (1): Q223R
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```

``` r
combined.data <-
  combined.data.initial %>%
  filter(DeID_PatientID %in% genotype.data$DeID_PatientID) %>%
  # Used Age at time of case for cases, last age recorded for controls
  mutate(AgeInYears = case_when(Class=="Controls" ~ LastAgeInYears,
                                Class=="Cases" ~ AgeInYears))
```

Initially there were 99360 patients, but after filtering for those with *LEPR* Q223R genotype data there was 79174 patients, including 2291 cases and 76883 controls.`

## Bacterial Types


``` r
combined.data %>%
  filter(Class=="Cases") %>%
  group_by(SubType) %>%
  count() %>% 
  ungroup() %>%
  mutate(percent = n/sum(n)*100) %>%
  mutate(percent_not_na = if_else(
      SubType == "NA" | is.na(SubType),          # or just SubType == "NA" if it's literally the string "NA"
      NA_real_,                                  # or 0 or "" depending on what you want for the NA row
      n / sum(n[SubType != "NA" & !is.na(SubType)]) * 100
    )) %>%
  kable(caption="Cases by bacterial subtype")
```



Table: Cases by bacterial subtype

|SubType      |    n| percent| percent_not_na|
|:------------|----:|-------:|--------------:|
|Klebsiella   |  158|    6.90|          13.39|
|MRSA         |  104|    4.54|           8.81|
|Pneumococcal |  709|   30.95|          60.09|
|Pseudomonas  |  209|    9.12|          17.71|
|NA           | 1111|   48.49|             NA|

## Date Range


``` r
combined.data %>%
  filter(Class=="Cases") %>%
  summarize(Min.Date = min(DeID_AdmitDate),
            Max.Date = max(DeID_AdmitDate),
            Median.Date = median(DeID_AdmitDate,na.rm=T)) %>%
  pivot_longer(cols=everything()) %>%
  kable(caption="Cases by date range")
```



Table: Cases by date range

|name        |value               |
|:-----------|:-------------------|
|Min.Date    |1999-12-13 00:00:00 |
|Max.Date    |2025-02-25 13:40:00 |
|Median.Date |2018-01-12 11:45:00 |



# Case vs Control


``` r
quant.demo <- 
  combined.data %>%
  group_by(Class) %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(mean = ~mean(.,na.rm=T),
                             sd = ~sd(.,na.rm=T),
                             #shapiro.p = ~shapiro.test(.)$p.value,
                             n = ~length(!(is.na(.)))))) %>%
  pivot_longer(cols=contains("_"), #fix this
               names_sep="_",names_to=c("Variable","Statistic")) %>%
  pivot_wider(names_from=Statistic,values_from=value) %>%
  arrange(Variable)

kable(quant.demo, caption="Summary of quantitative values")
```



Table: Summary of quantitative values

|Class    |Variable   | mean|    sd|     n|
|:--------|:----------|----:|-----:|-----:|
|Cases    |AgeInYears | 57.3|  16.6|  2291|
|Controls |AgeInYears | 56.6|  17.5| 76883|
|Cases    |BMI        | 32.6| 149.7|  2291|
|Controls |BMI        | 30.4| 132.0| 76883|
|Cases    |MaxStay    | 10.1|  20.5|  2291|
|Controls |MaxStay    |  NaN|    NA| 76883|

``` r
# wilcoxon tests, not normally distributed

# quant.t.tests <-
#    combined.data %>%
#   mutate(Class=as.factor(Class)) %>%
#   summarize(across(.cols=c('AgeInYears','BMI'), 
#                    .fns=list(Mann.Whitney=~wilcox.test(.~Class)$p.value)))
# 
# kable(quant.t.tests,caption="Mann-Whitney tests for 30 day survival",digits=c(99,99,99))

ances.demo.ql <- 
  combined.data %>%
  group_by(MajorityAncestry,Class) %>%
  mutate(Type="Ancestry") %>%
  rename("Group"="MajorityAncestry") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ancestry")

type.demo.ql <- 
  combined.data %>%
  group_by(Type,Class) %>%
  rename("Group"="Type") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Pneumonia Type")

emerg.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit,Class) %>%
  rename("Group"="EmergencyVisit") %>%
  count %>%
  mutate(Group=as.factor(Group)) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Emergency Visit") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

# coded as dates not yes/no
# cvd.demo.ql <- 
#   combined.data %>%
#   group_by(CerebrovascularDiseaseFirst) %>%
#   rename("Group"="CerebrovascularDiseaseFirst") %>%
#   count %>%
#   ungroup %>% 
#   mutate(Group=as.factor(Group)) %>%
#   mutate(Pct=n/sum(n)*100) %>%
#   mutate(Type="Cerebrovascular Disease")

gender.demo.ql <- 
  combined.data %>%
  group_by(GenderCode,Class) %>%
  rename("Group"="GenderCode") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Gender")

race.demo.ql <- 
combined.data %>%
  group_by(RaceName,Class) %>%
  count %>%
  ungroup %>%
  rename("Group"="RaceName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Race")

ethnicity.demo.ql <- 
combined.data %>%
  group_by(EthnicityName,Class) %>%
  count %>%
  ungroup %>%
  rename("Group"="EthnicityName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ethnicity")

diabetes.demo.ql <- 
  combined.data %>%
  group_by(Diabetes,Class) %>%
  count %>%
  ungroup %>%
  rename("Group"="Diabetes") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Diabetes") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

smoking.demo.ql <- 
  combined.data %>%
  group_by(SmokingStatusMapped,Class) %>%
  #mutate(Type="Smoking") %>%
  rename("Group"="SmokingStatusMapped") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Smoking") 

#update to hypertension first
hypertension.demo.ql <- 
  combined.data %>%
  group_by(Hypertension,Class) %>%
  rename("Group"="Hypertension") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Hypertension") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(CardiacArrhythmias,Class) %>%
  rename("Group"="CardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type=" Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

obesity.demo.ql <- 
  combined.data %>%
  group_by(Obesity,Class) %>%
  rename("Group"="Obesity") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type=" Obesity") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

copd.demo.ql <- 
  combined.data %>%
  group_by(COPD,Class) %>%
  rename("Group"="COPD") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type=" COPD") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

death.demo.ql <- 
  combined.data %>%
  group_by(is.na(DeID_DeathIndexDeceasedDate),Class) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Death")  %>%
  mutate(Group=case_when(Group==TRUE~"Deceased",
                         Group==FALSE~"Alive"))

surv30d.demo.ql <- 
  combined.data %>%
  group_by(Survival.30day,Class) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="30d Survival") 

surv60d.demo.ql <- 
  combined.data %>%
  group_by(Survival.60day,Class) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

total.survival <- combined.data %>% group_by(Class) %>% count() %>% pull(n)

summary.discrete <-
  bind_rows(gender.demo.ql,
            race.demo.ql,
            ethnicity.demo.ql,
            ances.demo.ql,
            smoking.demo.ql,
            type.demo.ql,
            #emerg.demo.ql, 
            death.demo.ql,
            surv30d.demo.ql,
            surv60d.demo.ql,
            diabetes.demo.ql,
            hypertension.demo.ql,
            arrythmia.demo.ql,
            copd.demo.ql,
            obesity.demo.ql
            ) %>%
  select(Class,Type,Group,n,Pct) %>%
  ungroup %>%
  select(-Pct) %>%
  pivot_wider(names_from = Class,values_from = n, values_fn = sum) %>%
  arrange(Type,Group) %>%
  replace(.=="NULL", NA) %>%
  mutate(Cases = case_when(is.na(Cases)~0,
                            !(is.na(Cases))~Cases)) %>%
  mutate(Controls = case_when(is.na(Controls)~0,
                            !(is.na(Controls))~Controls)) %>%
  rowwise %>%
  mutate(Pct=Cases/(Cases+Controls)*100) %>%
  mutate(Chisq.p = chisq.test(x=c(Cases,Controls),p=total.survival,rescale.p = T)$p.value) %>%
  mutate(Sig = case_when(Chisq.p < 0.01 ~ '**',
                         Chisq.p < 0.05 ~ '*'))

kable(summary.discrete, 
      caption=paste("Summary of discrete variables for bacterial pneumonia cases, compared to controls.  Overall", round(total.survival[1]/(total.survival[2]+total.survival[1])*100,2),"% cases"),
      digits=c(0,0,0,0,1,99,0))
```



Table: Summary of discrete variables for bacterial pneumonia cases, compared to controls.  Overall 2.89 % cases

|Type                |Group                                      | Cases| Controls|   Pct|  Chisq.p|Sig |
|:-------------------|:------------------------------------------|-----:|--------:|-----:|--------:|:---|
|COPD                |Yes                                        |    73|     3989|   1.8| 3.06e-05|**  |
|COPD                |NA                                         |  2218|    72894|   3.0| 3.32e-01|NA  |
|Cardiac Arrhythmias |Yes                                        |   778|    25463|   3.0| 4.91e-01|NA  |
|Cardiac Arrhythmias |NA                                         |  1513|    51420|   2.9| 6.28e-01|NA  |
|Obesity             |Yes                                        |   460|    28571|   1.6| 2.12e-40|**  |
|Obesity             |NA                                         |  1831|    48312|   3.7| 4.29e-24|**  |
|30d Survival        |Surival Past 30 Days                       |   794|        0| 100.0| 0.00e+00|**  |
|30d Survival        |Within 30 Days                             |    93|        0| 100.0| 0.00e+00|**  |
|30d Survival        |NA                                         |  1404|    76883|   1.8| 2.52e-75|**  |
|60d Survival        |Surival Past 60 Days                       |   732|        0| 100.0| 0.00e+00|**  |
|60d Survival        |Within 60 Days                             |   155|        0| 100.0| 0.00e+00|**  |
|60d Survival        |NA                                         |  1404|    76883|   1.8| 2.52e-75|**  |
|Ancestry            |AFR                                        |   114|     2670|   4.1| 1.56e-04|**  |
|Ancestry            |AMR                                        |     8|      274|   2.8| 9.55e-01|NA  |
|Ancestry            |CSA                                        |    13|      598|   2.1| 2.59e-01|NA  |
|Ancestry            |EAS                                        |    11|      852|   1.3| 4.55e-03|**  |
|Ancestry            |EUR                                        |  1490|    43446|   3.3| 9.34e-08|**  |
|Ancestry            |WAS                                        |    20|      585|   3.3| 5.45e-01|NA  |
|Ancestry            |NA                                         |   635|    28458|   2.2| 4.68e-13|**  |
|Death               |Alive                                      |   887|     8265|   9.7| 0.00e+00|**  |
|Death               |Deceased                                   |  1404|    68618|   2.0| 1.07e-44|**  |
|Diabetes            |Yes                                        |   458|    16023|   2.8| 3.80e-01|NA  |
|Diabetes            |NA                                         |  1833|    60860|   2.9| 6.53e-01|NA  |
|Ethnicity           |Hispanic or Latino                         |    57|     2664|   2.1| 1.29e-02|*   |
|Ethnicity           |Non-Hispanic or Latino                     |  2190|    71579|   3.0| 2.24e-01|NA  |
|Ethnicity           |Patient Refused                            |    12|      443|   2.6| 7.44e-01|NA  |
|Ethnicity           |Unknown                                    |    32|     1640|   1.9| 1.69e-02|*   |
|Ethnicity           |NA                                         |     0|      557|   0.0| 4.62e-05|**  |
|Gender              |F                                          |  1063|    41887|   2.5| 2.27e-07|**  |
|Gender              |M                                          |  1228|    34996|   3.4| 1.74e-08|**  |
|Hypertension        |Yes                                        |   758|    36369|   2.0| 1.20e-22|**  |
|Hypertension        |NA                                         |  1533|    40514|   3.6| 3.49e-20|**  |
|Pneumonia Type      |Bacterial                                  |  2291|        0| 100.0| 0.00e+00|**  |
|Pneumonia Type      |NA                                         |     0|    76883|   0.0| 0.00e+00|**  |
|Race                |African American                           |   195|     5232|   3.6| 2.11e-03|**  |
|Race                |American Indian                            |    15|      437|   3.3| 5.90e-01|NA  |
|Race                |Asian                                      |    32|     2711|   1.2| 6.82e-08|**  |
|Race                |Caucasian                                  |  1994|    64705|   3.0| 1.39e-01|NA  |
|Race                |Native Hawaiian and Other Pacific Islander |     2|       75|   2.6| 8.77e-01|NA  |
|Race                |Other                                      |    35|     2021|   1.7| 1.27e-03|**  |
|Race                |Patient Refused                            |     4|      404|   1.0| 2.11e-02|*   |
|Race                |Unknown                                    |     8|      777|   1.0| 1.73e-03|**  |
|Race                |NA                                         |     6|      521|   1.1| 1.62e-02|*   |
|Smoking             |Current                                    |   138|     7532|   1.8| 1.08e-08|**  |
|Smoking             |Former                                     |   918|    23527|   3.8| 9.16e-16|**  |
|Smoking             |Never                                      |   882|    42673|   2.0| 2.95e-27|**  |
|Smoking             |Unknown                                    |    36|     1695|   2.1| 4.34e-02|*   |
|Smoking             |NA                                         |   317|     1456|  17.9| 0.00e+00|**  |

# Diabetes and Obesity Interaction


``` r
library(forcats)
combined.data %>%
  group_by(Diabetes,Obesity,Class) %>%
  count() %>%
  ungroup %>%
  pivot_wider(names_from=Class,values_from=n) %>%
  filter(Obesity!=-Inf) %>%
  mutate(Pct=Cases/(Cases+Controls)*100) %>%
  mutate(Obesity = fct_recode(as.factor(Obesity),
                                   "Yes"="1",
                                   "No"="0")) %>%
    mutate(Diabetes = fct_recode(as.factor(Diabetes),
                                   "Yes"="1",
                                   "No"="0"))-> diab.obesity.summary

kable(diab.obesity.summary, caption="Bacterial pneumonia stratified by diabetes or obesity")
```



Table: Bacterial pneumonia stratified by diabetes or obesity

|Diabetes |Obesity | Controls| Cases|  Pct|
|:--------|:-------|--------:|-----:|----:|
|No       |No      |    41297|  1636| 3.81|
|No       |Yes     |    18846|   197| 1.03|
|Yes      |No      |     6298|   195| 3.00|
|Yes      |Yes     |     9725|   263| 2.63|

``` r
library(ggplot2)

ggplot(diab.obesity.summary,aes(y=Pct,x=as.factor(Obesity),fill=as.factor(Diabetes))) +
  geom_bar(stat='identity', position='dodge') +
  labs(y="Proportion of Bacterial Pneumonia",
       x="Pre-Existing Obesity",
       fill="Pre-Existing Diabetes") +
  theme_classic(base_size=16) +
  theme(legend.position=c(0.7,0.92))
```

![](figures-case-control/diab-obesty-1.png)<!-- -->

# Output File for Genetic Analysis


``` r
genetics_outfile <- '../Case_Control_Pneumonia_Incidence.csv'

combined.data %>%
  mutate(CaCo_Incidence = if_else(Class=="Cases",1,0)) %>%
  mutate(AgeOver65 = case_when(AgeInYears>=65~1,
                               AgeInYears<65~0)) %>%
  select(DeID_PatientID,starts_with("CaCo"),AgeInYears,AgeOver65,GenderCode,BMI,SmokingStatusMapped,COPD,Diabetes,Obesity,CKD,CardiacArrhythmias,Hypertension,LiverDisease,MetastaticCancer,HeartFailure,Dysphagia,CharlsonTotalScore,RaceName,EthnicityName) %>% 
  write_csv(genetics_outfile)


genetics_outfile <- '../Case_Control_Klebsiella_Pneumonia_Incidence.csv'

combined.data %>%
  mutate(CaCo_Incidence = if_else(Class=="Cases"&SubType =='Pneumococcal',1,0)) %>%
  mutate(AgeOver65 = case_when(AgeInYears>=65~1,
                               AgeInYears<65~0)) %>%
  select(DeID_PatientID,starts_with("CaCo"),AgeInYears,AgeOver65,GenderCode,BMI,SmokingStatusMapped,COPD,Diabetes,Obesity,CKD,CardiacArrhythmias,Hypertension,LiverDisease,MetastaticCancer,HeartFailure,Dysphagia,CharlsonTotalScore,RaceName,EthnicityName) %>% 
  write_csv(genetics_outfile)

genetics_outfile <- '../Case_Control_Pneumococcal_Pneumonia_Incidence.csv'

combined.data %>%
  mutate(CaCo_Incidence = if_else(Class=="Cases"&SubType=="Klebsilla",1,0)) %>%
  mutate(AgeOver65 = case_when(AgeInYears>=65~1,
                               AgeInYears<65~0)) %>%
  select(DeID_PatientID,starts_with("CaCo"),AgeInYears,AgeOver65,GenderCode,BMI,SmokingStatusMapped,COPD,Diabetes,Obesity,CKD,CardiacArrhythmias,Hypertension,LiverDisease,MetastaticCancer,HeartFailure,Dysphagia,CharlsonTotalScore,RaceName,EthnicityName) %>% 
  write_csv(genetics_outfile)
```

# Session Information


``` r
sessionInfo()
```

```
## R version 4.6.0 (2026-04-24)
## Platform: x86_64-pc-linux-gnu
## Running under: Red Hat Enterprise Linux 8.10 (Ootpa)
## 
## Matrix products: default
## BLAS/LAPACK: FlexiBLAS NETLIB;  LAPACK version 3.12.1
## 
## locale:
##  [1] LC_CTYPE=en_US.UTF-8       LC_NUMERIC=C              
##  [3] LC_TIME=en_US.UTF-8        LC_COLLATE=en_US.UTF-8    
##  [5] LC_MONETARY=en_US.UTF-8    LC_MESSAGES=en_US.UTF-8   
##  [7] LC_PAPER=en_US.UTF-8       LC_NAME=C                 
##  [9] LC_ADDRESS=C               LC_TELEPHONE=C            
## [11] LC_MEASUREMENT=en_US.UTF-8 LC_IDENTIFICATION=C       
## 
## time zone: America/Detroit
## tzcode source: system (glibc)
## 
## attached base packages:
## [1] stats     graphics  grDevices utils     datasets  methods   base     
## 
## other attached packages:
## [1] ggplot2_4.0.3   forcats_1.0.1   stringr_1.6.0   lubridate_1.9.5
## [5] tidyr_1.3.2     dplyr_1.2.1     readr_2.2.0     knitr_1.51     
## 
## loaded via a namespace (and not attached):
##  [1] bit_4.6.0          gtable_0.3.6       jsonlite_2.0.0     crayon_1.5.3      
##  [5] compiler_4.6.0     tidyselect_1.2.1   parallel_4.6.0     jquerylib_0.1.4   
##  [9] scales_1.4.0       yaml_2.3.12        fastmap_1.2.0      R6_2.6.1          
## [13] labeling_0.4.3     generics_0.1.4     tibble_3.3.1       RColorBrewer_1.1-3
## [17] bslib_0.11.0       pillar_1.11.1      tzdb_0.5.0         rlang_1.3.0       
## [21] cachem_1.1.0       stringi_1.8.7      xfun_0.63          S7_0.2.2          
## [25] sass_0.4.10        bit64_4.8.2        otel_0.2.0         timechange_0.4.0  
## [29] cli_3.6.6          withr_3.0.3        magrittr_2.0.5     grid_4.6.0        
## [33] digest_0.6.39      vroom_1.7.1        rstudioapi_0.19.0  hms_1.1.4         
## [37] lifecycle_1.0.5    vctrs_0.7.3        evaluate_1.0.5     glue_1.8.1        
## [41] farver_2.1.2       rmarkdown_2.31     purrr_1.2.2        tools_4.6.0       
## [45] pkgconfig_2.0.3    htmltools_0.5.9
```
