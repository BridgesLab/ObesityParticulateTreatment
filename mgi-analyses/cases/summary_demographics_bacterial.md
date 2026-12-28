---
title: "Demographic Summary for Bacterial Pneumonia"
author: "Dave Bridges"
date: "February 1, 2024"
output:
  html_document:
    highlight: tango
    keep_md: yes
    number_sections: yes
    toc: yes
---

## Purpose

To analyse the subset of patients with viral or bacterial pneumonia.   This script combines the cleaned datasets and writes out a complete datafile for analyses.  This script can be found in /nfs/turbo/precision-health/DataDirect/HUM00229632 - Genome-wide associations of bacteria/2026-02-08/cases and was most recently run on Tue Jun  2 09:40:14 2026.


``` r
library(knitr)
#figures made will go to directory called figures, will make them as both png and pdf files 
opts_chunk$set(fig.path='figures-bacterial/',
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
complete.filename <- 'DatasetComplete.csv'
combined.data <- read_csv(complete.filename) %>%
  filter(Type=="Bacterial") %>%
  arrange(AdmitDate) %>%
  distinct(DeID_PatientID,.keep_all = T)
```

```
## Rows: 7782 Columns: 80
```

```
## ── Column specification ────────────────────────────────────────────────────────
## Delimiter: ","
## chr  (19): DeID_PatientID, DeID_EncounterID, TermNameMapped, TermCodeSource,...
## dbl  (42): AgeInYears, EmergencyVisit, HeightCM, WeightKG, BMI, Duration, Da...
## dttm (17): DeID_AdmitDate, DeID_DischargeDate, CerebrovascularDiseaseFirst, ...
## date  (2): AdmitDate, DischargeDate
## 
## ℹ Use `spec()` to retrieve the full column specification for this data.
## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.
```



# Summary Demographics


``` r
quant.demo <- 
  combined.data %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(mean = ~mean(.,na.rm=T),
                             sd = ~sd(.,na.rm=T),
                             n = ~length(!(is.na(.)))))) %>%
  pivot_longer(cols=everything(),
               names_sep="_",names_to=c("Variable","Statistic")) %>%
  pivot_wider(names_from=Statistic,values_from=value)

kable(quant.demo, caption="Summary of quantitative values")
```



Table: Summary of quantitative values

|Variable   | mean|    sd|    n|
|:----------|----:|-----:|----:|
|AgeInYears | 56.9|  16.9| 2685|
|BMI        | 32.1| 138.5| 2685|
|MaxStay    | 10.3|  20.6| 2685|

``` r
ances.demo.ql <- 
  combined.data %>%
  group_by(MajorityAncestry) %>%
  mutate(Type="Ancestry") %>%
  rename("Group"="MajorityAncestry") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ancestry")

type.demo.ql <- 
  combined.data %>%
  group_by(Type) %>%
  rename("Group"="Type") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Pneumonia Type")

emerg.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit) %>%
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
  group_by(GenderCode) %>%
  rename("Group"="GenderCode") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Gender")

race.demo.ql <- 
combined.data %>%
  group_by(RaceName) %>%
  count %>%
  ungroup %>%
  rename("Group"="RaceName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Race")

ethnicity.demo.ql <- 
combined.data %>%
  group_by(EthnicityName) %>%
  count %>%
  ungroup %>%
  rename("Group"="EthnicityName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ethnicity")

diabetes.demo.ql <- 
  combined.data %>%
  group_by(PriorDiabetes) %>%
  count %>%
  ungroup %>%
  rename("Group"="PriorDiabetes") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorDiabetes") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

smoking.demo.ql <- 
  combined.data %>%
  group_by(SmokingStatusMapped) %>%
  #mutate(Type="Smoking") %>%
  rename("Group"="SmokingStatusMapped") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Smoking") 

#update to hypertension first
hypertension.demo.ql <- 
  combined.data %>%
  group_by(PriorHypertension) %>%
  rename("Group"="PriorHypertension") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorHypertension") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

obesity.demo.ql <- 
  combined.data %>%
  group_by(PriorObesity) %>%
  rename("Group"="PriorObesity") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Obesity") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

copd.demo.ql <- 
  combined.data %>%
  group_by(PriorCOPD) %>%
  rename("Group"="PriorCOPD") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior COPD") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(PriorCardiacArrhythmias) %>%
  rename("Group"="PriorCardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(PriorCardiacArrhythmias) %>%
  rename("Group"="PriorCardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

death.demo.ql <- 
  combined.data %>%
  group_by(is.na(DeID_DeathIndexDeceasedDate)) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Death")  %>%
  mutate(Group=case_when(Group==TRUE~"Deceased",
                         Group==FALSE~"Alive"))

surv30d.demo.ql <- 
  combined.data %>%
  group_by(Survival.30day) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="30d Survival") 

surv60d.demo.ql <- 
  combined.data %>%
  group_by(Survival.60day) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

summary.discrete <-
  bind_rows(gender.demo.ql,
            race.demo.ql,
            ethnicity.demo.ql,
            ances.demo.ql,
            smoking.demo.ql,
            type.demo.ql,
            emerg.demo.ql, 
            death.demo.ql,
            surv30d.demo.ql,
            surv60d.demo.ql,
            diabetes.demo.ql,
            hypertension.demo.ql,
            arrythmia.demo.ql,
            obesity.demo.ql,
            copd.demo.ql
            ) %>%
  select(Type,Group,n,Pct)

kable(summary.discrete, caption="Summary of discrete variables for all pneumonia cases")
```



Table: Summary of discrete variables for all pneumonia cases

|Type                      |Group                                      |    n|     Pct|
|:-------------------------|:------------------------------------------|----:|-------:|
|Gender                    |F                                          | 1269|  47.263|
|Gender                    |M                                          | 1416|  52.737|
|Race                      |African American                           |  247|   9.199|
|Race                      |American Indian                            |   16|   0.596|
|Race                      |Asian                                      |   38|   1.415|
|Race                      |Caucasian                                  | 2318|  86.331|
|Race                      |Native Hawaiian and Other Pacific Islander |    3|   0.112|
|Race                      |Other                                      |   42|   1.564|
|Race                      |Patient Refused                            |    5|   0.186|
|Race                      |Unknown                                    |   10|   0.372|
|Race                      |NA                                         |    6|   0.223|
|Ethnicity                 |Hispanic or Latino                         |   66|   2.458|
|Ethnicity                 |Non-Hispanic or Latino                     | 2567|  95.605|
|Ethnicity                 |Patient Refused                            |   13|   0.484|
|Ethnicity                 |Unknown                                    |   38|   1.415|
|Ethnicity                 |NA                                         |    1|   0.037|
|Ancestry                  |AFR                                        |  114|   4.246|
|Ancestry                  |AMR                                        |    8|   0.298|
|Ancestry                  |CSA                                        |   13|   0.484|
|Ancestry                  |EAS                                        |   11|   0.410|
|Ancestry                  |EUR                                        | 1494|  55.642|
|Ancestry                  |WAS                                        |   20|   0.745|
|Ancestry                  |NA                                         | 1025|  38.175|
|Smoking                   |Current                                    |  166|   6.182|
|Smoking                   |Former                                     | 1066|  39.702|
|Smoking                   |Never                                      | 1036|  38.585|
|Smoking                   |Unknown                                    |   45|   1.676|
|Smoking                   |NA                                         |  372|  13.855|
|Pneumonia Type            |Bacterial                                  | 2685| 100.000|
|Emergency Visit           |NA                                         | 1471|  54.786|
|Emergency Visit           |Yes                                        | 1214|  45.214|
|Death                     |Alive                                      | 1027|  38.250|
|Death                     |Deceased                                   | 1658|  61.750|
|30d Survival              |Surival Past 30 Days                       |  918|  34.190|
|30d Survival              |Within 30 Days                             |  109|   4.060|
|30d Survival              |NA                                         | 1658|  61.750|
|60d Survival              |Surival Past 60 Days                       |  846|  31.508|
|60d Survival              |Within 60 Days                             |  181|   6.741|
|60d Survival              |NA                                         | 1658|  61.750|
|PriorDiabetes             |NA                                         | 2159|  80.410|
|PriorDiabetes             |Yes                                        |  526|  19.590|
|PriorHypertension         |NA                                         | 1798|  66.965|
|PriorHypertension         |Yes                                        |  887|  33.035|
|Prior Cardiac Arrhythmias |NA                                         | 1774|  66.071|
|Prior Cardiac Arrhythmias |Yes                                        |  911|  33.929|
|Prior Obesity             |NA                                         | 2144|  79.851|
|Prior Obesity             |Yes                                        |  541|  20.149|
|Prior COPD                |NA                                         | 2602|  96.909|
|Prior COPD                |Yes                                        |   83|   3.091|

# By 30 Day Survival


``` r
combined.data <- 
  combined.data %>%
  mutate(Survival.30day.Group = as.factor(case_when(Survival.30day=="Within 30 Days" ~ "No",
                                    Survival.30day!="Survival Past 30 Days" ~ "Yes",
                                    is.na(Survival.30day) ~ "Yes",
                                    .default="Yes")))

quant.demo <- 
  combined.data %>%
  group_by(Survival.30day.Group) %>%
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

|Survival.30day.Group |Variable   | mean|     sd|    n|
|:--------------------|:----------|----:|------:|----:|
|No                   |AgeInYears | 68.1|  13.46|  109|
|Yes                  |AgeInYears | 56.4|  16.91| 2576|
|No                   |BMI        | 27.8|   6.85|  109|
|Yes                  |BMI        | 32.4| 141.72| 2576|
|No                   |MaxStay    | 13.2|   7.74|  109|
|Yes                  |MaxStay    | 10.2|  21.00| 2576|

``` r
# wilcoxon tests, not normally distributed

quant.t.tests <-
  combined.data %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(Mann.Whitney=~wilcox.test(.~Survival.30day.Group)$p.value)))

kable(quant.t.tests,caption="Mann-Whitney tests for 30 day survival",digits=c(99,99,99))
```



Table: Mann-Whitney tests for 30 day survival

| AgeInYears_Mann.Whitney| BMI_Mann.Whitney| MaxStay_Mann.Whitney|
|-----------------------:|----------------:|--------------------:|
|                2.49e-12|            0.135|              4.8e-16|

``` r
ances.demo.ql <- 
  combined.data %>%
  group_by(MajorityAncestry,Survival.30day.Group) %>%
  mutate(Type="Ancestry") %>%
  rename("Group"="MajorityAncestry") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ancestry")

type.demo.ql <- 
  combined.data %>%
  group_by(Type,Survival.30day.Group) %>%
  rename("Group"="Type") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Pneumonia Type")

emerg.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit,Survival.30day.Group) %>%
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
  group_by(GenderCode,Survival.30day.Group) %>%
  rename("Group"="GenderCode") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Gender")

race.demo.ql <- 
combined.data %>%
  group_by(RaceName,Survival.30day.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="RaceName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Race")

ethnicity.demo.ql <- 
combined.data %>%
  group_by(EthnicityName,Survival.30day.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="EthnicityName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ethnicity")

diabetes.demo.ql <- 
  combined.data %>%
  group_by(PriorDiabetes,Survival.30day.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="PriorDiabetes") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorDiabetes") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

smoking.demo.ql <- 
  combined.data %>%
  group_by(SmokingStatusMapped,Survival.30day.Group) %>%
  #mutate(Type="Smoking") %>%
  rename("Group"="SmokingStatusMapped") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Smoking") 

#update to hypertension first
hypertension.demo.ql <- 
  combined.data %>%
  group_by(PriorHypertension,Survival.30day.Group) %>%
  rename("Group"="PriorHypertension") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorHypertension") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(PriorCardiacArrhythmias,Survival.30day.Group) %>%
  rename("Group"="PriorCardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

obesity.demo.ql <- 
  combined.data %>%
  group_by(PriorObesity,Survival.30day.Group) %>%
  rename("Group"="PriorObesity") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Obesity") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

copd.demo.ql <- 
  combined.data %>%
  group_by(PriorCOPD,Survival.30day.Group) %>%
  rename("Group"="PriorCOPD") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior COPD") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

death.demo.ql <- 
  combined.data %>%
  group_by(is.na(DeID_DeathIndexDeceasedDate),Survival.30day.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Death")  %>%
  mutate(Group=case_when(Group==TRUE~"Deceased",
                         Group==FALSE~"Alive"))

surv30d.demo.ql <- 
  combined.data %>%
  group_by(Survival.30day,Survival.30day.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="30d Survival") 

surv60d.demo.ql <- 
  combined.data %>%
  group_by(Survival.60day,Survival.30day.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

total.survival <- combined.data %>% group_by(Survival.30day.Group) %>% count() %>% pull(n)

summary.discrete <-
  bind_rows(gender.demo.ql,
            race.demo.ql,
            ethnicity.demo.ql,
            ances.demo.ql,
            smoking.demo.ql,
            type.demo.ql,
            emerg.demo.ql, 
            death.demo.ql,
            surv30d.demo.ql,
            surv60d.demo.ql,
            diabetes.demo.ql,
            hypertension.demo.ql,
            arrythmia.demo.ql,
            obesity.demo.ql,
            copd.demo.ql
            ) %>%
  select(Survival.30day.Group,Type,Group,n,Pct) %>%
  ungroup %>%
  select(-Pct) %>%
  pivot_wider(names_from = Survival.30day.Group,values_from = n, values_fn = sum) %>%
  arrange(Type,Group) %>%
  replace(.=="NULL", NA) %>%
  mutate(No = case_when(is.na(No)~0,
                            !(is.na(No))~No)) %>%
  mutate(Yes = case_when(is.na(Yes)~0,
                            !(is.na(Yes))~Yes)) %>%
  rowwise %>%
  mutate(Pct=No/(No+Yes)*100) %>%
  mutate(Chisq.p = chisq.test(x=c(No,Yes),p=total.survival,rescale.p = T)$p.value) %>%
  mutate(Sig = case_when(Chisq.p < 0.01 ~ '**',
                         Chisq.p < 0.05 ~ '*'))

kable(summary.discrete, 
      caption=paste("Summary of discrete variables for bacterial pneumonia cases, stratified by 30 day survival.  Overall", round(total.survival[1]/(total.survival[2]+total.survival[1])*100,2),"% visited died at 30d"),
      digits=c(0,0,0,0,1,99,0))
```



Table: Summary of discrete variables for bacterial pneumonia cases, stratified by 30 day survival.  Overall 4.06 % visited died at 30d

|Type                      |Group                                      |  No|  Yes|   Pct|  Chisq.p|Sig |
|:-------------------------|:------------------------------------------|---:|----:|-----:|--------:|:---|
|30d Survival              |Surival Past 30 Days                       |   0|  918|   0.0| 4.59e-10|**  |
|30d Survival              |Within 30 Days                             | 109|    0| 100.0| 0.00e+00|**  |
|30d Survival              |NA                                         |   0| 1658|   0.0| 5.48e-17|**  |
|60d Survival              |Surival Past 60 Days                       |   0|  846|   0.0| 2.19e-09|**  |
|60d Survival              |Within 60 Days                             | 109|   72|  60.2| 0.00e+00|**  |
|60d Survival              |NA                                         |   0| 1658|   0.0| 5.48e-17|**  |
|Ancestry                  |AFR                                        |   5|  109|   4.4| 8.60e-01|NA  |
|Ancestry                  |AMR                                        |   1|    7|  12.5| 2.26e-01|NA  |
|Ancestry                  |CSA                                        |   1|   12|   7.7| 5.07e-01|NA  |
|Ancestry                  |EAS                                        |   1|   10|   9.1| 3.98e-01|NA  |
|Ancestry                  |EUR                                        |  69| 1425|   4.6| 2.74e-01|NA  |
|Ancestry                  |WAS                                        |   0|   20|   0.0| 3.58e-01|NA  |
|Ancestry                  |NA                                         |  32|  993|   3.1| 1.28e-01|NA  |
|Death                     |Alive                                      | 109|  918|  10.6| 1.89e-26|**  |
|Death                     |Deceased                                   |   0| 1658|   0.0| 5.48e-17|**  |
|Emergency Visit           |Yes                                        |  73| 1141|   6.0| 5.63e-04|**  |
|Emergency Visit           |NA                                         |  36| 1435|   2.4| 1.73e-03|**  |
|Ethnicity                 |Hispanic or Latino                         |   1|   65|   1.5| 2.95e-01|NA  |
|Ethnicity                 |Non-Hispanic or Latino                     | 105| 2462|   4.1| 9.37e-01|NA  |
|Ethnicity                 |Patient Refused                            |   0|   13|   0.0| 4.58e-01|NA  |
|Ethnicity                 |Unknown                                    |   3|   35|   7.9| 2.31e-01|NA  |
|Ethnicity                 |NA                                         |   0|    1|   0.0| 8.37e-01|NA  |
|Gender                    |F                                          |  38| 1231|   3.0| 5.45e-02|NA  |
|Gender                    |M                                          |  71| 1345|   5.0| 6.88e-02|NA  |
|Pneumonia Type            |Bacterial                                  | 109| 2576|   4.1| 1.00e+00|NA  |
|Prior COPD                |Yes                                        |   5|   78|   6.0| 3.64e-01|NA  |
|Prior COPD                |NA                                         | 104| 2498|   4.0| 8.71e-01|NA  |
|Prior Cardiac Arrhythmias |Yes                                        |  54|  857|   5.9| 4.28e-03|**  |
|Prior Cardiac Arrhythmias |NA                                         |  55| 1719|   3.1| 4.06e-02|*   |
|Prior Obesity             |Yes                                        |  21|  520|   3.9| 8.34e-01|NA  |
|Prior Obesity             |NA                                         |  88| 2056|   4.1| 9.16e-01|NA  |
|PriorDiabetes             |Yes                                        |  28|  498|   5.3| 1.42e-01|NA  |
|PriorDiabetes             |NA                                         |  81| 2078|   3.8| 4.69e-01|NA  |
|PriorHypertension         |Yes                                        |  46|  841|   5.2| 8.91e-02|NA  |
|PriorHypertension         |NA                                         |  63| 1735|   3.5| 2.32e-01|NA  |
|Race                      |African American                           |  11|  236|   4.5| 7.54e-01|NA  |
|Race                      |American Indian                            |   0|   16|   0.0| 4.11e-01|NA  |
|Race                      |Asian                                      |   1|   37|   2.6| 6.56e-01|NA  |
|Race                      |Caucasian                                  |  96| 2222|   4.1| 8.42e-01|NA  |
|Race                      |Native Hawaiian and Other Pacific Islander |   0|    3|   0.0| 7.22e-01|NA  |
|Race                      |Other                                      |   1|   41|   2.4| 5.81e-01|NA  |
|Race                      |Patient Refused                            |   0|    5|   0.0| 6.46e-01|NA  |
|Race                      |Unknown                                    |   0|   10|   0.0| 5.15e-01|NA  |
|Race                      |NA                                         |   0|    6|   0.0| 6.14e-01|NA  |
|Smoking                   |Current                                    |   3|  163|   1.8| 1.41e-01|NA  |
|Smoking                   |Former                                     |  55| 1011|   5.2| 6.88e-02|NA  |
|Smoking                   |Never                                      |  46|  990|   4.4| 5.35e-01|NA  |
|Smoking                   |Unknown                                    |   1|   44|   2.2| 5.32e-01|NA  |
|Smoking                   |NA                                         |   4|  368|   1.1| 3.54e-03|**  |

# By 60 Day Survival


``` r
combined.data <- 
  combined.data %>%
  mutate(Survival.60.day.Group = case_when(Survival.60day=="Within 60 Days" ~ "No",
                                    Survival.60day!="Survival Past 60 Days" ~ "Yes",
                                    is.na(Survival.60day) ~ "Yes",
                                    .default="Yes"))

quant.demo <- 
  combined.data %>%
  group_by(Survival.60.day.Group) %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(mean = ~mean(.,na.rm=T),
                             sd = ~sd(.,na.rm=T),
                             #shapiro.p = ~shapiro.test(.)$p.value,
                             n = ~length(!(is.na(.)))))) %>%
  pivot_longer(cols=contains("_"), #all variables separated by underscore
               names_sep="_",names_to=c("Variable","Statistic")) %>%
  pivot_wider(names_from=Statistic,values_from=value) %>%
  arrange(Variable)

kable(quant.demo, caption="Summary of quantitative values")
```



Table: Summary of quantitative values

|Survival.60.day.Group |Variable   |  mean|     sd|    n|
|:---------------------|:----------|-----:|------:|----:|
|No                    |AgeInYears | 67.05|  13.81|  181|
|Yes                   |AgeInYears | 56.15|  16.91| 2504|
|No                    |BMI        | 27.72|   7.22|  181|
|Yes                   |BMI        | 32.50| 143.97| 2504|
|No                    |MaxStay    | 16.55|  13.68|  181|
|Yes                   |MaxStay    |  9.88|  20.98| 2504|

``` r
quant.t.tests <-
  combined.data %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(Mann.Whitney=~wilcox.test(.~Survival.30day.Group)$p.value)))

kable(quant.t.tests,captionn="Mann-Whitney tests for 30 day survival", digits=c(99,99,99))
```



| AgeInYears_Mann.Whitney| BMI_Mann.Whitney| MaxStay_Mann.Whitney|
|-----------------------:|----------------:|--------------------:|
|                2.49e-12|            0.135|              4.8e-16|

``` r
ances.demo.ql <- 
  combined.data %>%
  group_by(MajorityAncestry,Survival.60.day.Group) %>%
  mutate(Type="Ancestry") %>%
  rename("Group"="MajorityAncestry") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ancestry")

type.demo.ql <- 
  combined.data %>%
  group_by(Type,Survival.60.day.Group) %>%
  rename("Group"="Type") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Pneumonia Type")

emerg.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit,Survival.60.day.Group) %>%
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
  group_by(GenderCode,Survival.60.day.Group) %>%
  rename("Group"="GenderCode") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Gender")

race.demo.ql <- 
combined.data %>%
  group_by(RaceName,Survival.60.day.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="RaceName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Race")

ethnicity.demo.ql <- 
combined.data %>%
  group_by(EthnicityName,Survival.60.day.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="EthnicityName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ethnicity")

diabetes.demo.ql <- 
  combined.data %>%
  group_by(PriorDiabetes,Survival.60.day.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="PriorDiabetes") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorDiabetes") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

smoking.demo.ql <- 
  combined.data %>%
  group_by(SmokingStatusMapped,Survival.60.day.Group) %>%
  #mutate(Type="Smoking") %>%
  rename("Group"="SmokingStatusMapped") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Smoking") 

#update to hypertension first
hypertension.demo.ql <- 
  combined.data %>%
  group_by(PriorHypertension,Survival.60.day.Group) %>%
  rename("Group"="PriorHypertension") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorHypertension") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(PriorCardiacArrhythmias,Survival.60.day.Group) %>%
  rename("Group"="PriorCardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

obesity.demo.ql <- 
  combined.data %>%
  group_by(PriorObesity,Survival.60.day.Group) %>%
  rename("Group"="PriorObesity") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Obesity") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

copd.demo.ql <- 
  combined.data %>%
  group_by(PriorCOPD,Survival.60.day.Group) %>%
  rename("Group"="PriorCOPD") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior COPD") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

death.demo.ql <- 
  combined.data %>%
  group_by(is.na(DeID_DeathIndexDeceasedDate),Survival.60.day.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Death")  %>%
  mutate(Group=case_when(Group==TRUE~"Deceased",
                         Group==FALSE~"Alive"))

surv30d.demo.ql <- 
  combined.data %>%
  group_by(Survival.30day,Survival.60.day.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

surv60d.demo.ql <- 
  combined.data %>%
  group_by(Survival.60day,Survival.60.day.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

total.survival <- combined.data %>% group_by(Survival.60.day.Group) %>% count() %>% pull(n)

summary.discrete <-
  bind_rows(gender.demo.ql,
            race.demo.ql,
            ethnicity.demo.ql,
            ances.demo.ql,
            smoking.demo.ql,
            type.demo.ql,
            emerg.demo.ql, 
            death.demo.ql,
            surv30d.demo.ql,
            surv60d.demo.ql,
            diabetes.demo.ql,
            hypertension.demo.ql,
            arrythmia.demo.ql,
            obesity.demo.ql,
            copd.demo.ql
            ) %>%
  select(Survival.60.day.Group,Type,Group,n,Pct) %>%
  ungroup %>%
  select(-Pct) %>%
  pivot_wider(names_from = Survival.60.day.Group,values_from = n, values_fn = sum) %>%
  arrange(Type,Group) %>%
  replace(.=="NULL", NA) %>%
  mutate(No = case_when(is.na(No)~0,
                            !(is.na(No))~No)) %>%
  mutate(Yes = case_when(is.na(Yes)~0,
                            !(is.na(Yes))~Yes)) %>%
  rowwise %>%
  mutate(Pct=No/(No+Yes)*100) %>% #because want not survived
  mutate(Chisq.p = chisq.test(x=c(No,Yes),p=total.survival,rescale.p = T)$p.value) %>%
  mutate(Sig = case_when(Chisq.p < 0.01 ~ '**',
                         Chisq.p < 0.05 ~ '*'))

kable(summary.discrete, 
      caption=paste("Summary of discrete variables for bacterial pneumonia cases, stratified by 60 day survival.  Overall", round(total.survival[1]/(total.survival[2]+total.survival[1])*100,2),"% visited died at 60d"),
      digits=c(0,0,0,0,1,99,0))
```



Table: Summary of discrete variables for bacterial pneumonia cases, stratified by 60 day survival.  Overall 6.74 % visited died at 60d

|Type                      |Group                                      |  No|  Yes|   Pct|  Chisq.p|Sig |
|:-------------------------|:------------------------------------------|---:|----:|-----:|--------:|:---|
|60d Survival              |Surival Past 30 Days                       |  72|  846|   7.8| 1.83e-01|NA  |
|60d Survival              |Surival Past 60 Days                       |   0|  846|   0.0| 5.28e-15|**  |
|60d Survival              |Within 30 Days                             | 109|    0| 100.0| 0.00e+00|**  |
|60d Survival              |Within 60 Days                             | 181|    0| 100.0| 0.00e+00|**  |
|60d Survival              |NA                                         |   0| 3316|   0.0| 4.58e-54|**  |
|Ancestry                  |AFR                                        |   8|  106|   7.0| 9.06e-01|NA  |
|Ancestry                  |AMR                                        |   1|    7|  12.5| 5.16e-01|NA  |
|Ancestry                  |CSA                                        |   1|   12|   7.7| 8.91e-01|NA  |
|Ancestry                  |EAS                                        |   1|   10|   9.1| 7.56e-01|NA  |
|Ancestry                  |EUR                                        | 118| 1376|   7.9| 7.45e-02|NA  |
|Ancestry                  |WAS                                        |   0|   20|   0.0| 2.29e-01|NA  |
|Ancestry                  |NA                                         |  52|  973|   5.1| 3.32e-02|*   |
|Death                     |Alive                                      | 181|  846|  17.6| 5.52e-44|**  |
|Death                     |Deceased                                   |   0| 1658|   0.0| 6.83e-28|**  |
|Emergency Visit           |Yes                                        | 113| 1101|   9.3| 3.61e-04|**  |
|Emergency Visit           |NA                                         |  68| 1403|   4.6| 1.19e-03|**  |
|Ethnicity                 |Hispanic or Latino                         |   2|   64|   3.0| 2.29e-01|NA  |
|Ethnicity                 |Non-Hispanic or Latino                     | 174| 2393|   6.8| 9.40e-01|NA  |
|Ethnicity                 |Patient Refused                            |   1|   12|   7.7| 8.91e-01|NA  |
|Ethnicity                 |Unknown                                    |   4|   34|  10.5| 3.52e-01|NA  |
|Ethnicity                 |NA                                         |   0|    1|   0.0| 7.88e-01|NA  |
|Gender                    |F                                          |  71| 1198|   5.6| 1.03e-01|NA  |
|Gender                    |M                                          | 110| 1306|   7.8| 1.23e-01|NA  |
|Pneumonia Type            |Bacterial                                  | 181| 2504|   6.7| 1.00e+00|NA  |
|Prior COPD                |Yes                                        |  10|   73|  12.0| 5.38e-02|NA  |
|Prior COPD                |NA                                         | 171| 2431|   6.6| 7.31e-01|NA  |
|Prior Cardiac Arrhythmias |Yes                                        |  92|  819|  10.1| 5.30e-05|**  |
|Prior Cardiac Arrhythmias |NA                                         |  89| 1685|   5.0| 3.77e-03|**  |
|Prior Obesity             |Yes                                        |  36|  505|   6.7| 9.36e-01|NA  |
|Prior Obesity             |NA                                         | 145| 1999|   6.8| 9.68e-01|NA  |
|PriorDiabetes             |Yes                                        |  44|  482|   8.4| 1.37e-01|NA  |
|PriorDiabetes             |NA                                         | 137| 2022|   6.3| 4.63e-01|NA  |
|PriorHypertension         |Yes                                        |  80|  807|   9.0| 6.81e-03|**  |
|PriorHypertension         |NA                                         | 101| 1697|   5.6| 5.74e-02|NA  |
|Race                      |African American                           |  14|  233|   5.7| 5.01e-01|NA  |
|Race                      |American Indian                            |   0|   16|   0.0| 2.82e-01|NA  |
|Race                      |Asian                                      |   1|   37|   2.6| 3.12e-01|NA  |
|Race                      |Caucasian                                  | 164| 2154|   7.1| 5.21e-01|NA  |
|Race                      |Native Hawaiian and Other Pacific Islander |   1|    2|  33.3| 6.62e-02|NA  |
|Race                      |Other                                      |   1|   41|   2.4| 2.60e-01|NA  |
|Race                      |Patient Refused                            |   0|    5|   0.0| 5.48e-01|NA  |
|Race                      |Unknown                                    |   0|   10|   0.0| 3.95e-01|NA  |
|Race                      |NA                                         |   0|    6|   0.0| 5.10e-01|NA  |
|Smoking                   |Current                                    |   8|  158|   4.8| 3.23e-01|NA  |
|Smoking                   |Former                                     | 100|  966|   9.4| 5.87e-04|**  |
|Smoking                   |Never                                      |  67|  969|   6.5| 7.25e-01|NA  |
|Smoking                   |Unknown                                    |   1|   44|   2.2| 2.27e-01|NA  |
|Smoking                   |NA                                         |   5|  367|   1.3| 3.30e-05|**  |

# By ER Visit


``` r
combined.data <- 
  combined.data %>%
  mutate(EmergencyVisit.Group = case_when(EmergencyVisit==0 ~ "No",
                                    EmergencyVisit==1 ~ "Yes",
                                    is.na(EmergencyVisit) ~ "No",
                                    .default="No"))

quant.demo <- 
  combined.data %>%
  group_by(EmergencyVisit.Group) %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(mean = ~mean(.,na.rm=T),
                             sd = ~sd(.,na.rm=T),
                             #shapiro.p = ~shapiro.test(.)$p.value,
                             n = ~length(!(is.na(.)))))) %>%
  pivot_longer(cols=contains("_"),#all varaibles separated by underscore
               names_sep="_",names_to=c("Variable","Statistic")) %>%
  pivot_wider(names_from=Statistic,values_from=value) %>%
  arrange(Variable)

kable(quant.demo, caption="Summary of quantitative values")
```



Table: Summary of quantitative values

|EmergencyVisit.Group |Variable   |  mean|     sd|    n|
|:--------------------|:----------|-----:|------:|----:|
|No                   |AgeInYears | 56.71|  16.70| 1471|
|Yes                  |AgeInYears | 57.10|  17.22| 1214|
|No                   |BMI        | 29.12|   8.92| 1471|
|Yes                  |BMI        | 35.38| 198.94| 1214|
|No                   |MaxStay    |  9.29|  23.11| 1471|
|Yes                  |MaxStay    | 11.59|  17.10| 1214|

``` r
# wilcoxon tests, not normally distributed

quant.t.tests <-
  combined.data %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(Mann.Whitney=~wilcox.test(.~EmergencyVisit.Group)$p.value)))

kable(quant.t.tests,captionn="Mann-Whitney tests for ER visit",digits=c(99,99,99))
```



| AgeInYears_Mann.Whitney| BMI_Mann.Whitney| MaxStay_Mann.Whitney|
|-----------------------:|----------------:|--------------------:|
|                   0.521|            0.599|                    0|

``` r
ances.demo.ql <- 
  combined.data %>%
  group_by(MajorityAncestry,EmergencyVisit.Group) %>%
  mutate(Type="Ancestry") %>%
  rename("Group"="MajorityAncestry") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ancestry")

type.demo.ql <- 
  combined.data %>%
  group_by(Type,EmergencyVisit.Group) %>%
  rename("Group"="Type") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Pneumonia Type")

emerg.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit.Group) %>%
  rename("Group"="EmergencyVisit.Group") %>%
  count %>%
  mutate(Group=as.factor(Group)) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Emergency Visit") 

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
  group_by(GenderCode,EmergencyVisit.Group) %>%
  rename("Group"="GenderCode") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Gender")

race.demo.ql <- 
combined.data %>%
  group_by(RaceName,EmergencyVisit.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="RaceName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Race")

ethnicity.demo.ql <- 
combined.data %>%
  group_by(EthnicityName,EmergencyVisit.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="EthnicityName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ethnicity")

diabetes.demo.ql <- 
  combined.data %>%
  group_by(PriorDiabetes,EmergencyVisit.Group) %>%
  count %>%
  ungroup %>%
  rename("Group"="PriorDiabetes") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorDiabetes") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

smoking.demo.ql <- 
  combined.data %>%
  group_by(SmokingStatusMapped,EmergencyVisit.Group) %>%
  #mutate(Type="Smoking") %>%
  rename("Group"="SmokingStatusMapped") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Smoking") 

#update to hypertension first
hypertension.demo.ql <- 
  combined.data %>%
  group_by(PriorHypertension,EmergencyVisit.Group) %>%
  rename("Group"="PriorHypertension") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorHypertension") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(PriorCardiacArrhythmias,EmergencyVisit.Group) %>%
  rename("Group"="PriorCardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

obesity.demo.ql <- 
  combined.data %>%
  group_by(PriorObesity,EmergencyVisit.Group) %>%
  rename("Group"="PriorObesity") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Obesity") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

copd.demo.ql <- 
  combined.data %>%
  group_by(PriorCOPD,EmergencyVisit.Group) %>%
  rename("Group"="PriorCOPD") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior COPD") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

death.demo.ql <- 
  combined.data %>%
  group_by(is.na(DeID_DeathIndexDeceasedDate),EmergencyVisit.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Death")  %>%
  mutate(Group=case_when(Group==TRUE~"Deceased",
                         Group==FALSE~"Alive"))

surv30d.demo.ql <- 
  combined.data %>%
  group_by(Survival.30day,EmergencyVisit.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="30d Survival") 

surv60d.demo.ql <- 
  combined.data %>%
  group_by(Survival.60day,EmergencyVisit.Group) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

total.survival <- combined.data %>% group_by(EmergencyVisit.Group) %>% count() %>% pull(n)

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
            obesity.demo.ql,
            copd.demo.ql
            ) %>%
  select(EmergencyVisit.Group,Type,Group,n,Pct) %>%
  ungroup %>%
  select(-Pct) %>%
  pivot_wider(names_from = EmergencyVisit.Group,values_from = n, values_fn = sum) %>%
  arrange(Type,Group) %>%
  replace(.=="NULL", NA) %>%
  mutate(No = case_when(is.na(No)~0,
                            !(is.na(No))~No)) %>%
  mutate(Yes = case_when(is.na(Yes)~0,
                            !(is.na(Yes))~Yes)) %>%
  rowwise %>%
  mutate(Pct=Yes/(No+Yes)*100) %>%
  mutate(Chisq.p = chisq.test(x=c(No,Yes),p=total.survival,rescale.p = T)$p.value) %>%
  mutate(Sig = case_when(Chisq.p < 0.01 ~ '**',
                         Chisq.p < 0.05 ~ '*'))

kable(summary.discrete, 
      caption=paste("Summary of discrete variables for bacterial pneumonia cases, stratified by ER visit survival.  Overall", round(total.survival[2]/(total.survival[2]+total.survival[1])*100,2),"% visited ER"),
      digits=c(0,0,0,0,1,99,0))
```



Table: Summary of discrete variables for bacterial pneumonia cases, stratified by ER visit survival.  Overall 45.21 % visited ER

|Type                      |Group                                      |   No|  Yes|  Pct|  Chisq.p|Sig |
|:-------------------------|:------------------------------------------|----:|----:|----:|--------:|:---|
|30d Survival              |Surival Past 30 Days                       |  432|  486| 52.9| 2.55e-06|**  |
|30d Survival              |Within 30 Days                             |   36|   73| 67.0| 5.01e-06|**  |
|30d Survival              |NA                                         | 1003|  655| 39.5| 3.01e-06|**  |
|60d Survival              |Surival Past 60 Days                       |  400|  446| 52.7| 1.16e-05|**  |
|60d Survival              |Within 60 Days                             |   68|  113| 62.4| 3.26e-06|**  |
|60d Survival              |NA                                         | 1003|  655| 39.5| 3.01e-06|**  |
|Ancestry                  |AFR                                        |   50|   64| 56.1| 1.91e-02|*   |
|Ancestry                  |AMR                                        |    5|    3| 37.5| 6.61e-01|NA  |
|Ancestry                  |CSA                                        |    8|    5| 38.5| 6.25e-01|NA  |
|Ancestry                  |EAS                                        |    6|    5| 45.5| 9.87e-01|NA  |
|Ancestry                  |EUR                                        |  832|  662| 44.3| 4.83e-01|NA  |
|Ancestry                  |WAS                                        |   11|    9| 45.0| 9.85e-01|NA  |
|Ancestry                  |NA                                         |  559|  466| 45.5| 8.73e-01|NA  |
|Death                     |Alive                                      |  468|  559| 54.4| 2.95e-09|**  |
|Death                     |Deceased                                   | 1003|  655| 39.5| 3.01e-06|**  |
|Ethnicity                 |Hispanic or Latino                         |   38|   28| 42.4| 6.49e-01|NA  |
|Ethnicity                 |Non-Hispanic or Latino                     | 1397| 1170| 45.6| 7.11e-01|NA  |
|Ethnicity                 |Patient Refused                            |    7|    6| 46.2| 9.46e-01|NA  |
|Ethnicity                 |Unknown                                    |   28|   10| 26.3| 1.92e-02|*   |
|Ethnicity                 |NA                                         |    1|    0|  0.0| 3.64e-01|NA  |
|Gender                    |F                                          |  746|  523| 41.2| 4.19e-03|**  |
|Gender                    |M                                          |  725|  691| 48.8| 6.71e-03|**  |
|Pneumonia Type            |Bacterial                                  | 1471| 1214| 45.2| 1.00e+00|NA  |
|Prior COPD                |Yes                                        |   43|   40| 48.2| 5.86e-01|NA  |
|Prior COPD                |NA                                         | 1428| 1174| 45.1| 9.22e-01|NA  |
|Prior Cardiac Arrhythmias |Yes                                        |  469|  442| 48.5| 4.51e-02|*   |
|Prior Cardiac Arrhythmias |NA                                         | 1002|  772| 43.5| 1.51e-01|NA  |
|Prior Obesity             |Yes                                        |  291|  250| 46.2| 6.41e-01|NA  |
|Prior Obesity             |NA                                         | 1180|  964| 45.0| 8.15e-01|NA  |
|PriorDiabetes             |Yes                                        |  270|  256| 48.7| 1.11e-01|NA  |
|PriorDiabetes             |NA                                         | 1201|  958| 44.4| 4.32e-01|NA  |
|PriorHypertension         |Yes                                        |  480|  407| 45.9| 6.88e-01|NA  |
|PriorHypertension         |NA                                         |  991|  807| 44.9| 7.78e-01|NA  |
|Race                      |African American                           |  112|  135| 54.7| 2.87e-03|**  |
|Race                      |American Indian                            |    8|    8| 50.0| 7.01e-01|NA  |
|Race                      |Asian                                      |   24|   14| 36.8| 3.00e-01|NA  |
|Race                      |Caucasian                                  | 1289| 1029| 44.4| 4.26e-01|NA  |
|Race                      |Native Hawaiian and Other Pacific Islander |    1|    2| 66.7| 4.55e-01|NA  |
|Race                      |Other                                      |   24|   18| 42.9| 7.59e-01|NA  |
|Race                      |Patient Refused                            |    2|    3| 60.0| 5.07e-01|NA  |
|Race                      |Unknown                                    |    8|    2| 20.0| 1.09e-01|NA  |
|Race                      |NA                                         |    3|    3| 50.0| 8.14e-01|NA  |
|Smoking                   |Current                                    |   80|   86| 51.8| 8.79e-02|NA  |
|Smoking                   |Former                                     |  554|  512| 48.0| 6.47e-02|NA  |
|Smoking                   |Never                                      |  562|  474| 45.8| 7.28e-01|NA  |
|Smoking                   |Unknown                                    |   26|   19| 42.2| 6.87e-01|NA  |
|Smoking                   |NA                                         |  249|  123| 33.1| 2.50e-06|**  |

# By Longer than Exoected Stay

The median stay was 3.097.  We set the a longer than average stay to be **3 days**.


``` r
combined.data <- 
  combined.data %>%
  mutate(LongStay=case_when(MaxStay>=3~"Yes",
                                MaxStay<3~"No"))

quant.demo <- 
  combined.data %>%
  group_by(LongStay) %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(mean = ~mean(.,na.rm=T),
                             sd = ~sd(.,na.rm=T),
                             #shapiro.p = ~shapiro.test(.)$p.value,
                             n = ~length(!(is.na(.)))))) %>%
  pivot_longer(cols=2:10,
               names_sep="_",names_to=c("Variable","Statistic")) %>%
  pivot_wider(names_from=Statistic,values_from=value) %>%
  arrange(Variable)

kable(quant.demo, caption="Summary of quantitative values for above average length of stay")
```



Table: Summary of quantitative values for above average length of stay

|LongStay |Variable   |   mean|      sd|    n|
|:--------|:----------|------:|-------:|----:|
|No       |AgeInYears | 56.426|  17.255| 1310|
|Yes      |AgeInYears | 57.324|  16.626| 1375|
|No       |BMI        | 29.240|   7.635| 1310|
|Yes      |BMI        | 34.415| 184.705| 1375|
|No       |MaxStay    |  0.444|   0.827| 1310|
|Yes      |MaxStay    | 19.744|  25.488| 1375|

``` r
# wilcoxon tests, not normally distributed

quant.t.tests <-
  combined.data %>%
  summarize(across(.cols=c('AgeInYears','BMI'),
                   .fns=list(Mann.Whitney=~wilcox.test(.~LongStay)$p.value)))

kable(quant.t.tests,captionn="Mann-Whitney tests for ER visit",digits=c(99,99,99))
```



| AgeInYears_Mann.Whitney| BMI_Mann.Whitney|
|-----------------------:|----------------:|
|                    0.27|            0.261|

``` r
ances.demo.ql <- 
  combined.data %>%
  group_by(MajorityAncestry,LongStay) %>%
  mutate(Type="Ancestry") %>%
  rename("Group"="MajorityAncestry") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ancestry")

type.demo.ql <- 
  combined.data %>%
  group_by(Type,LongStay) %>%
  rename("Group"="Type") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Pneumonia Type")

emerg.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit.Group,LongStay) %>%
  rename("Group"="EmergencyVisit.Group") %>%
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
  group_by(GenderCode,LongStay) %>%
  rename("Group"="GenderCode") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Gender")

race.demo.ql <- 
combined.data %>%
  group_by(RaceName,LongStay) %>%
  count %>%
  ungroup %>%
  rename("Group"="RaceName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Race")

ethnicity.demo.ql <- 
combined.data %>%
  group_by(EthnicityName,LongStay) %>%
  count %>%
  ungroup %>%
  rename("Group"="EthnicityName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ethnicity")

diabetes.demo.ql <- 
  combined.data %>%
  group_by(PriorDiabetes,LongStay) %>%
  count %>%
  ungroup %>%
  rename("Group"="PriorDiabetes") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorDiabetes") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

smoking.demo.ql <- 
  combined.data %>%
  group_by(SmokingStatusMapped,LongStay) %>%
  #mutate(Type="Smoking") %>%
  rename("Group"="SmokingStatusMapped") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Smoking") 

#update to hypertension first
hypertension.demo.ql <- 
  combined.data %>%
  group_by(PriorHypertension,LongStay) %>%
  rename("Group"="PriorHypertension") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorHypertension") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(PriorCardiacArrhythmias,LongStay) %>%
  rename("Group"="PriorCardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

obesity.demo.ql <- 
  combined.data %>%
  group_by(PriorObesity,LongStay) %>%
  rename("Group"="PriorObesity") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Obesity") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

copd.demo.ql <- 
  combined.data %>%
  group_by(PriorCOPD,LongStay) %>%
  rename("Group"="PriorCOPD") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior COPD") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

death.demo.ql <- 
  combined.data %>%
  group_by(is.na(DeID_DeathIndexDeceasedDate),LongStay) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Death")  %>%
  mutate(Group=case_when(Group==TRUE~"Deceased",
                         Group==FALSE~"Alive"))

surv30d.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit.Group,LongStay) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="30d Survival") 

surv60d.demo.ql <- 
  combined.data %>%
  group_by(Survival.60day,LongStay) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

total.survival <- combined.data %>% group_by(LongStay) %>% count() %>% pull(n) 

summary.discrete <-
  bind_rows(gender.demo.ql,
            race.demo.ql,
            ethnicity.demo.ql,
            ances.demo.ql,
            smoking.demo.ql,
            type.demo.ql,
            emerg.demo.ql, 
            death.demo.ql,
            surv30d.demo.ql %>% mutate(Group=as.character(Group)),
            surv60d.demo.ql,
            diabetes.demo.ql,
            hypertension.demo.ql,
            arrythmia.demo.ql,
            obesity.demo.ql,
            copd.demo.ql
            ) %>%
  select(LongStay,Type,Group,n,Pct) %>%
  ungroup %>%
  select(-Pct) %>%
  pivot_wider(names_from = LongStay,values_from = n, values_fn = sum) %>%
  arrange(Type,Group) %>%
  replace(.=="NULL", NA) %>%
  mutate(No = case_when(is.na(No)~0,
                            !(is.na(No))~No)) %>%
  mutate(Yes = case_when(is.na(Yes)~0,
                            !(is.na(Yes))~Yes)) %>%
  rowwise %>%
  mutate(Pct=Yes/(No+Yes)*100) %>%
  filter(No+Yes>0) %>%
  mutate(Chisq.p = chisq.test(x=c(No,Yes),p=total.survival[1:2],rescale.p = T)$p.value) %>%
  mutate(Sig = case_when(Chisq.p < 0.01 ~ '**',
                         Chisq.p < 0.05 ~ '*'))

kable(summary.discrete, 
      caption="Summary of discrete variables for bacterial pneumonia cases, stratified by above average length of stay",
      digits=c(0,0,0,0,1,99,0))
```



Table: Summary of discrete variables for bacterial pneumonia cases, stratified by above average length of stay

|Type                      |Group                                      |   No|  Yes|   Pct|  Chisq.p|Sig |
|:-------------------------|:------------------------------------------|----:|----:|-----:|--------:|:---|
|30d Survival              |No                                         |  993|  478|  32.5| 9.17e-47|**  |
|30d Survival              |Yes                                        |  317|  897|  73.9| 2.76e-56|**  |
|60d Survival              |Surival Past 60 Days                       |  278|  568|  67.1| 1.88e-20|**  |
|60d Survival              |Within 60 Days                             |   26|  155|  85.6| 1.94e-20|**  |
|60d Survival              |NA                                         | 1006|  652|  39.3| 3.58e-22|**  |
|Ancestry                  |AFR                                        |   49|   65|  57.0| 2.15e-01|NA  |
|Ancestry                  |AMR                                        |    4|    4|  50.0| 9.45e-01|NA  |
|Ancestry                  |CSA                                        |    7|    6|  46.2| 7.15e-01|NA  |
|Ancestry                  |EAS                                        |    7|    4|  36.4| 3.25e-01|NA  |
|Ancestry                  |EUR                                        |  735|  759|  50.8| 7.53e-01|NA  |
|Ancestry                  |WAS                                        |   11|    9|  45.0| 5.78e-01|NA  |
|Ancestry                  |NA                                         |  497|  528|  51.5| 8.47e-01|NA  |
|Death                     |Alive                                      |  304|  723|  70.4| 8.79e-35|**  |
|Death                     |Deceased                                   | 1006|  652|  39.3| 3.58e-22|**  |
|Emergency Visit           |NA                                         | 1310| 1375|  51.2| 1.00e+00|NA  |
|Ethnicity                 |Hispanic or Latino                         |   38|   28|  42.4| 1.53e-01|NA  |
|Ethnicity                 |Non-Hispanic or Latino                     | 1242| 1325|  51.6| 6.81e-01|NA  |
|Ethnicity                 |Patient Refused                            |    9|    4|  30.8| 1.40e-01|NA  |
|Ethnicity                 |Unknown                                    |   20|   18|  47.4| 6.36e-01|NA  |
|Ethnicity                 |NA                                         |    1|    0|   0.0| 3.06e-01|NA  |
|Gender                    |F                                          |  716|  553|  43.6| 5.34e-08|**  |
|Gender                    |M                                          |  594|  822|  58.1| 2.61e-07|**  |
|Pneumonia Type            |Bacterial                                  | 1310| 1375|  51.2| 1.00e+00|NA  |
|Prior COPD                |Yes                                        |   32|   51|  61.4| 6.21e-02|NA  |
|Prior COPD                |NA                                         | 1278| 1324|  50.9| 7.39e-01|NA  |
|Prior Cardiac Arrhythmias |Yes                                        |  342|  569|  62.5| 1.10e-11|**  |
|Prior Cardiac Arrhythmias |NA                                         |  968|  806|  45.4| 1.13e-06|**  |
|Prior Obesity             |Yes                                        |  244|  297|  54.9| 8.61e-02|NA  |
|Prior Obesity             |NA                                         | 1066| 1078|  50.3| 3.89e-01|NA  |
|PriorDiabetes             |Yes                                        |  199|  327|  62.2| 4.97e-07|**  |
|PriorDiabetes             |NA                                         | 1111| 1048|  48.5| 1.31e-02|*   |
|PriorHypertension         |Yes                                        |  358|  529|  59.6| 5.11e-07|**  |
|PriorHypertension         |NA                                         |  952|  846|  47.1| 4.20e-04|**  |
|Race                      |African American                           |  102|  145|  58.7| 1.85e-02|*   |
|Race                      |American Indian                            |    7|    9|  56.2| 6.87e-01|NA  |
|Race                      |Asian                                      |   26|   12|  31.6| 1.55e-02|*   |
|Race                      |Caucasian                                  | 1142| 1176|  50.7| 6.46e-01|NA  |
|Race                      |Native Hawaiian and Other Pacific Islander |    1|    2|  66.7| 5.92e-01|NA  |
|Race                      |Other                                      |   24|   18|  42.9| 2.79e-01|NA  |
|Race                      |Patient Refused                            |    0|    5| 100.0| 2.91e-02|*   |
|Race                      |Unknown                                    |    5|    5|  50.0| 9.39e-01|NA  |
|Race                      |NA                                         |    3|    3|  50.0| 9.53e-01|NA  |
|Smoking                   |Current                                    |   78|   88|  53.0| 6.42e-01|NA  |
|Smoking                   |Former                                     |  457|  609|  57.1| 1.11e-04|**  |
|Smoking                   |Never                                      |  537|  499|  48.2| 5.00e-02|*   |
|Smoking                   |Unknown                                    |    5|   40|  88.9| 4.27e-07|**  |
|Smoking                   |NA                                         |  233|  139|  37.4| 9.18e-08|**  |



# By Need for Ventillation



``` r
procedure.file <- 'ProceduresComprehensive.csv'
procedure.data <- read_csv(procedure.file)

combined.data <- 
  combined.data %>%
  mutate(Ventillation=if_else(DeID_PatientID %in% procedure.data$DeID_PatientID,
                              "Yes",
                              "No"))

quant.demo <- 
  combined.data %>%
  group_by(Ventillation) %>%
  summarize(across(.cols=c('AgeInYears','BMI','MaxStay'),
                   .fns=list(mean = ~mean(.,na.rm=T),
                             sd = ~sd(.,na.rm=T),
                             #shapiro.p = ~shapiro.test(.)$p.value,
                             n = ~length(!(is.na(.)))))) %>%
  pivot_longer(cols=2:10,
               names_sep="_",names_to=c("Variable","Statistic")) %>%
  pivot_wider(names_from=Statistic,values_from=value) %>%
  arrange(Variable)

kable(quant.demo, caption="Summary of quantitative values for the need for ventillation")
```



Table: Summary of quantitative values for the need for ventillation

|Ventillation |Variable   |  mean|     sd|    n|
|:------------|:----------|-----:|------:|----:|
|No           |AgeInYears | 57.20|  17.18| 1894|
|Yes          |AgeInYears | 56.12|  16.32|  791|
|No           |BMI        | 28.99|   9.39| 1894|
|Yes          |BMI        | 38.51| 240.13|  791|
|No           |MaxStay    |  4.02|   7.53| 1894|
|Yes          |MaxStay    | 25.43|  31.43|  791|

``` r
# wilcoxon tests, not normally distributed

quant.t.tests <-
  combined.data %>%
  summarize(across(.cols=c('AgeInYears','BMI'),
                   .fns=list(Mann.Whitney=~wilcox.test(.~Ventillation)$p.value)))

kable(quant.t.tests,captionn="Mann-Whitney tests for need for ventillation",digits=c(99,99,99))
```



| AgeInYears_Mann.Whitney| BMI_Mann.Whitney|
|-----------------------:|----------------:|
|                  0.0529|           0.0256|

``` r
ances.demo.ql <- 
  combined.data %>%
  group_by(MajorityAncestry,Ventillation) %>%
  mutate(Type="Ancestry") %>%
  rename("Group"="MajorityAncestry") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ancestry")

type.demo.ql <- 
  combined.data %>%
  group_by(Type,Ventillation) %>%
  rename("Group"="Type") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Pneumonia Type")

emerg.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit.Group,Ventillation) %>%
  rename("Group"="EmergencyVisit.Group") %>%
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
  group_by(GenderCode,Ventillation) %>%
  rename("Group"="GenderCode") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Gender")

race.demo.ql <- 
combined.data %>%
  group_by(RaceName,Ventillation) %>%
  count %>%
  ungroup %>%
  rename("Group"="RaceName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Race")

ethnicity.demo.ql <- 
combined.data %>%
  group_by(EthnicityName,Ventillation) %>%
  count %>%
  ungroup %>%
  rename("Group"="EthnicityName") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Ethnicity")

diabetes.demo.ql <- 
  combined.data %>%
  group_by(PriorDiabetes,Ventillation) %>%
  count %>%
  ungroup %>%
  rename("Group"="PriorDiabetes") %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorDiabetes") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

smoking.demo.ql <- 
  combined.data %>%
  group_by(SmokingStatusMapped,Ventillation) %>%
  #mutate(Type="Smoking") %>%
  rename("Group"="SmokingStatusMapped") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Smoking") 

#update to hypertension first
hypertension.demo.ql <- 
  combined.data %>%
  group_by(PriorHypertension,Ventillation) %>%
  rename("Group"="PriorHypertension") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="PriorHypertension") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

arrythmia.demo.ql <- 
  combined.data %>%
  group_by(PriorCardiacArrhythmias,Ventillation) %>%
  rename("Group"="PriorCardiacArrhythmias") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Cardiac Arrhythmias") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

obesity.demo.ql <- 
  combined.data %>%
  group_by(PriorObesity,Ventillation) %>%
  rename("Group"="PriorObesity") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior Obesity") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

copd.demo.ql <- 
  combined.data %>%
  group_by(PriorCOPD,Ventillation) %>%
  rename("Group"="PriorCOPD") %>%
  count %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Prior COPD") %>%
  mutate(Group=case_when(Group==1~"Yes",
                         Group==2~"No"))

death.demo.ql <- 
  combined.data %>%
  group_by(is.na(DeID_DeathIndexDeceasedDate),Ventillation) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="Death")  %>%
  mutate(Group=case_when(Group==TRUE~"Deceased",
                         Group==FALSE~"Alive"))

surv30d.demo.ql <- 
  combined.data %>%
  group_by(EmergencyVisit.Group,Ventillation) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="30d Survival") 

surv60d.demo.ql <- 
  combined.data %>%
  group_by(Survival.60day,Ventillation) %>%
  count() %>%
  rename("Group"=1) %>%
  ungroup %>%
  mutate(Pct=n/sum(n)*100) %>%
  mutate(Type="60d Survival") 

total.survival <- combined.data %>% group_by(Ventillation) %>% count() %>% pull(n) 

summary.discrete <-
  bind_rows(gender.demo.ql,
            race.demo.ql,
            ethnicity.demo.ql,
            ances.demo.ql,
            smoking.demo.ql,
            type.demo.ql,
            emerg.demo.ql, 
            death.demo.ql,
            surv30d.demo.ql %>% mutate(Group=as.character(Group)),
            surv60d.demo.ql,
            diabetes.demo.ql,
            hypertension.demo.ql,
            arrythmia.demo.ql,
            obesity.demo.ql,
            copd.demo.ql
            ) %>%
  select(Ventillation,Type,Group,n,Pct) %>%
  ungroup %>%
  select(-Pct) %>%
  pivot_wider(names_from = Ventillation,values_from = n, values_fn = sum) %>%
  arrange(Type,Group) %>%
  replace(.=="NULL", NA) %>%
  mutate(No = case_when(is.na(No)~0,
                            !(is.na(No))~No)) %>%
  mutate(Yes = case_when(is.na(Yes)~0,
                            !(is.na(Yes))~Yes)) %>%
  rowwise %>%
  mutate(Pct=Yes/(No+Yes)*100) %>%
  filter(No+Yes>0) %>%
  mutate(Chisq.p = chisq.test(x=c(No,Yes),p=total.survival[1:2],rescale.p = T)$p.value) %>%
  mutate(Sig = case_when(Chisq.p < 0.01 ~ '**',
                         Chisq.p < 0.05 ~ '*'))

kable(summary.discrete, 
      caption=paste("Summary of discrete variables for bacterial pneumonia cases, stratified by ventillation status.  Overall", round(total.survival[2]/(total.survival[2]+total.survival[1])*100,2),"% required ventillation"),
      digits=c(0,0,0,0,1,99,0))
```



Table: Summary of discrete variables for bacterial pneumonia cases, stratified by ventillation status.  Overall 29.46 % required ventillation

|Type                      |Group                                      |   No| Yes|  Pct|  Chisq.p|Sig |
|:-------------------------|:------------------------------------------|----:|---:|----:|--------:|:---|
|30d Survival              |No                                         | 1106| 365| 24.8| 9.24e-05|**  |
|30d Survival              |Yes                                        |  788| 426| 35.1| 1.68e-05|**  |
|60d Survival              |Surival Past 60 Days                       |  502| 344| 40.7| 8.85e-13|**  |
|60d Survival              |Within 60 Days                             |   73| 108| 59.7| 4.87e-19|**  |
|60d Survival              |NA                                         | 1319| 339| 20.4| 8.20e-16|**  |
|Ancestry                  |AFR                                        |   77|  37| 32.5| 4.83e-01|NA  |
|Ancestry                  |AMR                                        |    5|   3| 37.5| 6.18e-01|NA  |
|Ancestry                  |CSA                                        |   10|   3| 23.1| 6.14e-01|NA  |
|Ancestry                  |EAS                                        |    9|   2| 18.2| 4.12e-01|NA  |
|Ancestry                  |EUR                                        | 1037| 457| 30.6| 3.38e-01|NA  |
|Ancestry                  |WAS                                        |   16|   4| 20.0| 3.53e-01|NA  |
|Ancestry                  |NA                                         |  740| 285| 27.8| 2.45e-01|NA  |
|Death                     |Alive                                      |  575| 452| 44.0| 1.46e-24|**  |
|Death                     |Deceased                                   | 1319| 339| 20.4| 8.20e-16|**  |
|Emergency Visit           |NA                                         | 1894| 791| 29.5| 1.00e+00|NA  |
|Ethnicity                 |Hispanic or Latino                         |   49|  17| 25.8| 5.09e-01|NA  |
|Ethnicity                 |Non-Hispanic or Latino                     | 1804| 763| 29.7| 7.70e-01|NA  |
|Ethnicity                 |Patient Refused                            |    9|   4| 30.8| 9.18e-01|NA  |
|Ethnicity                 |Unknown                                    |   31|   7| 18.4| 1.36e-01|NA  |
|Ethnicity                 |NA                                         |    1|   0|  0.0| 5.18e-01|NA  |
|Gender                    |F                                          |  989| 280| 22.1| 7.51e-09|**  |
|Gender                    |M                                          |  905| 511| 36.1| 4.48e-08|**  |
|Pneumonia Type            |Bacterial                                  | 1894| 791| 29.5| 1.00e+00|NA  |
|Prior COPD                |Yes                                        |   42|  41| 49.4| 6.76e-05|**  |
|Prior COPD                |NA                                         | 1852| 750| 28.8| 4.77e-01|NA  |
|Prior Cardiac Arrhythmias |Yes                                        |  542| 369| 40.5| 2.61e-13|**  |
|Prior Cardiac Arrhythmias |NA                                         | 1352| 422| 23.8| 1.60e-07|**  |
|Prior Obesity             |Yes                                        |  349| 192| 35.5| 2.09e-03|**  |
|Prior Obesity             |NA                                         | 1545| 599| 27.9| 1.22e-01|NA  |
|PriorDiabetes             |Yes                                        |  291| 235| 44.7| 1.92e-14|**  |
|PriorDiabetes             |NA                                         | 1603| 556| 25.8| 1.58e-04|**  |
|PriorHypertension         |Yes                                        |  536| 351| 39.6| 3.94e-11|**  |
|PriorHypertension         |NA                                         | 1358| 440| 24.5| 3.48e-06|**  |
|Race                      |African American                           |  164|  83| 33.6| 1.53e-01|NA  |
|Race                      |American Indian                            |   10|   6| 37.5| 4.81e-01|NA  |
|Race                      |Asian                                      |   31|   7| 18.4| 1.36e-01|NA  |
|Race                      |Caucasian                                  | 1642| 676| 29.2| 7.54e-01|NA  |
|Race                      |Native Hawaiian and Other Pacific Islander |    1|   2| 66.7| 1.57e-01|NA  |
|Race                      |Other                                      |   31|  11| 26.2| 6.42e-01|NA  |
|Race                      |Patient Refused                            |    3|   2| 40.0| 6.05e-01|NA  |
|Race                      |Unknown                                    |    7|   3| 30.0| 9.70e-01|NA  |
|Race                      |NA                                         |    5|   1| 16.7| 4.92e-01|NA  |
|Smoking                   |Current                                    |  106|  60| 36.1| 5.89e-02|NA  |
|Smoking                   |Former                                     |  720| 346| 32.5| 3.18e-02|*   |
|Smoking                   |Never                                      |  760| 276| 26.6| 4.65e-02|*   |
|Smoking                   |Unknown                                    |   10|  35| 77.8| 1.16e-12|**  |
|Smoking                   |NA                                         |  298|  74| 19.9| 5.17e-05|**  |


``` r
genetics_outfile <- '../Case_Control_After_Bacterial_Pneumonia.csv'

combined.data %>%
  rename('Age'='AgeInYears') %>%
  mutate(AgeOver65 = case_when(Age>=65~1,
                               Age<65~0)) %>%
  mutate(COPD.History = case_when(COPD==1~1,
                                  .default=0)) %>% 
  select(DeID_PatientID,
         Age,AgeOver65,GenderCode,BMI,
         RaceName,EthnicityName,
         SmokingStatusMapped,COPD.History,Diabetes,
         Survival.30day, Survival.60day, EmergencyVisit.Group, Ventillation,LongStay,
         SubType) %>% 
  write_csv(genetics_outfile)
```



# Session Information


``` r
sessionInfo()
```

```
## R version 4.4.3 (2025-02-28)
## Platform: x86_64-pc-linux-gnu
## Running under: Red Hat Enterprise Linux 8.10 (Ootpa)
## 
## Matrix products: default
## BLAS:   /sw/pkgs/arc/stacks/gcc/13.2.0/R/4.4.3/lib64/R/lib/libRblas.so 
## LAPACK: /sw/pkgs/arc/stacks/gcc/13.2.0/R/4.4.3/lib64/R/lib/libRlapack.so;  LAPACK version 3.12.0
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
## [1] lubridate_1.9.3 tidyr_1.3.1     dplyr_1.2.0     readr_2.1.5    
## [5] knitr_1.48     
## 
## loaded via a namespace (and not attached):
##  [1] bit_4.0.5         jsonlite_1.8.8    compiler_4.4.3    crayon_1.5.3     
##  [5] tidyselect_1.2.1  parallel_4.4.3    jquerylib_0.1.4   yaml_2.3.9       
##  [9] fastmap_1.2.0     R6_2.5.1          generics_0.1.3    tibble_3.2.1     
## [13] bslib_0.7.0       pillar_1.9.0      tzdb_0.4.0        rlang_1.1.7      
## [17] utf8_1.2.4        cachem_1.1.0      xfun_0.45         sass_0.4.9       
## [21] bit64_4.0.5       timechange_0.3.0  cli_3.6.3         withr_3.0.0      
## [25] magrittr_2.0.3    digest_0.6.36     vroom_1.6.5       hms_1.1.3        
## [29] lifecycle_1.0.5   vctrs_0.7.1       evaluate_0.24.0   glue_1.8.0       
## [33] fansi_1.0.6       rmarkdown_2.27    purrr_1.0.2       tools_4.4.3      
## [37] pkgconfig_2.0.3   htmltools_0.5.8.1
```
