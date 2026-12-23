---
title: "Identifying and cleaning the comorbidity data for pneumonia"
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

To analyse the subset of patients with viral or bacterial pneumonia.  This script is to generate data about comorbidities.  This script can be found in /nfs/turbo/precision-health/DataDirect/HUM00229632 - Genome-wide associations of bacteria/2026-02-08/cases and was most recently run on Wed Dec 23 14:47:34 2026.


``` r
library(knitr)
#figures made will go to directory called figures, will make them as both png and pdf files 
opts_chunk$set(fig.path='figures-cm/',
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
elixhauser.datafile <- 'ComorbiditiesElixhauserComprehensive.csv'
charlson.datafile <- 'ComorbiditiesCharlsonComprehensive.csv'
encounter.datafile <- 'EncounterAll.csv'
encounter.anthro.datafile <- 'EncounterAnthropometricsBMI.csv'
```

Combining demographic files


``` r
#need to know when the first diagnosis was so need encounter data
encounter.data <- read_csv(encounter.datafile) %>%
  mutate(EncounterDate = mdy_hm(DeID_AdmitDate))

#this contains 149329 NA for BMI 
encounter.anthro.data <- read_csv(encounter.anthro.datafile) 
  

encounter.combined.data <- left_join(encounter.data,encounter.anthro.data,
                                     by=c('DeID_PatientID','DeID_EncounterID')) %>%
  fill(BMI, .direction="downup") %>% 
  fill(HeightCM, .direction="downup") %>%
  fill(WeightKG, .direction="downup") %>% #filled down BMI, height and weight from previous entry (LOCF)
  ungroup()

cm.elix.data <- read_csv(elixhauser.datafile,na='-99') %>%
  left_join(encounter.combined.data,by=c('DeID_PatientID','DeID_EncounterID')) %>%
  filter(!is.na(EncounterDate)) %>% #remove enounters without dates
  arrange(EncounterDate) %>%
  ungroup() %>%
  group_by(DeID_PatientID) %>%
  summarize(CardiacArrhythmias = max(CardiacArrhythmias,na.rm=T),
            CardiacArrhythmiasFirst = first(EncounterDate[CardiacArrhythmias==1]),
            HypertensionComplicated = max(HypertensionComplicated,na.rm=T),
            HypertensionComplicatedFirst = first(EncounterDate[HypertensionComplicated==1]),
            HypertensionUncomplicated = max(HypertensionUncomplicated,na.rm=T),
            HypertensionUncomplicatedFirst = first(EncounterDate[HypertensionUncomplicated==1]),
            LiverDisease = max(LiverDisease,na.rm=T),
            LiverDiseaseFirst = first(EncounterDate[LiverDisease==1]),
            MetastaticCancer = max(MetastaticCancer, na.rm=T),
            MetastaticCancerFirst = first(MetastaticCancer[MetastaticCancer==1]),
            Obesity = max(Obesity,na.rm=T),
            ObesityFirst = first(EncounterDate[Obesity==1]),
            RenalFailure = max(RenalFailure,na.rm=T),
            RenalFailureFirst = first(EncounterDate[RenalFailure==1]))


charlson.raw <- read_csv(charlson.datafile,na="-99")

# Locate the total score column.  Its exact spelling has varied between
# DataDirect pulls ("Total Score", "TotalScore"), so match on the normalised
# name and fail loudly rather than silently picking up the wrong column.
charlson.score.col <-
  names(charlson.raw)[gsub("[^a-z0-9]", "", tolower(names(charlson.raw))) == "totalscore"]
stopifnot(length(charlson.score.col) == 1)

# Charlson total score at EVERY encounter, keyed by encounter.  combined_data.Rmd
# joins this on the encounter id to take the score at the index pneumonia
# admission, which is the definition used for cases throughout the manuscript:
# every case has a score on the admission day, and Charlson's components are
# chronic conditions, so that score is pre-existing history being recorded.
cm.charlson.by.encounter <-
  charlson.raw %>%
  select(DeID_PatientID, DeID_EncounterID,
         CharlsonTotalScore = all_of(charlson.score.col)) %>%
  mutate(CharlsonTotalScore = suppressWarnings(as.numeric(CharlsonTotalScore))) %>%
  filter(!is.na(DeID_PatientID), !is.na(DeID_EncounterID))

write_csv(cm.charlson.by.encounter, 'CharlsonByEncounter.csv')

cm.charlson.data <- charlson.raw %>%
  left_join(encounter.combined.data,by=c('DeID_PatientID','DeID_EncounterID')) %>%
  filter(!is.na(EncounterDate)) %>% #remove enounters without dates
  arrange(EncounterDate) %>%
  ungroup() %>%
  group_by(DeID_PatientID) %>%
  summarize(CerebrovascularDisease = max(CerebrovascularDisease,na.rm=T),
            CerebrovascularDiseaseFirst = first(EncounterDate[CerebrovascularDisease==1]),
            DiabetesWithChronicComplication = max(DiabetesWithChronicComplication,na.rm=T),
            DiabetesWithChronicComplicationFirst = first(EncounterDate[DiabetesWithChronicComplication==1]),
            DiabetesWithoutChronicComplication = max(DiabetesWithoutChronicComplication,na.rm=T),
            DiabetesWithoutChronicComplicationFirst = first(EncounterDate[DiabetesWithoutChronicComplication==1]))
```

# Separate Diagnoses

For COPD need to pull this information from the diagnosis summary file.


``` r
diagnosis.datafile <- 'DiagnosesComprehensiveAll.csv'
diagnosis.data <- read_csv(diagnosis.datafile) 

copd.diagnoses <- 
  diagnosis.data %>%
  filter(grepl("OBSTRUCTIVE", TermNameSource)) %>%
  left_join(encounter.combined.data, by=c("DeID_PatientID","DeID_EncounterID")) %>%
  arrange(EncounterDate) %>%
  distinct(DeID_PatientID,.keep_all = T) %>%
  mutate(COPD=1) %>%
  rename(COPDFirst=EncounterDate) %>%
  select(DeID_PatientID, COPD, COPDFirst)

#Heart failure: ICD9 428/ICD10 150, used 428.x and I50.x
hf.diagnoses <- 
  diagnosis.data %>%
  filter(grepl("^(428\\.|I50\\.)", TermCodeSource)) %>%
  left_join(encounter.combined.data, by=c("DeID_PatientID","DeID_EncounterID")) %>%
  arrange(EncounterDate) %>%
  distinct(DeID_PatientID,.keep_all = T) %>%
  mutate(HeartFailure=1) %>%
  rename(HeartFailureFirst=EncounterDate) %>%
  select(DeID_PatientID, HeartFailure, HeartFailureFirst)

#Chronic kidney disease: ICD9 585 /ICD10 N18, used 585.x and N18.x
ckd.diagnoses <- 
  diagnosis.data %>%
  filter(grepl("^(585\\.|N18\\.)", TermCodeSource)) %>%
  left_join(encounter.combined.data, by=c("DeID_PatientID","DeID_EncounterID")) %>%
  arrange(EncounterDate) %>%
  distinct(DeID_PatientID,.keep_all = T) %>%
  mutate(CKD=1) %>%
  rename(CKDFirst=EncounterDate) %>%
  select(DeID_PatientID, CKD, CKDFirst)

#Dysphagia: ICD9 787.2/ICD10 R13.1 (cause of aspiration pneumonia) used 787.2x and R13.1x
dysphagia.diagnoses <- 
  diagnosis.data %>%
  filter(grepl("^(787\\.2|R13\\.1)", TermCodeSource)) %>%
  left_join(encounter.combined.data, by=c("DeID_PatientID","DeID_EncounterID")) %>%
  arrange(EncounterDate) %>%
  distinct(DeID_PatientID,.keep_all = T) %>%
  mutate(Dysphagia=1) %>%
  rename(DysphagiaFirst=EncounterDate) %>%
  select(DeID_PatientID, Dysphagia, DysphagiaFirst)
```


# Combining


``` r
combined.data <-
  full_join(cm.charlson.data,cm.elix.data,by="DeID_PatientID") %>%
  left_join(copd.diagnoses,by="DeID_PatientID") %>%
  left_join(hf.diagnoses,by="DeID_PatientID") %>%
  left_join(ckd.diagnoses,by="DeID_PatientID") %>%
  left_join(dysphagia.diagnoses,by="DeID_PatientID")

comorbidities.filename <- 'Comorbidities_clean.csv'
write_csv(combined.data, comorbidities.filename)
```



Wrote this out to Comorbidities_clean.csv.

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
## [1] lubridate_1.9.5 tidyr_1.3.2     dplyr_1.2.1     readr_2.2.0    
## [5] knitr_1.51     
## 
## loaded via a namespace (and not attached):
##  [1] bit_4.6.0         jsonlite_2.0.0    compiler_4.6.0    crayon_1.5.3     
##  [5] tidyselect_1.2.1  parallel_4.6.0    jquerylib_0.1.4   yaml_2.3.12      
##  [9] fastmap_1.2.0     R6_2.6.1          generics_0.1.4    tibble_3.3.1     
## [13] bslib_0.11.0      pillar_1.11.1     tzdb_0.5.0        rlang_1.3.0      
## [17] cachem_1.1.0      xfun_0.63         sass_0.4.10       bit64_4.8.2      
## [21] otel_0.2.0        timechange_0.4.0  cli_3.6.6         withr_3.0.3      
## [25] magrittr_2.0.5    digest_0.6.39     vroom_1.7.1       rstudioapi_0.19.0
## [29] hms_1.1.4         lifecycle_1.0.5   vctrs_0.7.3       evaluate_1.0.5   
## [33] glue_1.8.1        rmarkdown_2.31    purrr_1.2.2       tools_4.6.0      
## [37] pkgconfig_2.0.3   htmltools_0.5.9
```
