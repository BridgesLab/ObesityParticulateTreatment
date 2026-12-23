---
title: "Combining data for control patients"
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

To analyse the subset of patients *without* viral or bacterial pneumonia.   This script combines the cleaned datasets and writes out a complete datafile for analyses.  This script can be found in /nfs/turbo/precision-health/DataDirect/HUM00229632 - Genome-wide associations of bacteria/2026-02-08/controls and was most recently run on Wed Dec 23 15:13:01 2026.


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
comorbiditites.datafile <- 'Comorbidities_clean.csv'
demographic.datafile <- 'DemographicDataClean.csv'
```

Combining  files


``` r
cm.data <- read_csv(comorbiditites.datafile)
demographic.data <- read_csv(demographic.datafile)

combined.data <-
  left_join(demographic.data,cm.data,by="DeID_PatientID") %>%
  mutate(DiabetesFirst = ifelse(DiabetesWithChronicComplicationFirst==1|DiabetesWithoutChronicComplicationFirst==1,1,0)) %>%
  mutate(HypertensionFirst = ifelse(HypertensionComplicatedFirst==1|HypertensionUncomplicatedFirst==1,1,0)) %>%
  mutate(Diabetes = ifelse(DiabetesWithChronicComplication==1|DiabetesWithoutChronicComplication==1,1,0)) %>%
  mutate(Hypertension = ifelse(HypertensionComplicated==1|HypertensionUncomplicated==1,1,0)) 

complete.filename <- 'DatasetComplete.csv'
write_csv(combined.data, complete.filename)
```


Wrote this out to DatasetComplete.csv.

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
## [21] otel_0.2.0        timechange_0.4.0  cli_3.6.6         magrittr_2.0.5   
## [25] digest_0.6.39     vroom_1.7.1       rstudioapi_0.19.0 hms_1.1.4        
## [29] lifecycle_1.0.5   vctrs_0.7.3       evaluate_1.0.5    glue_1.8.1       
## [33] rmarkdown_2.31    purrr_1.2.2       tools_4.6.0       pkgconfig_2.0.3  
## [37] htmltools_0.5.9
```
