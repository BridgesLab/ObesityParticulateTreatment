## Data Pull 

Needed two separate data pulls, one for control one for pneumonia cases.  Both start with 5,529,222 patients, of which 111,200 are MGI participants.  Both were pulled using the datadirect tool.  This was most recently done on 2026-02-08

### All Patients (Controls)

- The control pull excluded patients with any (viral or bacterial) pneumonia diagnosis (14,525), leaving **96,675 patients** (111,200 - 14,525 = 96,675; confirmed by the read-in of `controls/DatasetComplete.csv`)
- No further exclusions occur in the control cleaning pipeline (`cleaning_demographics.Rmd` -> `cleaning_comorbidities.Rmd` -> `combined_data.Rmd`); these are joins and derived variables only

### Pneumonia Patients (Cases)

- **2,685 patients** with bacterial pneumonia, identified by phecodes 480.1, 480.11, 480.12 and 480.13 (70 ICD codes) in `cases/index_cases.Rmd`
- These came from 7,782 qualifying encounters, grouped into visits with a 14-day gap rule and then deduplicated to the first (index) admission per patient
- Subtypes among the 2,685: Pneumococcal 976, Pseudomonas 351, Klebsiella 282, MRSA 206, unspecified 1,545

### Participant Flow (Figure 1, CONSORT)

Genotype exclusion, applied in `controls/summary_demographics_bacterial_case_control.Rmd` before matching.  `Q223R.txt` contains 88,971 genotyped MGI participants:

| Arm | Before genotype filter | Excluded (no *LEPR* Q223R genotype) | After |
|:----|-----------------------:|------------------------------------:|------:|
| Cases | 2,685 | 394 | 2,291 |
| Controls | 96,675 | 19,792 | 76,883 |
| Total | 99,360 | 20,186 | 79,174 |

The genotyped case-control set is written out to `Case_Control_Pneumonia_Incidence.csv`, which is the input to `propensity_matching.qmd`.

Propensity matching (`propensity_matching.qmd`).  Eligibility requires non-missing BMI between 10 and 100, finite age, and non-missing sex and race/ethnicity.  Matching is Mahalanobis nearest-neighbour on BMI and age, exact on sex and race/ethnicity, at a 3:1 ratio:

| Step | Cases | Controls |
|:-----|------:|---------:|
| Identified (genotyped, in `Case_Control_Pneumonia_Incidence.csv`) | 2,291 | 76,883 |
| Excluded: missing or implausible BMI | 275 | 23 |
| Excluded: other missing matching covariates | 0 | 0 |
| Eligible for matching | 2,016 | 76,860 |
| Not selected by matching | 0 | 70,812 |
| **In final analytic sample** | **2,016** | **6,048** |

Race/ethnicity is constructed with a `.default = "Other"` fallback so it is never missing, and no participant in either arm is missing sex or age.  BMI is therefore the only criterion that excludes anyone.

Both matching variants (continuous age, and exact matching on age band) give 2,016 cases and 6,048 controls with no cases lost, so the choice does not change Figure 1.

`propensity_matching.qmd` writes the eligible set to `EligibleForMatching.csv` (patient ID and case/control status).  `demographic-summary.qmd` reads it to define the Controls column of Table 1, so that column is the matching pool of **76,860**, not all 76,883 genotyped controls: a control with no usable BMI had nothing to match on and could never have been selected.  The BMI bounds are declared once in each script as `bmi.min` / `bmi.max` and must be kept in step; before this they differed (10-100 in the matching script, 7-120 in the summary), which is why the two previously disagreed by three patients.

### Differential BMI missingness

The BMI exclusion is strongly asymmetric: **12.0% of cases (275/2,291) versus 0.03% of controls (23/76,883)**.  This is structural rather than random:

- Controls use `LastBMI`, the most recent recorded value, so nearly every control has one.  The 23 exclusions are almost certainly sentinel/data-entry values rather than borderline ones; the pre-filter control BMI standard deviation is 132 against a mean of 30, which requires values in the thousands.
- Cases use BMI at the index pneumonia encounter, with a nearest-encounter backfill in `cases/index_cases.Rmd`, and 275 still have no usable value.

Because obesity is the exposure, missingness concentrated in the exposure variable and differential by case status is worth a limitations statement, and possibly a sensitivity analysis comparing the 275 excluded cases with the 2,016 retained.


### Charlson comorbidity score

Cases take the score recorded **at the index pneumonia admission**; controls take the **last score on record**, since they have no index date.

The case rule is index-always, not prior-preferred.  The score is the last one within `EncounterDate <= IndexDate`, and the index admission itself always carries a Charlson row, so the day-0 score always wins: all 2,016 cases are scored at day 0 and none from an earlier encounter.  Diagnostics during analysis established that 934 of the 2,016 do have a genuine pre-index score, so prior-preferred was a real option and was considered.  It was rejected in favour of a single uniform rule.

The trade-off, which belongs in the limitations:

- **For it.** Complete ascertainment.  Restricting to scores recorded strictly before the index date leaves 1,082 of 2,016 cases (53.7%) with no score at all, because most cases have no prior encounter carrying one.
- **Against it.** A score recorded at the pneumonia admission can incorporate diagnoses made *during* that admission, so it is not cleanly a measure of pre-existing burden.  The two arms are also not symmetric in time: a control's score may come from any date, a case's is pinned to the index admission.

Resulting Table 1 values: **6.1 (4.3)** for cases, **3.5 (3.6)** for matched controls, **3.3 (3.6)** for all controls, p<0.001.  Under the prior-only rule the case figure was 6.3 (4.4), computed on the 934 cases with a prior score.


## ICD Codes

Diabetes: ICD9 CM 250/ICD10-CM-E10 and E11.  All ICD9 are 250.x, type II or type I specified.  ICD10 E10 is Type I, E11 is Type II
Obesity: ICD9 278/ICD10 CM E66 - used Elixhauser
COPD: ICD9 496/ICD-10 J44, only 492
Heart failure: ICD9 428/ICD10 150, used 428.x and I50.x
Chronic kidney disease: ICD9 585 /ICD10 N18, used 585.x and N18.x
Chronic liver disease: ICD9 571/ICD10 K70-K77 used 571.x, also in Charlson as MildLiverDisease or ModerateSevereLiverDisease or in Elixhauser as LiverDisease
Dysphagia: ICD9 787.2/ICD10 R13.1 (cause of aspiration pneumonia) used 787.2x and R13.1x
Active malignancy:ICD9 40-208/ICD10-C00-C96 (leave out if too complicated)

### Pneumonia diagnosis filter

02.22 or A21.2 or A20.2 or A22.1 or A31.0 or A01.03 or A37.81 or A43.0 or A37.91 or A48.1 or A54.84 or A37.11 or A37.01 or B01.2 or B05.2 or A52.72 or A50.04 or B25.0 or B06.81 or B37.1 or B38.0 or B38.2 or B38.1 or B39.0 or B39.2 or B58.3 or B39.1 or B59 or J09.X1 or B77.81 or J10.00 or J10.08 or J10.01 or J11.00 or J11.08 or J12.0 or J12.2 or J12.1 or J12.81 or J12.3 or J12.82 or J12.89 or J12.9 or J15.1 or J15.20 or J15.0 or J13 or J14 or J15.212 or J15.211 or J15.3 or J15.29 or J15.5 or J15.8 or J15.4 or J15.7 or J15.6 or J15.9 or J16.0 or J16.8 or J18.0 or J18.8 or J17 or J18.1 or J85.1 or J95.851 or J18.9 or 003.22 or 020.3 or 020.4 or 020.5 or 021.2 or 022.1 or 031.0 or 039.1 or 052.1 or 055.1 or 073.0 or 083.0 or 112.4 or 114.0 or 114.4 or 115.05 or 115.95 or 130.4 or 114.5 or 136.3 or 115.15 or 480.0 or 480.9 or 481 or 480.3 or 480.8 or 480.1 or 480.2 or 482.0 or 482.1 or 482.2 or 482.3 or 482.32 or 482.31 or 482.30 or 482.39 or 482.4 or 482.41 or 482.40 or 482.49 or 482.8 or 482.81 or 482.82 or 482.83 or 482.84 or 482.89 or 482.9 or 483 or 483.0 or 483.1 or 484.5 or 484.1 or 484.3 or 484.6 or 483.8 or 484.7 or 484.8 or 485 or 486 or 513.0 or 517.1

Decided to not include these in the bacterial pneumonia pull as they may or may not be bacterial
J18.0 - Bronchopneumonia, unspecified organism (can be bacterial)
J18.8 - Other pneumonia, unspecified organism (can be bacterial)
J18.9 - Pneumonia, unspecified organism (can be bacterial)
485 - Bronchopneumonia, organism unspecified (often bacterial)
486 - Pneumonia, organism unspecified (often bacterial)