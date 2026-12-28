---
title: "CURB-65 Severity by LEPR Q223R Genotype"
author: "Dave Bridges"
date: "2026-09-18"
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
    fig-path: "figures/"
    dev: ["png", "pdf"]
    dpi: 300
    dev.args:
      png:
        type: "cairo-png"
      pdf:
        family: "sans"
---


::: {.cell}

:::


## Purpose

To ask whether severity of bacterial pneumonia at presentation, measured by a
pre-generated CURB-65 score, differs by *LEPR* Q223R genotype, and whether any
such difference survives stepwise adjustment for age, race/ethnicity and
smoking status.  This script can be found in /nfs/turbo/precision-health/DataDirect/HUM00229632 - Genome-wide associations of bacteria/2026-02-08 and was most recently
run on Mon Sep 21 07:48:53 2026.

## Data Entry

Three input files are combined on the de-identified patient identifier:

- the CURB-65 scores (the first two rows of this file are header junk and are skipped)
- the case-level summary of bacterial pneumonia cases
- the Q223R genotypes, coded as the count of the minor (223R) allele


::: {.cell}

```{.r .cell-code}
library(readr)
library(janitor)

curb.datafile     <- 'HPI12724_Pneumonia_scores CURB-65.csv'
case.datafile     <- 'Case_Control_After_Bacterial_Pneumonia.csv'
genotype.datafile <- 'Q223R.txt'

# If a patient contributes more than one scored encounter, which score to keep.
# One of "max" (worst severity), "min", "first" or "mean".
score.reduction <- "max"

# TRUE uses the collapsed RaceEthnicity variable used in the other scripts;
# FALSE adjusts for RaceName and EthnicityName as separate terms.
use.collapsed.race <- TRUE

# helper: pull a column by name, ignoring case and punctuation
pick_col <- function(df, target) {
  norm <- function(x) tolower(gsub("[^a-z0-9]", "", tolower(x)))
  hit <- names(df)[norm(names(df)) == norm(target)]
  if (length(hit) == 0) stop(paste0("Could not find a column matching '", target, "'"))
  hit[1]
}

curb.raw <- read_csv(curb.datafile, skip = 2, show_col_types = FALSE)

curb.data <-
  curb.raw %>%
  rename(DeID_PatientID = all_of(pick_col(curb.raw, "deid_patientid")),
         CURB65         = all_of(pick_col(curb.raw, "score"))) %>%
  select(DeID_PatientID, CURB65) %>%
  mutate(CURB65 = suppressWarnings(as.numeric(CURB65))) %>%
  filter(!is.na(DeID_PatientID), !is.na(CURB65))

n.curb.rows     <- nrow(curb.data)
n.curb.patients <- n_distinct(curb.data$DeID_PatientID)

# collapse to one score per patient
curb.patient <-
  curb.data %>%
  group_by(DeID_PatientID) %>%
  summarise(CURB65 = switch(score.reduction,
                            max   = max(CURB65, na.rm = TRUE),
                            min   = min(CURB65, na.rm = TRUE),
                            mean  = round(mean(CURB65, na.rm = TRUE)),
                            first = first(CURB65)),
            n.scores = n(),
            .groups = "drop")

case.data <- read_csv(case.datafile, show_col_types = FALSE)
genotype.data <- read_tsv(genotype.datafile, show_col_types = FALSE) %>%
  rename(Q223R = all_of(pick_col(., "Q223R"))) %>%
  select(DeID_PatientID, Q223R) %>%
  filter(Q223R %in% c(0, 1, 2))

combined.data <-
  case.data %>%
  inner_join(curb.patient, by = "DeID_PatientID") %>%
  inner_join(genotype.data, by = "DeID_PatientID") %>%
  mutate(RaceEthnicity = case_when(RaceName == "African American" ~ "Black",
                                   RaceName == "Caucasian" ~ "White",
                                   RaceName == "Asian" ~ "Asian",
                                   EthnicityName == "Hispanic or Latino" ~ "Hispanic or Latino",
                                   is.na(RaceName) ~ "Other",
                                   is.na(EthnicityName) ~ "Other",
                                   .default = "Other")) %>%
  mutate(RaceEthnicity = fct_relevel(factor(RaceEthnicity), "White"),
         SmokingStatusMapped = fct_infreq(factor(SmokingStatusMapped)),
         GenderCode = factor(GenderCode),
         BMI = case_when(BMI > 120 ~ NA_real_,
                         BMI < 7 ~ NA_real_,
                         .default = BMI)) %>%
  mutate(Genotype   = factor(Q223R, levels = c(0, 1, 2),
                             labels = c("QQ (0)", "QR (1)", "RR (2)")),
         CURB65.ord = factor(CURB65, levels = sort(unique(CURB65)), ordered = TRUE),
         Severe     = if_else(CURB65 >= 3, 1L, 0L))
```
:::


Loaded 2434 CURB-65 rows on 2434 distinct patients from
HPI12724_Pneumonia_scores CURB-65.csv (most recently updated
2026-09-18).
Where a patient had more than one scored encounter
(0 patients) the **max** score was
retained.


::: {.cell}

```{.r .cell-code}
tibble(
  Step = c("Bacterial pneumonia cases",
           "With a CURB-65 score",
           "With a CURB-65 score and a Q223R genotype"),
  N = c(nrow(case.data),
        case.data %>% inner_join(curb.patient, by = "DeID_PatientID") %>% nrow(),
        nrow(combined.data))
) |> kable(caption = "Cohort assembly")
```

::: {.cell-output-display}


Table: Cohort assembly

|Step                                      |    N|
|:-----------------------------------------|----:|
|Bacterial pneumonia cases                 | 2685|
|With a CURB-65 score                      | 2434|
|With a CURB-65 score and a Q223R genotype | 2112|


:::
:::


The analytic sample is 2112 genotyped bacterial pneumonia
cases with a CURB-65 score.

## Descriptive Statistics

### Genotype distribution


::: {.cell}

```{.r .cell-code}
geno.counts <- combined.data %>% count(Genotype)

maf <- with(combined.data, sum(Q223R) / (2 * length(Q223R)))

# Hardy-Weinberg equilibrium (exact chi-squared on observed vs expected counts)
obs <- c(sum(combined.data$Q223R == 0),
         sum(combined.data$Q223R == 1),
         sum(combined.data$Q223R == 2))
n.geno <- sum(obs)
exp.hwe <- n.geno * c((1 - maf)^2, 2 * maf * (1 - maf), maf^2)
hwe.chisq <- sum((obs - exp.hwe)^2 / exp.hwe)
hwe.p <- pchisq(hwe.chisq, df = 1, lower.tail = FALSE)

geno.counts %>%
  mutate(Pct = n / sum(n) * 100,
         Expected.HWE = exp.hwe) %>%
  kable(caption = "Q223R genotype counts", digits = c(0, 0, 1, 1))
```

::: {.cell-output-display}


Table: Q223R genotype counts

|Genotype |    n|  Pct| Expected.HWE|
|:--------|----:|----:|------------:|
|QQ (0)   |  591| 28.0|          571|
|QR (1)   | 1015| 48.1|         1054|
|RR (2)   |  506| 24.0|          486|


:::
:::


The 223R allele frequency was 0.48.  Genotypes were
 consistent with Hardy-Weinberg
equilibrium (p = 0.0868); note that a
departure here is expected to some degree because this is a case-only, ancestrally
mixed sample.

### CURB-65 by genotype


::: {.cell}

```{.r .cell-code}
tabyl(combined.data, CURB65, Genotype) %>%
  adorn_percentages("col") %>%
  adorn_pct_formatting(digits = 1) %>%
  adorn_ns(position = "front") %>%
  adorn_title("combined") %>%
  kable(caption = "CURB-65 score distribution by Q223R genotype")
```

::: {.cell-output-display}


Table: CURB-65 score distribution by Q223R genotype

| CURB65/Genotype|QQ (0)      |QR (1)      |RR (2)      |
|---------------:|:-----------|:-----------|:-----------|
|               0|170 (28.8%) |340 (33.5%) |152 (30.0%) |
|               1|186 (31.5%) |339 (33.4%) |157 (31.0%) |
|               2|105 (17.8%) |144 (14.2%) |96 (19.0%)  |
|               3|65 (11.0%)  |116 (11.4%) |55 (10.9%)  |
|               4|47  (8.0%)  |57  (5.6%)  |34  (6.7%)  |
|               5|16  (2.7%)  |14  (1.4%)  |10  (2.0%)  |
|               6|2  (0.3%)   |5  (0.5%)   |2  (0.4%)   |


:::

```{.r .cell-code}
curb.summary <-
  combined.data %>%
  group_by(Genotype) %>%
  summarise(n = n(),
            Mean = mean(CURB65),
            SD = sd(CURB65),
            SE = se(CURB65),
            Median = median(CURB65),
            Pct.Severe = mean(Severe) * 100,
            .groups = "drop")

curb.summary %>%
  kable(caption = "CURB-65 score by genotype (severe defined as score of 3 or more)",
        digits = c(0, 0, 2, 2, 3, 1, 1))
```

::: {.cell-output-display}


Table: CURB-65 score by genotype (severe defined as score of 3 or more)

|Genotype |    n| Mean|   SD|    SE| Median| Pct.Severe|
|:--------|----:|----:|----:|-----:|------:|----------:|
|QQ (0)   |  591| 1.47| 1.38| 0.057|      1|       22.0|
|QR (1)   | 1015| 1.28| 1.31| 0.041|      1|       18.9|
|RR (2)   |  506| 1.41| 1.34| 0.059|      1|       20.0|


:::
:::



::: {.cell}

```{.r .cell-code}
library(ggplot2)

combined.data %>%
  count(Genotype, CURB65) %>%
  group_by(Genotype) %>%
  mutate(Pct = n / sum(n) * 100) %>%
  ungroup %>%
  ggplot(aes(x = Genotype, y = Pct, fill = factor(CURB65))) +
  geom_col(colour = "black", linewidth = 0.2) +
  scale_fill_grey(start = 0.95, end = 0.15) +
  labs(x = "Q223R genotype", y = "Percent of patients", fill = "CURB-65") +
  theme_classic(base_size = 16)
```

::: {.cell-output-display}
![Distribution of CURB-65 scores within each Q223R genotype](figures/curb-distribution-plot-1.png){width=2100}
:::
:::



::: {.cell}

```{.r .cell-code}
curb.summary %>%
  ggplot(aes(x = Genotype, y = Mean)) +
  geom_col(fill = color_scheme[1]) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE), width = 0.25) +
  labs(x = "Q223R genotype", y = "Mean CURB-65 score") +
  theme_classic(base_size = 16)
```

::: {.cell-output-display}
![Mean CURB-65 score by genotype, error bars are standard errors](figures/curb-mean-plot-1.png){width=2100}
:::
:::


## Primary Analysis

The primary model is a proportional-odds ordinal logistic regression of the
CURB-65 score on genotype.  Genotype is tested two ways:

- **Genotypic**: genotype as a three-level factor, tested against the null by a
  2 degree-of-freedom likelihood ratio test.  This is the omnibus "do the
  genotypes differ" test and makes no assumption about the mode of inheritance.
- **Additive**: allele count as a single numeric term, a 1 degree-of-freedom
  trend test, which is more powerful if the effect really is per-allele.


::: {.cell}

```{.r .cell-code}
library(MASS, exclude = c("select"))
library(broom)

# Wald summary for a polr fit
tidy_polr <- function(model) {
  ct <- coef(summary(model))
  keep <- rownames(ct) %in% names(coef(model))
  ci <- suppressMessages(confint.default(model))
  tibble(term = rownames(ct)[keep],
         estimate = ct[keep, "Value"],
         std.error = ct[keep, "Std. Error"],
         OR = exp(ct[keep, "Value"]),
         conf.low = exp(ci[rownames(ct)[keep], 1]),
         conf.high = exp(ci[rownames(ct)[keep], 2]),
         p.value = 2 * pnorm(-abs(ct[keep, "t value"])))
}

# Fit a polr from a right-hand side built as a string.
# The formula is inlined into the stored call and the data is kept in the
# formula environment, so model.frame() and update() still work on the fit once
# this function has returned.  The Brant test below is the one exception, since
# it re-evaluates the call in its own caller's frame, so it gets a fresh fit
# with a literal formula.
fit_polr <- function(rhs, data) {
  env <- new.env(parent = parent.frame())
  assign(".polr.data", data, envir = env)
  f <- as.formula(paste("CURB65.ord ~", rhs), env = env)
  eval(bquote(polr(.(f), data = .polr.data, Hess = TRUE)), envir = env)
}

# Likelihood ratio test of a genotype term, given a set of adjustment covariates
lrt_polr <- function(geno.term, covars, data) {
  rhs.null <- if (length(covars) == 0) "1" else paste(covars, collapse = " + ")
  rhs.full <- paste(c(geno.term, covars), collapse = " + ")
  m0 <- fit_polr(rhs.null, data)
  m1 <- fit_polr(rhs.full, data)
  tab <- anova(m0, m1)
  list(null = m0,
       full = m1,
       df = tab[[grep("^ *Df$", names(tab))]][2],
       lr = tab[[grep("LR stat", names(tab))]][2],
       p = tab[[grep("Pr\\(Chi\\)", names(tab))]][2],
       n = nrow(m1$fitted.values))
}
```
:::



::: {.cell}

```{.r .cell-code}
genotypic.unadj <- lrt_polr("Genotype", character(0), combined.data)
additive.unadj  <- lrt_polr("Q223R", character(0), combined.data)

tibble(
  Model = c("Genotypic (2 df)", "Additive trend (1 df)"),
  n = c(genotypic.unadj$n, additive.unadj$n),
  df = c(genotypic.unadj$df, additive.unadj$df),
  LR.statistic = c(genotypic.unadj$lr, additive.unadj$lr),
  p.value = c(genotypic.unadj$p, additive.unadj$p)
) %>%
  kable(caption = "Unadjusted likelihood ratio tests of Q223R against CURB-65 score",
        digits = c(0, 0, 0, 3, 4))
```

::: {.cell-output-display}


Table: Unadjusted likelihood ratio tests of Q223R against CURB-65 score

|Model                 |    n| df| LR.statistic| p.value|
|:---------------------|----:|--:|------------:|-------:|
|Genotypic (2 df)      | 2112|  2|        8.338|  0.0155|
|Additive trend (1 df) | 2112|  1|        0.631|  0.4271|


:::

```{.r .cell-code}
tidy_polr(genotypic.unadj$full) %>%
  kable(caption = "Unadjusted genotypic model, odds ratios relative to QQ. An odds ratio above one indicates higher CURB-65 scores.",
        digits = c(0, 3, 3, 3, 3, 3, 4))
```

::: {.cell-output-display}


Table: Unadjusted genotypic model, odds ratios relative to QQ. An odds ratio above one indicates higher CURB-65 scores.

|term           | estimate| std.error|    OR| conf.low| conf.high| p.value|
|:--------------|--------:|---------:|-----:|--------:|---------:|-------:|
|GenotypeQR (1) |   -0.253|     0.093| 0.776|    0.647|     0.932|  0.0066|
|GenotypeRR (2) |   -0.071|     0.109| 0.932|    0.753|     1.152|  0.5136|


:::

```{.r .cell-code}
tidy_polr(additive.unadj$full) %>%
  kable(caption = "Unadjusted additive model, odds ratio per copy of the 223R allele",
        digits = c(0, 3, 3, 3, 3, 3, 4))
```

::: {.cell-output-display}


Table: Unadjusted additive model, odds ratio per copy of the 223R allele

|term  | estimate| std.error|    OR| conf.low| conf.high| p.value|
|:-----|--------:|---------:|-----:|--------:|---------:|-------:|
|Q223R |   -0.043|     0.054| 0.958|    0.861|      1.06|   0.427|


:::
:::


## Stepwise Adjustment

Covariates are added cumulatively: age, then race/ethnicity, then smoking
status.  At every step the genotype term is tested by a likelihood ratio test
against the identically adjusted model without genotype, so each p-value is the
marginal contribution of genotype at that level of adjustment.

All steps are fit on the same complete-case subset so that the models are
directly comparable.


::: {.cell}

```{.r .cell-code}
ladder.covariates <- if (use.collapsed.race) {
  c("Age", "RaceEthnicity", "SmokingStatusMapped")
} else {
  c("Age", "RaceName", "EthnicityName", "SmokingStatusMapped")
}

complete.data <-
  combined.data %>%
  drop_na(all_of(c("CURB65.ord", "Q223R", ladder.covariates))) %>%
  droplevels()

n.dropped <- nrow(combined.data) - nrow(complete.data)
```
:::


278 of 2112 patients were dropped for missing
covariate data, leaving 1834 in the adjusted models.


::: {.cell}

```{.r .cell-code}
covariate.sets <- list(
  "Unadjusted"                = character(0),
  "+ Age"                     = ladder.covariates[1],
  "+ Race/Ethnicity"          = ladder.covariates[1:(length(ladder.covariates) - 1)],
  "+ Smoking"                 = ladder.covariates
)

geno.terms <- c("Genotypic (2 df)" = "Genotype", "Additive (1 df)" = "Q223R")

stepwise.results <-
  expand_grid(Step = names(covariate.sets),
              Coding = names(geno.terms)) %>%
  mutate(fit = map2(Coding, Step,
                    ~lrt_polr(geno.terms[[.x]], covariate.sets[[.y]], complete.data))) %>%
  mutate(n = map_dbl(fit, "n"),
         df = map_dbl(fit, "df"),
         LR.statistic = map_dbl(fit, "lr"),
         p.value = map_dbl(fit, "p"),
         Estimates = map(fit, ~tidy_polr(.x$full))) %>%
  mutate(Step = factor(Step, levels = names(covariate.sets))) %>%
  arrange(Coding, Step)

stepwise.results %>%
  dplyr::select(Coding, Step, n, df, LR.statistic, p.value) %>%
  kable(caption = "Likelihood ratio tests for Q223R at each level of adjustment",
        digits = c(0, 0, 0, 0, 3, 4))
```

::: {.cell-output-display}


Table: Likelihood ratio tests for Q223R at each level of adjustment

|Coding           |Step             |    n| df| LR.statistic| p.value|
|:----------------|:----------------|----:|--:|------------:|-------:|
|Additive (1 df)  |Unadjusted       | 1834|  1|        0.427|  0.5135|
|Additive (1 df)  |+ Age            | 1834|  1|        1.348|  0.2456|
|Additive (1 df)  |+ Race/Ethnicity | 1834|  1|        1.043|  0.3072|
|Additive (1 df)  |+ Smoking        | 1834|  1|        1.112|  0.2916|
|Genotypic (2 df) |Unadjusted       | 1834|  2|        6.642|  0.0361|
|Genotypic (2 df) |+ Age            | 1834|  2|       10.317|  0.0057|
|Genotypic (2 df) |+ Race/Ethnicity | 1834|  2|       10.211|  0.0061|
|Genotypic (2 df) |+ Smoking        | 1834|  2|       10.152|  0.0062|


:::
:::



::: {.cell}

```{.r .cell-code}
stepwise.estimates <-
  stepwise.results %>%
  dplyr::select(Coding, Step, Estimates) %>%
  unnest(Estimates) %>%
  filter(str_detect(term, "^Genotype|^Q223R"))

stepwise.estimates %>%
  dplyr::select(Coding, Step, term, OR, conf.low, conf.high, p.value) %>%
  kable(caption = "Genotype odds ratios for a higher CURB-65 score at each level of adjustment",
        digits = c(0, 0, 0, 3, 3, 3, 4))
```

::: {.cell-output-display}


Table: Genotype odds ratios for a higher CURB-65 score at each level of adjustment

|Coding           |Step             |term           |    OR| conf.low| conf.high| p.value|
|:----------------|:----------------|:--------------|-----:|--------:|---------:|-------:|
|Additive (1 df)  |Unadjusted       |Q223R          | 0.963|    0.860|     1.078|  0.5136|
|Additive (1 df)  |+ Age            |Q223R          | 0.934|    0.832|     1.048|  0.2457|
|Additive (1 df)  |+ Race/Ethnicity |Q223R          | 0.941|    0.838|     1.057|  0.3072|
|Additive (1 df)  |+ Smoking        |Q223R          | 0.939|    0.836|     1.055|  0.2917|
|Genotypic (2 df) |Unadjusted       |GenotypeQR (1) | 0.786|    0.646|     0.956|  0.0159|
|Genotypic (2 df) |Unadjusted       |GenotypeRR (2) | 0.939|    0.749|     1.176|  0.5823|
|Genotypic (2 df) |+ Age            |GenotypeQR (1) | 0.729|    0.598|     0.890|  0.0019|
|Genotypic (2 df) |+ Age            |GenotypeRR (2) | 0.888|    0.705|     1.117|  0.3101|
|Genotypic (2 df) |+ Race/Ethnicity |GenotypeQR (1) | 0.733|    0.601|     0.895|  0.0022|
|Genotypic (2 df) |+ Race/Ethnicity |GenotypeRR (2) | 0.902|    0.716|     1.137|  0.3839|
|Genotypic (2 df) |+ Smoking        |GenotypeQR (1) | 0.732|    0.600|     0.894|  0.0022|
|Genotypic (2 df) |+ Smoking        |GenotypeRR (2) | 0.898|    0.712|     1.132|  0.3624|


:::
:::



::: {.cell}

```{.r .cell-code}
stepwise.estimates %>%
  ggplot(aes(x = Step, y = OR, colour = term)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high),
                  position = position_dodge(width = 0.4)) +
  scale_colour_grey(start = 0.1, end = 0.6) +
  facet_wrap(~Coding, scales = "free_x") +
  labs(x = NULL, y = "Odds ratio (95% CI)", colour = NULL) +
  theme_classic(base_size = 14) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "bottom")
```

::: {.cell-output-display}
![Odds ratio for a higher CURB-65 score at each level of adjustment](figures/stepwise-plot-1.png){width=2100}
:::
:::


## Sensitivity Analyses

### Linear model on the raw score


::: {.cell}

```{.r .cell-code}
linear.ladder <-
  expand_grid(Step = names(covariate.sets),
              Coding = names(geno.terms)) %>%
  mutate(fit = map2(Coding, Step, function(coding, step) {
    covars <- covariate.sets[[step]]
    rhs.null <- if (length(covars) == 0) "1" else paste(covars, collapse = " + ")
    rhs.full <- paste(c(geno.terms[[coding]], covars), collapse = " + ")
    m0 <- lm(as.formula(paste("CURB65 ~", rhs.null)), data = complete.data)
    m1 <- lm(as.formula(paste("CURB65 ~", rhs.full)), data = complete.data)
    tab <- anova(m0, m1)
    tibble(df = tab$Df[2], F.statistic = tab$F[2], p.value = tab$`Pr(>F)`[2],
           Estimates = list(tidy(m1, conf.int = TRUE)))
  })) %>%
  unnest(fit) %>%
  mutate(Step = factor(Step, levels = names(covariate.sets))) %>%
  arrange(Coding, Step)

linear.ladder %>%
  dplyr::select(Coding, Step, df, F.statistic, p.value) %>%
  kable(caption = "Linear model on the raw CURB-65 score, nested F tests for genotype",
        digits = c(0, 0, 0, 3, 4))
```

::: {.cell-output-display}


Table: Linear model on the raw CURB-65 score, nested F tests for genotype

|Coding           |Step             | df| F.statistic| p.value|
|:----------------|:----------------|--:|-----------:|-------:|
|Additive (1 df)  |Unadjusted       |  1|       0.887|  0.3465|
|Additive (1 df)  |+ Age            |  1|       1.684|  0.1946|
|Additive (1 df)  |+ Race/Ethnicity |  1|       1.380|  0.2402|
|Additive (1 df)  |+ Smoking        |  1|       1.387|  0.2390|
|Genotypic (2 df) |Unadjusted       |  2|       3.164|  0.0425|
|Genotypic (2 df) |+ Age            |  2|       4.999|  0.0068|
|Genotypic (2 df) |+ Race/Ethnicity |  2|       4.907|  0.0075|
|Genotypic (2 df) |+ Smoking        |  2|       4.934|  0.0073|


:::

```{.r .cell-code}
linear.ladder %>%
  dplyr::select(Coding, Step, Estimates) %>%
  unnest(Estimates) %>%
  filter(str_detect(term, "^Genotype|^Q223R")) %>%
  dplyr::select(Coding, Step, term, estimate, conf.low, conf.high, p.value) %>%
  kable(caption = "Change in CURB-65 points associated with genotype",
        digits = c(0, 0, 0, 3, 3, 3, 4))
```

::: {.cell-output-display}


Table: Change in CURB-65 points associated with genotype

|Coding           |Step             |term           | estimate| conf.low| conf.high| p.value|
|:----------------|:----------------|:--------------|--------:|--------:|---------:|-------:|
|Additive (1 df)  |Unadjusted       |Q223R          |   -0.041|   -0.127|     0.045|  0.3465|
|Additive (1 df)  |+ Age            |Q223R          |   -0.052|   -0.131|     0.027|  0.1946|
|Additive (1 df)  |+ Race/Ethnicity |Q223R          |   -0.048|   -0.127|     0.032|  0.2402|
|Additive (1 df)  |+ Smoking        |Q223R          |   -0.048|   -0.127|     0.032|  0.2390|
|Genotypic (2 df) |Unadjusted       |GenotypeQR (1) |   -0.184|   -0.331|    -0.036|  0.0146|
|Genotypic (2 df) |Unadjusted       |GenotypeRR (2) |   -0.072|   -0.243|     0.100|  0.4118|
|Genotypic (2 df) |+ Age            |GenotypeQR (1) |   -0.214|   -0.350|    -0.079|  0.0020|
|Genotypic (2 df) |+ Age            |GenotypeRR (2) |   -0.093|   -0.250|     0.065|  0.2501|
|Genotypic (2 df) |+ Race/Ethnicity |GenotypeQR (1) |   -0.211|   -0.347|    -0.075|  0.0024|
|Genotypic (2 df) |+ Race/Ethnicity |GenotypeRR (2) |   -0.083|   -0.241|     0.076|  0.3068|
|Genotypic (2 df) |+ Smoking        |GenotypeQR (1) |   -0.211|   -0.347|    -0.076|  0.0023|
|Genotypic (2 df) |+ Smoking        |GenotypeRR (2) |   -0.083|   -0.241|     0.075|  0.3045|


:::
:::


### Severe disease (CURB-65 of 3 or more)


::: {.cell}

```{.r .cell-code}
binary.ladder <-
  expand_grid(Step = names(covariate.sets),
              Coding = names(geno.terms)) %>%
  mutate(fit = map2(Coding, Step, function(coding, step) {
    covars <- covariate.sets[[step]]
    rhs.null <- if (length(covars) == 0) "1" else paste(covars, collapse = " + ")
    rhs.full <- paste(c(geno.terms[[coding]], covars), collapse = " + ")
    m0 <- glm(as.formula(paste("Severe ~", rhs.null)), data = complete.data, family = binomial)
    m1 <- glm(as.formula(paste("Severe ~", rhs.full)), data = complete.data, family = binomial)
    tab <- anova(m0, m1, test = "LRT")
    tibble(df = tab$Df[2], LR.statistic = tab$Deviance[2], p.value = tab$`Pr(>Chi)`[2],
           Estimates = list(tidy(m1, conf.int = TRUE, exponentiate = TRUE)))
  })) %>%
  unnest(fit) %>%
  mutate(Step = factor(Step, levels = names(covariate.sets))) %>%
  arrange(Coding, Step)

binary.ladder %>%
  dplyr::select(Coding, Step, df, LR.statistic, p.value) %>%
  kable(caption = "Logistic regression for severe pneumonia, likelihood ratio tests for genotype",
        digits = c(0, 0, 0, 3, 4))
```

::: {.cell-output-display}


Table: Logistic regression for severe pneumonia, likelihood ratio tests for genotype

|Coding           |Step             | df| LR.statistic| p.value|
|:----------------|:----------------|--:|------------:|-------:|
|Additive (1 df)  |Unadjusted       |  1|        1.103|   0.293|
|Additive (1 df)  |+ Age            |  1|        1.528|   0.216|
|Additive (1 df)  |+ Race/Ethnicity |  1|        0.984|   0.321|
|Additive (1 df)  |+ Smoking        |  1|        1.034|   0.309|
|Genotypic (2 df) |Unadjusted       |  2|        2.040|   0.361|
|Genotypic (2 df) |+ Age            |  2|        2.820|   0.244|
|Genotypic (2 df) |+ Race/Ethnicity |  2|        2.320|   0.314|
|Genotypic (2 df) |+ Smoking        |  2|        2.529|   0.282|


:::

```{.r .cell-code}
binary.ladder %>%
  dplyr::select(Coding, Step, Estimates) %>%
  unnest(Estimates) %>%
  filter(str_detect(term, "^Genotype|^Q223R")) %>%
  dplyr::select(Coding, Step, term, estimate, conf.low, conf.high, p.value) %>%
  kable(caption = "Odds ratios for severe pneumonia (CURB-65 of 3 or more)",
        digits = c(0, 0, 0, 3, 3, 3, 4))
```

::: {.cell-output-display}


Table: Odds ratios for severe pneumonia (CURB-65 of 3 or more)

|Coding           |Step             |term           | estimate| conf.low| conf.high| p.value|
|:----------------|:----------------|:--------------|--------:|--------:|---------:|-------:|
|Additive (1 df)  |Unadjusted       |Q223R          |    0.922|    0.792|      1.07|  0.2939|
|Additive (1 df)  |+ Age            |Q223R          |    0.905|    0.773|      1.06|  0.2168|
|Additive (1 df)  |+ Race/Ethnicity |Q223R          |    0.923|    0.787|      1.08|  0.3216|
|Additive (1 df)  |+ Smoking        |Q223R          |    0.921|    0.785|      1.08|  0.3095|
|Genotypic (2 df) |Unadjusted       |GenotypeQR (1) |    0.832|    0.645|      1.08|  0.1602|
|Genotypic (2 df) |Unadjusted       |GenotypeRR (2) |    0.861|    0.637|      1.16|  0.3256|
|Genotypic (2 df) |+ Age            |GenotypeQR (1) |    0.798|    0.611|      1.04|  0.0988|
|Genotypic (2 df) |+ Age            |GenotypeRR (2) |    0.831|    0.607|      1.13|  0.2448|
|Genotypic (2 df) |+ Race/Ethnicity |GenotypeQR (1) |    0.812|    0.621|      1.06|  0.1278|
|Genotypic (2 df) |+ Race/Ethnicity |GenotypeRR (2) |    0.864|    0.630|      1.18|  0.3605|
|Genotypic (2 df) |+ Smoking        |GenotypeQR (1) |    0.804|    0.615|      1.05|  0.1115|
|Genotypic (2 df) |+ Smoking        |GenotypeRR (2) |    0.860|    0.627|      1.18|  0.3489|


:::
:::


### Proportional odds assumption

The proportional odds model assumes the genotype effect is the same at every
cut point of the score.  Below the additive genotype effect is refit as a series
of binary logistic regressions, one per cut point; broadly similar coefficients
support the assumption.


::: {.cell}

```{.r .cell-code}
# the highest scores are rare, and a cut point with only a handful of patients
# above it separates and returns a meaningless coefficient
min.per.cut <- 10

all.cutpoints <- sort(unique(combined.data$CURB65))[-1]
cutpoints <- keep(all.cutpoints,
                  ~sum(combined.data$CURB65 >= .x) >= min.per.cut &
                   sum(combined.data$CURB65 <  .x) >= min.per.cut)
dropped.cutpoints <- setdiff(all.cutpoints, cutpoints)

po.check <-
  map_dfr(cutpoints, function(k) {
    fit <- glm(I(CURB65 >= k) ~ Q223R, data = combined.data, family = binomial)
    tidy(fit, conf.int = TRUE) %>%
      filter(term == "Q223R") %>%
      mutate(Cutpoint = paste0("CURB-65 >= ", k), .before = 1)
  })

po.check %>%
  dplyr::select(Cutpoint, estimate, conf.low, conf.high, p.value) %>%
  kable(caption = paste0("Additive genotype log-odds at each cut point of the score",
                         if (length(dropped.cutpoints) > 0)
                           paste0(". Cut points with fewer than ", min.per.cut,
                                  " patients on either side were skipped: ",
                                  paste(dropped.cutpoints, collapse = ", "))
                         else ""),
        digits = c(0, 3, 3, 3, 4))
```

::: {.cell-output-display}


Table: Additive genotype log-odds at each cut point of the score. Cut points with fewer than 10 patients on either side were skipped: 6

|Cutpoint     | estimate| conf.low| conf.high| p.value|
|:------------|--------:|--------:|---------:|-------:|
|CURB-65 >= 1 |   -0.037|   -0.165|     0.091|   0.573|
|CURB-65 >= 2 |   -0.028|   -0.151|     0.095|   0.656|
|CURB-65 >= 3 |   -0.068|   -0.217|     0.080|   0.366|
|CURB-65 >= 4 |   -0.131|   -0.341|     0.079|   0.222|
|CURB-65 >= 5 |   -0.163|   -0.565|     0.231|   0.419|


:::

```{.r .cell-code}
# refit with a literal formula and data, which is what brant needs to be able
# to rebuild the model frame
if (requireNamespace("brant", quietly = TRUE)) {
  brant.fit <- polr(CURB65.ord ~ Q223R, data = combined.data, Hess = TRUE)
  tryCatch(brant::brant(brant.fit),
           error = function(e) message("Brant test failed: ", conditionMessage(e)))
} else {
  message("Package brant not installed, skipping the formal Brant test")
}
```

::: {.cell-output .cell-output-stdout}

```
-------------------------------------------- 
Test for	X2	df	probability 
-------------------------------------------- 
Omnibus		1.47	5	0.92
Q223R		1.47	5	0.92
-------------------------------------------- 

H0: Parallel Regression Assumption holds
```


:::
:::


## CURB-65 Against Recorded Outcomes

A check that the score behaves as expected in this cohort, irrespective of
genotype.  Each recorded outcome is regressed on the CURB-65 score.


::: {.cell}

```{.r .cell-code}
# outcomes are variously coded Yes/No, 0/1 or logical
to_binary <- function(x) {
  if (is.logical(x)) return(as.integer(x))
  if (is.numeric(x)) return(if_else(x %in% c(0, 1), as.integer(x), NA_integer_))
  case_when(tolower(as.character(x)) %in% c("yes", "y", "true", "1") ~ 1L,
            tolower(as.character(x)) %in% c("no", "n", "false", "0") ~ 0L,
            .default = NA_integer_)
}

outcome.vars <- intersect(c("Survival.30day", "Survival.60day", "Ventillation",
                            "LongStay", "EmergencyVisit.Group"),
                          names(complete.data))

outcome.results <-
  map_dfr(outcome.vars, function(v) {
    d <- complete.data %>% mutate(Outcome = to_binary(.data[[v]])) %>% drop_na(Outcome)
    if (n_distinct(d$Outcome) < 2 || nrow(d) < 20) {
      return(tibble(Outcome = v, n = nrow(d), Events = NA_integer_,
                    OR = NA_real_, conf.low = NA_real_, conf.high = NA_real_,
                    p.value = NA_real_))
    }
    fit <- glm(Outcome ~ CURB65, data = d, family = binomial)
    tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
      filter(term == "CURB65") %>%
      transmute(Outcome = v, n = nrow(d), Events = sum(d$Outcome),
                OR = estimate, conf.low, conf.high, p.value)
  })

outcome.results %>%
  kable(caption = "Odds ratio per one point increase in CURB-65 for each recorded outcome",
        digits = c(0, 0, 0, 3, 3, 3, 4))
```

::: {.cell-output-display}


Table: Odds ratio per one point increase in CURB-65 for each recorded outcome

|Outcome              |    n| Events|   OR| conf.low| conf.high| p.value|
|:--------------------|----:|------:|----:|--------:|---------:|-------:|
|Survival.30day       |    0|     NA|   NA|       NA|        NA|      NA|
|Survival.60day       |    0|     NA|   NA|       NA|        NA|      NA|
|Ventillation         | 1834|    591| 1.53|     1.43|      1.66|       0|
|LongStay             | 1834|   1006| 2.05|     1.88|      2.25|       0|
|EmergencyVisit.Group | 1834|    907| 1.67|     1.54|      1.81|       0|


:::
:::


## Exported Results


::: {.cell}

```{.r .cell-code}
stepwise.results %>%
  dplyr::select(Coding, Step, n, df, LR.statistic, p.value) %>%
  write_csv("curb65-genotype-lrt.csv")

stepwise.estimates %>%
  dplyr::select(Coding, Step, term, OR, conf.low, conf.high, p.value) %>%
  write_csv("curb65-genotype-estimates.csv")

curb.summary %>%
  write_csv("curb65-genotype-summary.csv")
```
:::


Wrote `curb65-genotype-lrt.csv`, `curb65-genotype-estimates.csv` and
`curb65-genotype-summary.csv`.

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
 [1] broom_1.0.13    MASS_7.3-66     janitor_2.2.1   knitr_1.51     
 [5] lubridate_1.9.5 forcats_1.0.1   stringr_1.6.0   dplyr_1.2.1    
 [9] purrr_1.2.2     readr_2.2.0     tidyr_1.3.2     tibble_3.3.1   
[13] ggplot2_4.0.3   tidyverse_2.0.0

loaded via a namespace (and not attached):
 [1] generics_0.1.4     lattice_0.22-9     stringi_1.8.7      hms_1.1.4         
 [5] digest_0.6.39      magrittr_2.0.5     evaluate_1.0.5     grid_4.6.0        
 [9] timechange_0.4.0   RColorBrewer_1.1-3 fastmap_1.2.0      Matrix_1.7-6      
[13] jsonlite_2.0.0     backports_1.5.1    scales_1.4.0       cli_3.6.6         
[17] rlang_1.3.0        crayon_1.5.3       bit64_4.8.2        withr_3.0.3       
[21] yaml_2.3.12        otel_0.2.0         tools_4.6.0        parallel_4.6.0    
[25] tzdb_0.5.0         brant_0.3-0        vctrs_0.7.3        R6_2.6.1          
[29] lifecycle_1.0.5    snakecase_0.11.1   htmlwidgets_1.6.4  bit_4.6.0         
[33] vroom_1.7.1        pkgconfig_2.0.3    pillar_1.11.1      gtable_0.3.6      
[37] glue_1.8.1         xfun_0.60          tidyselect_1.2.1   rstudioapi_0.19.0 
[41] farver_2.1.2       htmltools_0.5.9    rmarkdown_2.31     labeling_0.4.3    
[45] compiler_4.6.0     S7_0.2.2          
```


:::
:::

