# Literature notes — FRASNET Project 6

Each line gives a claim, the source key in `references.bib`, and whether the claim is
**what the source says (S)** or **our own inference (I)**. Use a claim only in this form.
If a claim you need is not here, search and verify it, or write "no supporting literature found".

## Classification and measurement

| Claim | Type | Source |
|---|---|---|
| KDIGO grades eGFR as G1–G5 (G3a 45–59, G3b 30–44) and albuminuria as A1 < 30, A2 30–300, A3 > 300 mg/g | S | kdigo2012; kdigo2024 |
| An age-adapted CKD definition with an eGFR threshold of 45 has been proposed for people aged 65 or older | S | delanaye2019 |
| eGFR in this file is the CKD-EPI 2009 creatinine equation | S (equation) | levey2009 |
| Fried phenotype: frail = 3 or more of 5 criteria (weight loss, exhaustion, weakness, slow gait, low activity) | S | fried2001 |
| Our score omits weight loss (4 items), so prevalence is not comparable with the standard phenotype | I | — |
| FRASNET published a modified phenotype and reported low agreement with a frailty index | S | damanti2025 |
| SPPB = balance, gait speed, chair stands, 0–12 | S | guralnik1994 |
| PASE = self-reported physical activity questionnaire for older adults | S | washburn1993 |
| Italian MMSE adjusted for age and education; adjusted score ≥ 23.8 = normal, so impairment = adjusted score < 23.8 | S | measso1993 |
| Low muscle mass can cause considerable overestimation of creatinine-based eGFR | S | groothof2022 |
| In ARIC, frailty was moderately associated with creatinine eGFR and strongly with cystatin C eGFR and ACR | S | ballew2017 |
| Our creatinine-based associations may therefore be conservative | I | (based on ballew2017, groothof2022) |

## Roles of covariates (for the DAG)

| Claim | Type | Source |
|---|---|---|
| Hypertension is both a cause and a consequence of CKD | S | tedla2011 |
| CKD is associated with higher stroke risk, partly independently of hypertension and atrial fibrillation | S | kourtidou2023 |
| Hypertension, heart disease and stroke may be confounders or mediators, so report models with and without them | I | (schisterman2009 for the principle) |
| Adjusting for a variable on the causal path from exposure to outcome biases the total effect (overadjustment) | S | schisterman2009 |
| DAGs are used to choose the adjustment set | S | greenland1999 |
| Polypharmacy and frailty are associated; the causal direction is unclear and appears bidirectional | S | gutierrez2018 |
| Smoking predicts worsening frailty in longitudinal studies | S | kojima2015 |
| Lower income is associated with higher risk of incident CKD | S | chang2020 |
| Lower socioeconomic status is associated with disability among people with CKD | S | plantinga2012 |

## Methods

| Claim | Type | Source |
|---|---|---|
| Dichotomising continuous predictors loses information | S | royston2006 |
| "Optimal" cut-points found in the data overstate effects and invalidate p-values | S | altman1994 |
| Segmented regression estimates unknown breakpoints | S | muggeo2003 |
| Youden's J = sensitivity + specificity − 1; its maximum is used to choose a cut-off | S | youden1950 |
| Model-based recursive partitioning: a tree whose nodes contain fitted regression models | S | zeileis2008; hothorn2015 |
| Classification trees, pruning, bagging and random forests | S | islr; breiman2001 |
| Impurity-based variable importance is biased towards variables with many split points | S | strobl2007 |
| Multiple imputation: include the outcome in the imputation model; MAR cannot be verified | S | sterne2009 |
| mice = imputation by chained equations, binary variables by logistic regression | S | vanbuuren2011 |
| Splines for non-linear effects of continuous predictors | S | harrell2015 |

## Medication count cut-offs

| Claim | Type | Source |
|---|---|---|
| Five or more medicines is the common definition of polypharmacy; in older men the Youden-optimal cut-off was 6.5 medications for frailty (5.5 disability, 3.5 cognitive impairment, 4.5 mortality and falls) | S | gnjidic2012 |
| In MIDUS (n = 328, modified Fried phenotype, cross-sectional), 6 or more medications distinguished frail from non-frail | S | alqahtani2023 |
| A medication-count cut-off found in our data is a risk marker; it cannot show that taking more drugs causes frailty | I | (gutierrez2018 for the bidirectional relation) |

## Gaps — literature NOT yet found (say so if needed)

- Smoking as a risk factor for CKD: reviews exist but no reference has been verified for this file yet.
- BMI as a confounder in older adults (obesity → CKD versus low BMI as a consequence of frailty).
- Education as a confounder of kidney function and frailty.
- Alcohol, and marital status in relation to frailty.
- Whether risk associated with albuminuria already rises below ACR 30 mg/g.
- Heart disease causing CKD (cardiorenal direction): plausible, not verified here.
