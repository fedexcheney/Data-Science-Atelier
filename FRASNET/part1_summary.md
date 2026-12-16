# Part 1 summary: association

For Beryl. All numbers come from `analysis.R`. Sample: 1,089 people, 134 frail.

## The question, and why we ask it
Are eGFR and ACR associated with frailty, beyond age, disease and medications? If not, age and medical history already tell the doctor enough.

## The method, and why we chose it
Logistic regression, because the outcome is yes or no. Model 1 adjusts for age, sex, education, income, smoking, diabetes and BMI. Model 2 adds hypertension, heart disease and stroke. Model 3 adds the number of medications. Age enters as a curve, because a straight line did not fit (p = .007).

## Key results

| Comparison | No adjustment | Model 1 | Model 2 | Model 3 |
|:--|:--|:--|:--|:--|
| eGFR below 45 vs 60 or more | 34% vs 10% frail, OR 4.6 | 2.11 (1.05 to 4.26), p = .037 | 1.86 (0.88 to 3.92), p = .102 | 1.68 (0.79 to 3.57), p = .175 |
| ACR 30 or more vs below 30 | 16% vs 12% frail, OR 1.4 | 1.04 (0.62 to 1.74), p = .893 | 0.98 (0.57 to 1.66), p = .933 | 0.93 (0.54 to 1.59), p = .786 |

- Both markers in one model: the overall test is not significant for eGFR (p = .109) or ACR (p = .696) in Model 1.
- Both markers abnormal vs both normal, Model 1: OR = 1.52 (0.75 to 3.10), p = .245. Interaction: p = .282.

## Interpretation in plain words
People with eGFR below 45 were frail more often. Much of this is linked to age and other health conditions. After adjustment the association was weaker and uncertain. ACR showed no clear association.

## Open issues and decisions
- Model 3 has 7.4 events per parameter, below the usual 10.
- Decision: age as a natural spline with 3 degrees of freedom in all models.
