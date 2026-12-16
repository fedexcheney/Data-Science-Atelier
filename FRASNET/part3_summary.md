# Part 3 summary: early identification

For Beryl. All numbers come from `analysis.R`. Sample: 1,089 people, 134 frail.

## The question, and why we ask it
Can the kidney markers help to find frail adults who need closer monitoring?

## The method, and why we chose it
We tested every model on people it had not seen: 10-fold cross-validation, repeated 10 times, with the same folds. AUC is the chance that a frail person gets a higher predicted risk than a person who is not frail.

## Key results

| Model | AUC (95% CI) | Gain over the step before (95% CI) |
|:--|:--|:--|
| Age and sex | 0.63 (0.58 to 0.68) | |
| + eGFR and ACR | 0.66 (0.60 to 0.70) | 0.02 (-0.01 to 0.05) |
| + medications | 0.67 (0.62 to 0.72) | 0.02 (-0.01 to 0.05) |
| + education, BMI, diseases and others | 0.74 (0.69 to 0.78) | 0.06 (0.02 to 0.11) |

| Rule | Frail people found | Not frail, left alone |
|:--|:--|:--|
| eGFR below 45 | 15% | 96% |
| eGFR below 60 and ACR 30 or more | 12% | 95% |
| eGFR, Youden cut-off (67, 95% interval 53 to 77) | 44% | 68% |
| eGFR, cut-off that finds 80% (84) | 80% | 29% |
| Screening tree | 27% | 86% |

The screening tree could use eGFR, ACR, age and sex. It chose only age: 82 years or older.

## Interpretation in plain words
Kidney markers add at most a little to age and sex; the interval for the gain includes zero. No simple kidney rule is good enough to screen for frailty alone.

## Open issues and decisions
- A normal classification tree made no split, because only 12% are frail. We gave both groups equal weight, so missing one frail person counts as about 7 false alarms.
- Random forest is left out for now. We will ask whether it is needed.
