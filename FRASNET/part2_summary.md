# Part 2 summary: critical value (exploratory)

For Beryl. All numbers come from `analysis.R`. Outcome: frailty score 0 to 4. Sample: 1,089 people.

## The question, and why we ask it
Is there a value where the risk starts to rise? A doctor could then use it as a warning level.

## The method, and why we chose it
1. **Curve against straight line.** A critical value would show as a bend. We compared linear models with a natural spline (3 degrees of freedom) and a straight line.
2. **Regression tree** (the professor's suggestion). It finds the one cut where the two groups differ most. It uses one marker and no adjustment.

## Key results

| Marker | Curve vs line | Tree cut | 95% of 300 resampled cuts | Frail: risk side vs other side |
|:--|:--|:--|:--|:--|
| eGFR | p = .122 | below 53 | 41 to 54 | 28% vs 10% |
| ACR (mg/g) | p = .656 | 15 or more | 5 to 44 | 18% vs 10% |
| Medications | p = .771 | 5 or more | 3 to 8 | 21% vs 9% |

After pruning with the 1-SE rule, no cut remained in any tree. About one third of the resampled trees made no cut.

## Interpretation in plain words
We found no clear critical value. The cuts are exploratory risk markers and should be read as ranges. The cut at 5 medications agrees with the common definition of polypharmacy (Gnjidic et al., 2012). It does not show that taking more drugs causes frailty.

## Open issues and decisions
- The plan said: look for a critical value only if the curve test is significant. It was not. We decided to show the trees anyway, as exploratory, because the professor asked for them. We dropped the breakpoint analysis.
- The slides show the first cut before pruning, and say so.
