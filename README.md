# Predictive Maintenance: Machine Failure Classification

An applied statistical learning project exploring how logistic regression can identify machining-center readings associated with an unplanned failure within 30 days. The emphasis is on evaluation under class imbalance, predictor selection, and the trade-off between detecting failures and generating false alarms.

**Project context:** Vanderbilt University, DS 3100 (Fundamentals of Data Science), Fall 2026. Siting Tong. This is a portfolio adaptation of my course analysis, prepared for private archival use. Keep this repository private until the assignment has closed and the instructor has confirmed what may be shared publicly.

## Results at a glance

| Metric | Result |
|---|---:|
| Labeled observations | 1,500 |
| Failure prevalence | 8.0% |
| Candidate predictor terms | 35 |
| Final predictor terms | 10 |
| Selected procedure: nested CV balanced accuracy | 80.5% |
| Sensitivity | 79.2% |
| Specificity | 81.9% |

The plain model at a threshold of 0.5 achieved 92.3% accuracy but only 55.9% balanced accuracy in stratified five-fold CV. Predicting no failures would already achieve 92.0% overall accuracy and 50% balanced accuracy. Balanced accuracy is the mean of sensitivity and specificity.

## Methodology

1. Inspect numerical and categorical predictors and exclude observation identifiers.
2. Compare the plain logistic regression with threshold tuning and log transformations for two skewed predictors.
3. Compare three reduced-model procedures: backward elimination, adjusted VIF screening followed by backward elimination, and LASSO screening followed by an unpenalized logistic regression and backward elimination.
4. Use five stratified outer folds and five inner folds to repeat predictor selection and tune classification thresholds within each outer training set.
5. Select the VIF-screened procedure (M4) for its comparable nested CV performance, fewer predictor terms, and lower multicollinearity. Fit it on the full training data with its final tuned cutoff.

## Model evaluation

![Nested CV comparison](figures/nested_cv_comparison.png)

The three candidate procedures achieved similar nested CV balanced accuracy (80.1–80.5%). M4 retained 10 predictor terms and had a maximum adjusted VIF of 1.17 in the full-data fit.

![Confusion matrix](figures/confusion_matrix.png)

The selected procedure detected 95 of 120 failures and correctly classified 1,130 of 1,380 non-failures. Its increased sensitivity came with more false alarms. The two figures reproduce aggregate results from the original rendered report; they are not newly fitted estimates.

## Limitations

- The nested outer folds were not used for predictor and cutoff selection within each candidate procedure, but their results were used to compare the three procedures. The transformations were also identified using the full training dataset. The selected procedure's estimated performance may therefore be optimistic.
- Coefficient estimates and p-values after data-driven predictor selection should be interpreted cautiously; the associations are not causal effects.
- No external or final competition performance is claimed. The final competition score and instructor grade are not yet available.
- The data are course-provided and are not distributed here. Full reproduction requires authorized access to the original data.

## Reproduce locally (authorized users only)

Use R (4.1 or later; 4.3+ recommended) and RStudio or a terminal. From the repository root:

```bash
Rscript install.R
# Place authorized data in data/ as described in data/README.md.
Rscript analysis.R
# Optional: render the complete HTML analysis (requires Pandoc).
Rscript render.R
```

The R script is extracted from the original analysis, with local input paths and an ignored output directory added for the portfolio. The Rmd preserves the original analysis and explanations. The original report was run in RStudio; the adapted scripts have been inspected but not rerun in the portfolio packaging environment, which lacks R.

## Repository contents

- `analysis.R`: analysis and model evaluation.
- `reports/analysis.Rmd`: reproducible report source, adapted from the course submission.
- `install.R`, `render.R`: dependency setup and optional HTML rendering.
- `results/`, `figures/`: aggregate results and figures from the original report.
- `data/README.md`: authorized local data instructions.

## Credits and disclosure

Individual course analysis by Siting Tong, based on the DS 3100 assignment and report scaffold provided by the instructors. ChatGPT assisted with R code development and debugging in the original project and with subsequent repository organization, documentation, and aggregate visualizations. No instructor template, raw data, row-level predictions, or course credentials are separately distributed. No open-source license is asserted for course-derived material; public release requires permission.
