# The Effect of Perinatal Common Mental Disorders on Infant Stunting and Wasting

## Overview

This repository contains the R code used to implement Targeted Maximum Likelihood Estimation (TMLE) with Super Learner to estimate the effects of perinatal common mental disorders (CMD) on infant stunting and wasting.

The analyses examine the estimated causal effects of antenatal and postnatal CMD on two infant nutritional outcomes: stunting and wasting.

The primary analytical approach is TMLE with machine learning-based estimation of the outcome and exposure mechanisms using the Super Learner algorithm.

## Analyses

The repository includes four TMLE analyses:

1. **Antenatal CMD → Infant stunting**
2. **Antenatal CMD → Infant wasting**
3. **Postnatal CMD → Infant stunting**
4. **Postnatal CMD → Infant wasting**

For confidentiality purposes, the public script uses generic variable names.

| Analysis | Generic exposure | Generic outcome | Adjustment variables |
|---|---|---|---:|
| Antenatal CMD → Infant stunting | `X1` | `Y1` | 19 |
| Antenatal CMD → Infant wasting | `X1` | `Y2` | 19 |
| Postnatal CMD → Infant stunting | `X2` | `Y1` | 20 |
| Postnatal CMD → Infant wasting | `X2` | `Y2` | 20 |

## Associated Manuscript

**Title:** *The Effect of Perinatal Common Mental Disorders on Infant Stunting and Wasting*

The study used a prospective cohort design to investigate the effects of perinatal common mental disorders on infant stunting and wasting.

## Data and Variable Mapping

The individual-level analytical dataset is not publicly available because of ethical and confidentiality restrictions.

The public repository provides the computational TMLE code used in the analysis. To protect confidentiality, study-specific variable names and the mapping between the generic variables used in the public script and the original analytical variables are not publicly available.

The generic structure used in the public script is:

- `X1` and `X2`: binary exposures
- `Y1` and `Y2`: binary outcomes
- `W1_01` to `W1_19`: 19 adjustment variables for analyses involving `X1`
- `W2_01` to `W2_20`: 20 adjustment variables for analyses involving `X2`

The study-specific dataset and variable mapping are therefore not provided in the public repository.

## Analytical Approach

The analyses use Targeted Maximum Likelihood Estimation (TMLE) to estimate the Average Treatment Effect (ATE), representing the estimated difference in outcome risk under a hypothetical intervention in which all individuals were exposed compared with a hypothetical intervention in which no individuals were exposed.

The outcome regression and exposure mechanism are estimated using Super Learner.

The candidate algorithms for the outcome regression include:

- `SL.mean`
- `SL.glm`
- `SL.glmnet`
- `SL.ranger`

The candidate algorithms for the exposure mechanism include:

- `SL.glm`
- `SL.glmnet`
- `SL.ranger`

The exposure probabilities are bounded using:

```r
gbound = c(0.01, 0.99)
