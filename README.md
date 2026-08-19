# The Effect of Perinatal Common Mental Disorders on Infant Stunting and Wasting

## Overview

This repository contains the R code used to implement Targeted Maximum Likelihood Estimation (TMLE) with Super Learner to estimate the effects of perinatal common mental disorders (CMD) on infant stunting and wasting.

The analyses examine the estimated causal effects of antenatal and postnatal CMD on two infant nutritional outcomes: stunting and wasting.

The primary analytical approach is TMLE with machine learning–based estimation of the outcome and exposure mechanisms using the Super Learner algorithm.

## Analyses

The repository includes four TMLE analyses:

1. **Antenatal CMD → Infant stunting**
2. **Antenatal CMD → Infant wasting**
3. **Postnatal CMD → Infant stunting**
4. **Postnatal CMD → Infant wasting**

The exposure and outcome variables used in each analysis are shown below.

| Analysis | Exposure | Outcome |
|---|---|---|
| Antenatal CMD → Stunting | `A_CMD` | `Stunt` |
| Antenatal CMD → Wasting | `A_CMD` | `Wast` |
| Postnatal CMD → Stunting | `P_CMD` | `Stunt` |
| Postnatal CMD → Wasting | `P_CMD` | `Wast` |

## Associated Manuscript

**Title:** *The Effect of Perinatal Common Mental Disorders on Infant Stunting and Wasting*

The study used a prospective cohort design to investigate the effects of perinatal common mental disorders on infant stunting and wasting.

## Repository Contents

```text
perinatal-CMD/
│
├── README.md
├── TMLE_perinatal_CMD.R
└── LICENSE
