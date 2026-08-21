# ============================================================
# The Effect of Perinatal Common Mental Disorders on Infant
# Stunting and Wasting
#
# Targeted Maximum Likelihood Estimation (TMLE)
# with Super Learner
#
# This script estimates the effects of:
#
# 1. Antenatal CMD  -> Infant stunting
# 2. Antenatal CMD  -> Infant wasting
# 3. Postnatal CMD  -> Infant stunting
# 4. Postnatal CMD  -> Infant wasting
# ============================================================


# ------------------------------------------------------------
# 1. Required R packages
# ------------------------------------------------------------

# Run the following command once if the packages are not
# already installed:
#
# install.packages(c(
#   "tmle",
#   "SuperLearner",
#   "glmnet",
#   "ranger",
#   "gam"
# ))


# ------------------------------------------------------------
# 2. Load required packages
# ------------------------------------------------------------

library(tmle)
library(SuperLearner)


# ------------------------------------------------------------
# 3. Set random seed
# ------------------------------------------------------------

set.seed(2025)


# ------------------------------------------------------------
# 4. Load the analytical dataset
# ------------------------------------------------------------

# The individual-level analytical dataset is not included
# in this public repository because of ethical and
# confidentiality considerations.
#
# Replace "File_name.csv" with the name of the appropriately
# prepared analytical dataset.

Data <- read.csv(
  "File_name.csv",
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 5. Validate required variables
# ------------------------------------------------------------

required_vars <- c(
  "Stunt",
  "Wast",
  "A_CMD",
  "P_CMD",
  "IPV",
  "FI",
  "SS",
  "LTE",
  "HS",
  "M_NUTR",
  "ANC_Fup",
  "Pregint",
  "Income",
  "Moccup",
  "Meduc",
  "Marital",
  "M_age"
)

missing_vars <- setdiff(
  required_vars,
  names(Data)
)

if (length(missing_vars) > 0) {

  stop(
    paste(
      "The following required variables are missing from the dataset:",
      paste(missing_vars, collapse = ", ")
    )
  )
}

cat(
  "Variable validation successful: all required variables are present.\n"
)
#  ------------------------------------------------------------
# 6. Define measured confounders
# ------------------------------------------------------------

W <- subset(
  Data,
  select = c(
    "IPV",
    "FI",
    "SS",
    "LTE",
    "HS",
    "M_NUTR",
    "ANC_Fup",
    "Pregint",
    "Income",
    "Moccup",
    "Meduc",
    "Marital",
    "M_age"
  )
)


# ------------------------------------------------------------
# 7. Define Super Learner libraries
# ------------------------------------------------------------

# Candidate algorithms for the outcome regression (Q)

SL_lib_Q <- c(
  "SL.mean",
  "SL.glm",
  "SL.glmnet",
  "SL.ranger"
)


# Candidate algorithms for the exposure mechanism (g)

SL_lib_g <- c(
  "SL.glm",
  "SL.glmnet",
  "SL.ranger"
)


# ------------------------------------------------------------
# 8. Define reusable TMLE function
# ------------------------------------------------------------

run_tmle <- function(
  Y,
  A,
  W,
  analysis_name
) {

  # Create analysis dataset

  analysis_data <- data.frame(
    Y = Y,
    A = A,
    W
  )


  # Complete-case analysis

  analysis_data <- na.omit(analysis_data)


  # Separate outcome, exposure, and confounders

  Y_clean <- analysis_data$Y

  A_clean <- analysis_data$A

  W_clean <- analysis_data[
    ,
    !(names(analysis_data) %in% c("Y", "A")),
    drop = FALSE
  ]


  # Run TMLE

  fit_tmle <- tmle(
    Y = Y_clean,
    A = A_clean,
    W = W_clean,
    family = "binomial",
    Q.SL.library = SL_lib_Q,
    g.SL.library = SL_lib_g,
    gbound = c(0.01, 0.99),
    verbose = TRUE
  )


  # Extract results

  ate_hat <- fit_tmle$estimates$ATE$psi

  ci_lower <- fit_tmle$estimates$ATE$CI[1]

  ci_upper <- fit_tmle$estimates$ATE$CI[2]

  p_value <- fit_tmle$estimates$ATE$pvalue


  # Display individual results

  cat("\n")
  cat("====================================================\n")
  cat(analysis_name, "\n")
  cat("====================================================\n")

  cat(
    sprintf(
      "Sample size: %d\n",
      length(Y_clean)
    )
  )

  cat(
    sprintf(
      "ATE (TMLE): %.3f\n",
      ate_hat
    )
  )

  cat(
    sprintf(
      "95%% CI: [%.3f, %.3f]\n",
      ci_lower,
      ci_upper
    )
  )

  cat(
    sprintf(
      "P-value: %.4f\n",
      p_value
    )
  )

  cat("====================================================\n")


  # Return results

  return(
    data.frame(
      Analysis = analysis_name,
      Sample_size = length(Y_clean),
      ATE = ate_hat,
      CI_lower = ci_lower,
      CI_upper = ci_upper,
      P_value = p_value
    )
  )
}


# ============================================================
# 9. ANALYSIS 1
# Antenatal CMD -> Infant Stunting
# ============================================================

result_anc_stunting <- run_tmle(
  Y = Data$Stunt,
  A = Data$A_CMD,
  W = W,
  analysis_name =
    "Antenatal CMD -> Infant Stunting"
)


# ============================================================
# 10. ANALYSIS 2
# Antenatal CMD -> Infant Wasting
# ============================================================

result_anc_wasting <- run_tmle(
  Y = Data$Wast,
  A = Data$A_CMD,
  W = W,
  analysis_name =
    "Antenatal CMD -> Infant Wasting"
)


# ============================================================
# 11. ANALYSIS 3
# Postnatal CMD -> Infant Stunting
# ============================================================

result_pnc_stunting <- run_tmle(
  Y = Data$Stunt,
  A = Data$P_CMD,
  W = W,
  analysis_name =
    "Postnatal CMD -> Infant Stunting"
)


# ============================================================
# 12. ANALYSIS 4
# Postnatal CMD -> Infant Wasting
# ============================================================

result_pnc_wasting <- run_tmle(
  Y = Data$Wast,
  A = Data$P_CMD,
  W = W,
  analysis_name =
    "Postnatal CMD -> Infant Wasting"
)


# ============================================================
# 13. Combine and display all results
# ============================================================

results <- rbind(
  result_anc_stunting,
  result_anc_wasting,
  result_pnc_stunting,
  result_pnc_wasting
)


# ------------------------------------------------------------
# Display all results
# ------------------------------------------------------------

cat("\n\n")
cat("====================================================\n")
cat("SUMMARY OF ALL TMLE ANALYSES\n")
cat("====================================================\n")

print(results)


# ============================================================
# Causal interpretation
# ============================================================
#
# The Average Treatment Effect (ATE) represents the estimated
# difference in outcome risk under a hypothetical intervention
# in which all participants were exposed compared with a
# hypothetical intervention in which no participants were
# exposed.
#
# Causal interpretation requires the assumptions of:
#
# 1. Consistency
# 2. Conditional exchangeability
# 3. Positivity
#
# ============================================================
# End of script
# ============================================================
