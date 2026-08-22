# ============================================================
# TARGETED MAXIMUM LIKELIHOOD ESTIMATION (TMLE)
# WITH SUPER LEARNER
#
# Generic computational implementation
#
# X1 = binary exposure 1
# X2 = binary exposure 2
#
# Y1 = binary outcome 1
# Y2 = binary outcome 2
#
# W1 = 19 DAG-derived adjustment variables
# W2 = 20 DAG-derived adjustment variables
#
# The study-specific individual-level dataset and variable
# mapping are not included in this public repository because
# of ethical and confidentiality restrictions.
#
# This script illustrates the computational implementation of
# four binary exposure-outcome TMLE analyses.
# ============================================================


# ============================================================
# 1. REQUIRED R PACKAGES
# ============================================================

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


# ============================================================
# 2. LOAD REQUIRED PACKAGES
# ============================================================

library(tmle)
library(SuperLearner)


# ============================================================
# 3. LOAD ANALYTICAL DATA
# ============================================================

# The analytical dataset is not included in this repository.
#
# Replace "File_name.csv" with the name of an appropriately
# prepared analytical dataset.
#
# The dataset should contain:
#
# X1 = binary exposure 1
# X2 = binary exposure 2
#
# Y1 = binary outcome 1
# Y2 = binary outcome 2
#
# W1_01 to W1_19 = adjustment variables for exposure 1
#
# W2_01 to W2_20 = adjustment variables for exposure 2

Data <- read.csv(
  "File_name.csv",
  stringsAsFactors = FALSE
)


# ============================================================
# 4. DEFINE GENERIC EXPOSURES
# ============================================================

X1 <- Data$X1

X2 <- Data$X2


# ============================================================
# 5. DEFINE GENERIC OUTCOMES
# ============================================================

Y1 <- Data$Y1

Y2 <- Data$Y2


# ============================================================
# 6. DEFINE GENERIC DAG-DERIVED ADJUSTMENT SETS
# ============================================================

# Adjustment set for Exposure 1 analyses
#
# Contains 19 pre-exposure covariates identified from the
# causal DAG.

W1_names <- c(
  "W1_01",
  "W1_02",
  "W1_03",
  "W1_04",
  "W1_05",
  "W1_06",
  "W1_07",
  "W1_08",
  "W1_09",
  "W1_10",
  "W1_11",
  "W1_12",
  "W1_13",
  "W1_14",
  "W1_15",
  "W1_16",
  "W1_17",
  "W1_18",
  "W1_19"
)


# Adjustment set for Exposure 2 analyses
#
# Contains 20 pre-exposure covariates identified from the
# causal DAG.

W2_names <- c(
  "W2_01",
  "W2_02",
  "W2_03",
  "W2_04",
  "W2_05",
  "W2_06",
  "W2_07",
  "W2_08",
  "W2_09",
  "W2_10",
  "W2_11",
  "W2_12",
  "W2_13",
  "W2_14",
  "W2_15",
  "W2_16",
  "W2_17",
  "W2_18",
  "W2_19",
  "W2_20"
)


# Create adjustment-variable datasets

W1 <- Data[
  ,
  W1_names,
  drop = FALSE
]


W2 <- Data[
  ,
  W2_names,
  drop = FALSE
]


# ============================================================
# 7. VALIDATE REQUIRED VARIABLES
# ============================================================

required_vars <- c(
  "X1",
  "X2",
  "Y1",
  "Y2",
  W1_names,
  W2_names
)


missing_vars <- setdiff(
  required_vars,
  names(Data)
)


if (length(missing_vars) > 0) {

  stop(
    paste(
      "The following required variables are missing:",
      paste(
        missing_vars,
        collapse = ", "
      )
    )
  )

}


cat(
  "Variable validation successful: all required variables are present.\n"
)


# ============================================================
# 8. DEFINE SUPER LEARNER LIBRARIES
# ============================================================

# Candidate algorithms for the outcome regression

SL_lib_Q <- c(
  "SL.mean",
  "SL.glm",
  "SL.glmnet",
  "SL.ranger"
)


# Candidate algorithms for the exposure mechanism

SL_lib_g <- c(
  "SL.glm",
  "SL.glmnet",
  "SL.ranger"
)


# ============================================================
# 9. DEFINE REUSABLE TMLE FUNCTION
# ============================================================

run_tmle <- function(
  Y,
  X,
  W,
  analysis_name,
  seed = 2025
) {

  # Set random seed

  set.seed(seed)


  # Create analysis dataset

  analysis_data <- data.frame(
    Y = Y,
    X = X,
    W
  )


  # Complete-case analysis

  analysis_data <- na.omit(
    analysis_data
  )


  # Separate outcome, exposure, and adjustment variables

  Y_clean <- analysis_data$Y

  X_clean <- analysis_data$X


  W_clean <- analysis_data[
    ,
    !(names(analysis_data) %in% c(
      "Y",
      "X"
    )),
    drop = FALSE
  ]


  # Validate binary outcome

  if (
    !all(
      unique(Y_clean) %in% c(
        0,
        1
      )
    )
  ) {

    stop(
      "Outcome Y must be coded as binary 0/1."
    )

  }


  # Validate binary exposure

  if (
    !all(
      unique(X_clean) %in% c(
        0,
        1
      )
    )
  ) {

    stop(
      "Exposure X must be coded as binary 0/1."
    )

  }


  # Run TMLE

  fit_tmle <- tmle(
    Y = Y_clean,
    A = X_clean,
    W = W_clean,
    family = "binomial",
    Q.SL.library = SL_lib_Q,
    g.SL.library = SL_lib_g,
    gbound = c(
      0.01,
      0.99
    ),
    verbose = TRUE
  )


  # Extract results

  ate_hat <- fit_tmle$estimates$ATE$psi

  ci_lower <- fit_tmle$estimates$ATE$CI[1]

  ci_upper <- fit_tmle$estimates$ATE$CI[2]

  p_value <- fit_tmle$estimates$ATE$pvalue


  # Display results

  cat("\n")

  cat(
    "====================================================\n"
  )

  cat(
    analysis_name,
    "\n"
  )

  cat(
    "====================================================\n"
  )


  cat(
    sprintf(
      "Complete-case sample size: %d\n",
      length(Y_clean)
    )
  )


  cat(
    sprintf(
      "Number of adjustment variables: %d\n",
      ncol(W_clean)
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


  cat(
    "====================================================\n"
  )


  # Return results

  return(

    data.frame(

      Analysis = analysis_name,

      Sample_size = length(Y_clean),

      N_adjustment_variables = ncol(W_clean),

      ATE = ate_hat,

      CI_lower = ci_lower,

      CI_upper = ci_upper,

      P_value = p_value

    )

  )

}


# ============================================================
# 10. ANALYSIS 1
#
# EXPOSURE 1 -> OUTCOME 1
#
# 19-variable adjustment set
# ============================================================

result_1 <- run_tmle(
  Y = Y1,
  X = X1,
  W = W1,
  analysis_name = "Exposure 1 -> Outcome 1",
  seed = 2025
)


# ============================================================
# 11. ANALYSIS 2
#
# EXPOSURE 1 -> OUTCOME 2
#
# 19-variable adjustment set
# ============================================================

result_2 <- run_tmle(
  Y = Y2,
  X = X1,
  W = W1,
  analysis_name = "Exposure 1 -> Outcome 2",
  seed = 2025
)


# ============================================================
# 12. ANALYSIS 3
#
# EXPOSURE 2 -> OUTCOME 1
#
# 20-variable adjustment set
# ============================================================

result_3 <- run_tmle(
  Y = Y1,
  X = X2,
  W = W2,
  analysis_name = "Exposure 2 -> Outcome 1",
  seed = 12345
)


# ============================================================
# 13. ANALYSIS 4
#
# EXPOSURE 2 -> OUTCOME 2
#
# 20-variable adjustment set
# ============================================================

result_4 <- run_tmle(
  Y = Y2,
  X = X2,
  W = W2,
  analysis_name = "Exposure 2 -> Outcome 2",
  seed = 2025
)


# ============================================================
# 14. COMBINE RESULTS
# ============================================================

results <- rbind(
  result_1,
  result_2,
  result_3,
  result_4
)


# ============================================================
# 15. DISPLAY RESULTS
# ============================================================

cat("\n\n")

cat(
  "====================================================\n"
)

cat(
  "SUMMARY OF ALL TMLE ANALYSES\n"
)

cat(
  "====================================================\n"
)


print(
  results
)


# ============================================================
# 16. CAUSAL INTERPRETATION
# ============================================================
#
# The Average Treatment Effect (ATE) represents the estimated
# difference in outcome risk under a hypothetical intervention
# in which all individuals were exposed compared with a
# hypothetical intervention in which no individuals were
# exposed.
#
# Causal interpretation requires:
#
# 1. Consistency
# 2. Conditional exchangeability
# 3. Positivity
#
# ============================================================
# END OF SCRIPT
# ============================================================
