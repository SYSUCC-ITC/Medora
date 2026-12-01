# Load required packages
library(readxl)

# Set file path
file_path <- "Fig4-TNM-McNemar's.xlsx"

# Read Sheet1 from the Excel file
df <- read_excel(file_path, sheet = "Sheet1")

# Define column names for the three dimensions
dimensions <- list(
  T = list(
    baseline = "run1_T_core_agreement",
    ablations = c(
      "ablation1_no_knowledge_T_core_agreement",
      "ablation2_admission_only_T_core_agreement",
      "ablation3_Qwen38_T_core_agreement",
      "ablation4_Qwen235_T_core_agreement",
      "ablation5_DeepSeekFlash_T_core_agreement"
    )
  ),
  N = list(
    baseline = "run1_N_core_agreement",
    ablations = c(
      "ablation1_no_knowledge_N_core_agreement",
      "ablation2_admission_only_N_core_agreement",
      "ablation3_Qwen38_N_core_agreement",
      "ablation4_Qwen235_N_core_agreement",
      "ablation5_DeepSeekFlash_N_core_agreement"
    )
  ),
  M = list(
    baseline = "run1_M_core_agreement",
    ablations = c(
      "ablation1_no_knowledge_M_core_agreement",
      "ablation2_admission_only_M_core_agreement",
      "ablation3_Qwen38_M_core_agreement",
      "ablation4_Qwen235_M_core_agreement",
      "ablation5_DeepSeekFlash_M_core_agreement"
    )
  )
)

# Custom exact McNemar test function (based on the binomial distribution)
mcnemar_exact <- function(tab) {
  b <- tab[1, 2]
  c <- tab[2, 1]
  n <- b + c
  if (n == 0) {
    return(list(p.value = 1, method = "exact (no discordant pairs)"))
  }
  p <- binom.test(b, n, p = 0.5)$p.value
  list(p.value = p, method = "exact")
}

# Store all results
all_results <- data.frame()

# Loop over each dimension
for (dim_name in names(dimensions)) {
  dim_info <- dimensions[[dim_name]]
  baseline_col <- dim_info$baseline
  ablation_cols <- dim_info$ablations

  dim_results <- data.frame(
    Dimension = character(),
    Comparison = character(),
    b = integer(),
    c = integer(),
    Method = character(),
    p_value = numeric(),
    stringsAsFactors = FALSE
  )

  for (col in ablation_cols) {
    if (!baseline_col %in% colnames(df) || !col %in% colnames(df)) {
      warning(paste("Column not found:", baseline_col, "or", col))
      next
    }

    # Build contingency table (forced to 0/1 two categories)
    tab <- table(
      factor(df[[baseline_col]], levels = c(0, 1)),
      factor(df[[col]],        levels = c(0, 1))
    )

    b <- tab[1, 2]
    c <- tab[2, 1]
    n_disc <- b + c

    if (n_disc < 25) {
      # Exact McNemar test
      res <- mcnemar_exact(tab)
      pval <- res$p.value
      method <- "Exact"
    } else {
      # McNemar test with continuity correction
      test <- mcnemar.test(tab, correct = TRUE)
      pval <- test$p.value
      method <- "McNemar (continuity corrected)"
    }

    dim_results <- rbind(dim_results, data.frame(
      Dimension = dim_name,
      Comparison = paste(baseline_col, "vs", col),
      b = as.integer(b),
      c = as.integer(c),
      Method = method,
      p_value = pval,
      stringsAsFactors = FALSE
    ))
  }

  # FDR correction (Benjamini-Hochberg) on P values within this dimension
  if (nrow(dim_results) > 0) {
    dim_results$p_adj_fdr <- p.adjust(dim_results$p_value, method = "fdr")
  }

  all_results <- rbind(all_results, dim_results)
}

# Add significance star column based on FDR-adjusted P values
all_results$Significance <- ifelse(
  is.na(all_results$p_adj_fdr), "",
  ifelse(all_results$p_adj_fdr < 0.001, "***",
         ifelse(all_results$p_adj_fdr < 0.01, "**",
                ifelse(all_results$p_adj_fdr < 0.05, "*", "ns")))
)

# Print results
print(all_results)

# Save results to CSV (including the significance column)
write.csv(all_results, "Paired_McNemar_TNM_FDR_results.csv", row.names = FALSE)

