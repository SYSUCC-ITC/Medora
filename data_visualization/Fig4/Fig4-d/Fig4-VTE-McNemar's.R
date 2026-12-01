# ==================== Load required packages ====================
library(readxl)

# ==================== Read prediction correctness matrix ====================
file_path <- "Fig4-VTE-McNemar's.xlsx"
df <- read_excel(file_path, sheet = 1)

# Check column names
print(names(df))

# ==================== Specify baseline and comparison columns ====================
baseline_col <- "RUN1_correct"

compare_cols <- c(
  "Plain model_correct",
  "Admission only_correct",
  "DeepSeekFlash V4.1_correct",
  "Qwen235b_correct",
  "Qwen3.8-27b_correct"
)

# Check whether columns exist
missing_cols <- setdiff(c(baseline_col, compare_cols), names(df))
if (length(missing_cols) > 0) {
  stop(paste("Columns not found:", paste(missing_cols, collapse = ", ")))
}

# ==================== Custom exact McNemar test function ====================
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

# ==================== Compare one by one ====================
all_results <- data.frame()

for (col in compare_cols) {
  # Pairwise deletion of missing values
  sub <- df[, c(baseline_col, col)]
  sub <- sub[complete.cases(sub), ]

  # Force to numeric 0/1
  sub[[baseline_col]] <- as.numeric(sub[[baseline_col]])
  sub[[col]] <- as.numeric(sub[[col]])

  # Contingency table: rows = RUN1, columns = compared model, 1 = correct, 0 = wrong
  tab <- table(
    factor(sub[[baseline_col]], levels = c(1, 0)),
    factor(sub[[col]],          levels = c(1, 0))
  )
  tab <- matrix(as.numeric(tab), nrow = 2, byrow = FALSE,
                dimnames = list(c("RUN1_correct", "RUN1_wrong"),
                                c("Model_correct", "Model_wrong")))

  a <- tab[1, 1]  # both correct
  b <- tab[1, 2]  # RUN1 correct, model wrong
  c <- tab[2, 1]  # RUN1 wrong, model correct
  d <- tab[2, 2]  # both wrong
  n_disc <- b + c

  if (n_disc < 25) {
    res <- mcnemar_exact(tab)
    pval <- res$p.value
    method <- "Exact"
  } else {
    test <- mcnemar.test(tab, correct = TRUE)
    pval <- test$p.value
    method <- "McNemar (continuity corrected)"
  }

  all_results <- rbind(all_results, data.frame(
    Baseline = "RUN1_correct",
    Comparison = col,
    Both_Correct = a,
    RUN1_Correct_Other_Wrong = b,
    RUN1_Wrong_Other_Correct = c,
    Both_Wrong = d,
    N = a + b + c + d,
    Method = method,
    p_value = pval,
    stringsAsFactors = FALSE
  ))
}

# ==================== FDR correction (Benjamini-Hochberg) ====================
all_results$p_adj_fdr <- p.adjust(all_results$p_value, method = "fdr")

# Add significance stars
all_results$Significance <- ifelse(
  is.na(all_results$p_adj_fdr), "",
  ifelse(all_results$p_adj_fdr < 0.001, "***",
         ifelse(all_results$p_adj_fdr < 0.01, "**",
                ifelse(all_results$p_adj_fdr < 0.05, "*", "ns")))
)

# Sort by FDR-adjusted P value
all_results <- all_results[order(all_results$p_adj_fdr), ]

# ==================== Print results ====================
print(all_results)

# ==================== Save as CSV ====================
out_path <- "Paired_McNemar_RUN1_vs_others_FDR_results.csv"
write.csv(all_results, out_path, row.names = FALSE, fileEncoding = "UTF-8")

cat("Results saved to:", out_path, "\n")
