# ==================== Load required packages ====================
library(readxl)

# ==================== Read prediction correctness matrix ====================
file_path <- "Fig4-Trial Enroll QC-McNemar's.xlsx"
df <- read_excel(file_path, sheet = 1)

# Check column names
print(names(df))

# ==================== Auto-detect all *_correct columns ====================
correct_cols <- grep("_correct$", names(df), value = TRUE)
cat("Detected correctness columns:\n")
print(correct_cols)

# ==================== Specify baseline column ====================
baseline_col <- "RUN1_correct"

# Check whether the baseline column exists
if (!baseline_col %in% names(df)) {
  stop(paste("Baseline column not found:", baseline_col))
}

# ==================== Exclude columns that need no comparison ====================
# No comparison against RUN2 / RUN3
exclude_cols <- c("RUN2_correct", "RUN3_correct")

# Comparison columns = all *_correct columns except baseline and excluded ones
compare_cols <- setdiff(correct_cols, c(baseline_col, exclude_cols))

if (length(compare_cols) == 0) {
  stop("No *_correct columns available for comparison.")
}

cat("\nBaseline column:", baseline_col, "\n")
cat("Excluded columns:", paste(exclude_cols, collapse = ", "), "\n")
cat("Comparison columns:\n")
print(compare_cols)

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

  # Contingency table: rows = baseline model, columns = compared model, 1 = correct, 0 = wrong
  tab <- table(
    factor(sub[[baseline_col]], levels = c(1, 0)),
    factor(sub[[col]],          levels = c(1, 0))
  )
  tab <- matrix(as.numeric(tab), nrow = 2, byrow = FALSE,
                dimnames = list(c("Baseline_correct", "Baseline_wrong"),
                                c("Model_correct", "Model_wrong")))

  a <- tab[1, 1]  # both correct
  b <- tab[1, 2]  # baseline correct, model wrong
  c <- tab[2, 1]  # baseline wrong, model correct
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
    Baseline = baseline_col,
    Comparison = col,
    Both_Correct = a,
    Baseline_Correct_Other_Wrong = b,
    Baseline_Wrong_Other_Correct = c,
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

cat("\nResults saved to:", out_path, "\n")
