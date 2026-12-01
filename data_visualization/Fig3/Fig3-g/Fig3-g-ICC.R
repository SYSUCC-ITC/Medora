# If packages are not installed, run first:
# install.packages(c("readxl", "irr"))

library(readxl)
library(irr)

file <- "Fig3-g-DC instructions Agent_ICC.xlsx"
raw <- read_excel(file, sheet = "Three_Raters_Combined")
raw <- as.data.frame(raw)

# Column indices for the three raters (A/B/C) of dimensions 1-8
dims <- list(
  "1.Accurate"       = c(3, 4, 5),
  "2.Cited"          = c(6, 7, 8),
  "3.Comprehensible" = c(9, 10, 11),
  "4.Organized"      = c(12, 13, 14),
  "5.Succinct"       = c(15, 16, 17),
  "6.Synthesized"    = c(18, 19, 20),
  "7.Thorough"       = c(21, 22, 23),
  "8.Useful"         = c(24, 25, 26)
)

to_num <- function(x) suppressWarnings(as.numeric(x))

# ICC(3,k) function for a single dimension
calc_icc_3k <- function(dat3, dim_name) {
  dat3 <- as.data.frame(dat3)
  dat3[] <- lapply(dat3, to_num)
  n_raw <- nrow(dat3)
  dat3 <- dat3[complete.cases(dat3), , drop = FALSE]
  n_ok <- nrow(dat3)
  names(dat3) <- c("PhysicianA", "PhysicianB", "PhysicianC")

  fit <- icc(
    dat3,
    model = "twoway",      # two-way
    type  = "consistency", # consistency -> ICC(3,k)
    unit  = "average"      # average raters -> k
  )

  # Format ICC with its 95% CI as a single string
  icc_95ci <- sprintf(
    "%.3f (%.3f - %.3f)",
    fit$value,
    fit$lbound,
    fit$ubound
  )

  data.frame(
    Dimension  = dim_name,
    N_raw      = n_raw,
    N_included = n_ok,
    ICC        = fit$value,
    lower95    = fit$lbound,
    upper95    = fit$ubound,
    ICC_95CI   = icc_95ci,
    F          = fit$Fvalue,
    df1        = fit$df1,
    df2        = fit$df2,
    p          = fit$p.value,
    stringsAsFactors = FALSE
  )
}

# 1. Compute ICC(3,k) for dimensions 1-8 separately
res_list <- lapply(names(dims), function(nm) {
  calc_icc_3k(raw[, dims[[nm]], drop = FALSE], nm)
})
res_dims <- do.call(rbind, res_list)

# 2. Total score of dimensions 1-8 per rater
cols_A <- c(3, 6, 9, 12, 15, 18, 21, 24)
cols_B <- c(4, 7, 10, 13, 16, 19, 22, 25)
cols_C <- c(5, 8, 11, 14, 17, 20, 23, 26)

raw_num <- raw
raw_num[, c(cols_A, cols_B, cols_C)] <- lapply(
  raw_num[, c(cols_A, cols_B, cols_C)],
  to_num
)

total_df <- data.frame(
  PhysicianA_total = rowSums(raw_num[, cols_A, drop = FALSE]),
  PhysicianB_total = rowSums(raw_num[, cols_B, drop = FALSE]),
  PhysicianC_total = rowSums(raw_num[, cols_C, drop = FALSE])
)

# Total-score ICC(3,k)
res_total <- calc_icc_3k(total_df, "Total dimensions 1-8")

# 3. Combine results
res_all <- rbind(res_dims, res_total)

res_all$Agreement_level <- cut(
  res_all$ICC,
  breaks = c(-Inf, 0.50, 0.75, 0.90, Inf),
  labels = c("Poor", "Moderate", "Good", "Excellent"),
  right = FALSE
)

# Reorder columns so the formatted ICC_95CI is prominent
res_all <- res_all[, c(
  "Dimension", "N_raw", "N_included",
  "ICC_95CI", "Agreement_level",
  "ICC", "lower95", "upper95",
  "F", "df1", "df2", "p"
)]

cat("\n===== ICC(3,k) agreement results for dimensions 1-8 and total score =====\n")
print(res_all, digits = 4, row.names = FALSE)

# 4. Save
out_file <- "PDSQI9_Dimensions1-8_and_Total_ICC3k_Consistency.csv"
write.csv(res_all, out_file, row.names = FALSE, fileEncoding = "UTF-8")
cat("\nResults saved to:", out_file, "\n")
