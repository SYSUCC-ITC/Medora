
library(readxl)
library(irr)
library(irrCAC)

file_path <- "Fig4-TNM-agreement.xlsx"
out_dir <- dirname(file_path)
dat <- read_excel(file_path, sheet = 1)

dimensions <- c("T_core", "N_core", "M_core")

to_num <- function(x) {
  x <- as.matrix(x)
  lev <- sort(unique(as.vector(x)))
  matrix(match(x, lev), nrow = nrow(x), ncol = ncol(x), dimnames = dimnames(x))
}

fleiss_all <- list()
cohen_all  <- list()

for (dim_name in dimensions) {
  cols <- c(paste0("run1_", dim_name), paste0("run2_", dim_name), paste0("run3_", dim_name))

  if (!all(cols %in% names(dat))) {
    cat("Skipped:", dim_name, "(missing columns)\n")
    next
  }

  df <- dat[, cols]
  mat <- to_num(df)   # convert to numeric for the irr package

  # ---------- 1. Fleiss' Kappa (via irrCAC for confidence intervals) ----------
  # fleiss.kappa.raw expects a matrix or data frame: one rater per column, one case per row
  fleiss_cac <- fleiss.kappa.raw(mat, conflev = 0.95)
  est <- fleiss_cac$est   # extract the result data frame

  fleiss_all[[dim_name]] <- data.frame(
    Dimension     = dim_name,
    Method        = "Fleiss Kappa (irrCAC)",
    N_raters      = ncol(mat),
    N_cases       = nrow(mat),
    Kappa         = est$coeff.val,
    SE            = est$coeff.se,
    CI_lower      = est$conf.int[1],
    CI_upper      = est$conf.int[2],
    P_value       = est$p.value
  )

  # ---------- 2. Pairwise Cohen's Kappa (keeps the original asymptotic CI) ----------
  cohen_all[[dim_name]] <- do.call(rbind, lapply(combn(cols, 2, simplify = FALSE), function(p) {
    sub <- df[, p]
    res <- kappa2(to_num(sub), weight = "unweighted")
    se  <- abs(res$value / res$statistic)
    ci  <- res$value + c(-1, 1) * qnorm(0.975) * se

    data.frame(
      Dimension = dim_name,
      Rater1    = p[1],
      Rater2    = p[2],
      N_cases   = res$subjects,
      Kappa     = res$value,
      SE        = se,
      CI_lower  = ci[1],
      CI_upper  = ci[2],
      Z         = res$statistic,
      P_value   = res$p.value
    )
  }))
}

fleiss_df <- do.call(rbind, fleiss_all)
cohen_df  <- do.call(rbind, cohen_all)

write.csv(fleiss_df, file.path(out_dir, "Fleiss_Kappa_TNM.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cohen_df,  file.path(out_dir, "Cohen_Kappa_TNM_pairwise.csv"), row.names = FALSE, fileEncoding = "UTF-8")

print(fleiss_df)
print(cohen_df)
