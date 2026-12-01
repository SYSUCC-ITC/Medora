
library(readxl)
library(irr)
library(irrCAC)

# ==================== Input file path ====================
file_path <- "Fig4-Trial Enroll QC-agreement.xlsx"
out_dir <- dirname(file_path)

# Read Sheet1
dat <- read_excel(file_path, sheet = 1)

# ==================== Rater columns to analyze ====================
cols <- c("RUN1", "RUN2", "RUN3")

missing_cols <- setdiff(cols, names(dat))
if (length(missing_cols) > 0) {
  stop(paste("Columns not found:", paste(missing_cols, collapse = ", ")))
}

df <- dat[, cols]

# ==================== Convert character to integer codes ====================
to_num <- function(x) {
  x <- as.matrix(x)
  lev <- sort(unique(as.vector(x)))
  matrix(match(x, lev), nrow = nrow(x), ncol = ncol(x), dimnames = dimnames(x))
}

mat <- to_num(df)

# ==================== Utility functions ====================
# Safe single-value extraction, avoids NA-coercion warnings from as.numeric
safe_num <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  suppressWarnings(as.numeric(as.vector(unlist(x)))[1])
}

# Supports numeric matrix / data.frame / character "0.123-0.456" CI formats
extract_ci <- function(ci_obj) {
  v <- suppressWarnings(as.numeric(as.vector(unlist(ci_obj))))
  if (length(v) >= 2 && all(!is.na(v[1:2]))) return(v[1:2])
  if (is.character(ci_obj)) {
    nums <- regmatches(ci_obj, gregexpr("-?[0-9]+(\\.[0-9]+)?", ci_obj))[[1]]
    nums <- suppressWarnings(as.numeric(nums))
    nums <- nums[!is.na(nums)]
    if (length(nums) >= 2) return(nums[1:2])
  }
  c(NA_real_, NA_real_)
}

# Back-derive the asymptotic CI from Kappa and Z
kappa_ci <- function(k, z, conf_level = 0.95) {
  if (is.na(k) || is.na(z) || !is.finite(z) || z == 0)
    return(c(lower = NA_real_, upper = NA_real_, se = NA_real_))
  se <- abs(k / z)
  zc <- qnorm(1 - (1 - conf_level) / 2)
  c(lower = k - zc * se, upper = k + zc * se, se = se)
}

# Robust CSV writer: warns and falls back to a timestamped filename if the target is locked by Excel / Viewer
safe_write_csv <- function(df, path, fileEncoding = "UTF-8") {
  d <- dirname(path)
  if (!dir.exists(d)) stop(sprintf("Output directory does not exist: %s", d))
  if (file.access(d, 2) != 0) stop(sprintf("No write permission for output directory: %s", d))

  if (file.exists(path)) {
    ok <- tryCatch({ file.remove(path); TRUE },
                   warning = function(w) FALSE, error = function(e) FALSE)
    if (!ok) {
      stop(sprintf(
        "Cannot overwrite file (it may be open in Excel or RStudio Viewer):\n  %s\nPlease close the file and retry.",
        path))
    }
  }

  tryCatch({
    write.csv(df, path, row.names = FALSE, fileEncoding = fileEncoding)
    message("Written: ", path)
    path
  }, error = function(e) {
    alt <- sub("\\.csv$",
               paste0("_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
               path)
    write.csv(df, alt, row.names = FALSE, fileEncoding = fileEncoding)
    message("Failed to write to the original path; saved to: ", alt,
            "\nReason: ", conditionMessage(e))
    alt
  })
}

# ==================== 1. Fleiss' Kappa (exact 95% CI via irrCAC) ====================
fleiss_cac <- fleiss.kappa.raw(mat, conflev = 0.95)
est <- fleiss_cac$est
# str(est)   # uncomment to inspect the structure if it differs across versions
ci_vals <- extract_ci(est$conf.int)

fleiss_df <- data.frame(
  Method     = "Fleiss Kappa (irrCAC)",
  N_raters   = ncol(mat),
  N_cases    = nrow(mat),
  Kappa      = safe_num(est$coeff.val),
  SE         = safe_num(est$coeff.se),
  CI_lower   = ci_vals[1],
  CI_upper   = ci_vals[2],
  P_value    = safe_num(est$p.value),
  stringsAsFactors = FALSE
)

# ==================== 2. Pairwise Cohen's Kappa (asymptotic 95% CI) ====================
cohen_df <- do.call(rbind, lapply(combn(cols, 2, simplify = FALSE), function(p) {
  res <- kappa2(to_num(df[, p]), weight = "unweighted")
  ci  <- kappa_ci(res$value, res$statistic)
  data.frame(
    Rater1    = p[1],
    Rater2    = p[2],
    N_cases   = res$subjects,
    Kappa     = res$value,
    SE        = unname(ci["se"]),
    CI_lower  = unname(ci["lower"]),
    CI_upper  = unname(ci["upper"]),
    Z         = res$statistic,
    P_value   = res$p.value,
    stringsAsFactors = FALSE
  )
}))

# ==================== Output CSVs (robust version) ====================
safe_write_csv(fleiss_df, file.path(out_dir, "Fleiss_Kappa_Prescreen.csv"))
safe_write_csv(cohen_df,  file.path(out_dir, "Cohen_Kappa_Prescreen_pairwise.csv"))

# ==================== View results ====================
print(fleiss_df)
print(cohen_df)
