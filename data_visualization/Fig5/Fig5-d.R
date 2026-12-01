suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(ggplot2)
  library(stringr); library(tibble)
})

try(Sys.setlocale("LC_CTYPE", ""), silent = TRUE)

FILE  <- "Survey_data.xlsx"
.f    <- list.files(".", pattern = "^Survey_data\\.xlsx$")
.f    <- .f[!grepl("^~\\$", .f)]
if (length(.f)) FILE <- .f[1]
SHEET <- "Sheet1"
OUT   <- "fig5-d_dimension_scores_bar"

FONT     <- "Arial"
BAR_W    <- 0.52
ERR_MULT <- 1
Y_FROM   <- 1
Y_MAX    <- 5.28
SHOW_VAL <- TRUE
VAL_DEC  <- 2
WRAP     <- 20
W        <- 2.7
H        <- 3

write_csv_utf8 <- function(df, path) {
  tmp <- tempfile(fileext = ".csv")
  utils::write.csv(df, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  txt <- readLines(tmp, encoding = "UTF-8", warn = FALSE)
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(paste0(paste(txt, collapse = "\n"), "\n")), con)
  unlink(tmp)
}

BAR_FILL <- c(
  "Usability & Workflow integration"          = "#839FBF",
  "Efficiency & Clinical Value"               = "#CAE0CA",
  "Accuracy, Safety & Human-AI Collaboration" = "#FFC89D",
  "Overall Acceptance"                        = "#F1AEA7"
)
BAR_ALPHA <- 0.7

INK  <- "#2B2B2B"
GREY <- "#6E6E6E"
GRID <- "#E6ECF1"

DIMS <- c("Usability & Workflow integration",
          "Efficiency & Clinical Value",
          "Accuracy, Safety & Human-AI Collaboration",
          "Overall Acceptance")

LV_AGREE <- c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree")

SCALE <- list(
  "17" = c("Almost every time", "Often", "Sometimes",
           "Occasionally (noticed once or twice)", "Never"),
  "18" = LV_AGREE,
  "19" = c("Essentially needs to be redone", "Extensive revision",
           "Moderate revision", "Minor revision", "No revision"),
  "20" = LV_AGREE,
  "21" = c("Always", "Often", "Sometimes", "Occasionally", "Never"),
  "22" = c("Extremely Unsatisfied", "Unsatisfied", "Neutral", "Satisfied", "Extremely Satisfied"),
  "23" = LV_AGREE
)

items <- tibble(
  q   = 9:23,
  col = 14:28,
  dim = c(rep(DIMS[1], 3), rep(DIMS[2], 5),
          rep(DIMS[3], 5), rep(DIMS[4], 2))
)

raw   <- read_excel(FILE, sheet = SHEET)
N_TOT <- nrow(raw)

q7_idx <- grep("How often do you use MEDORA", names(raw), fixed = TRUE)
if (length(q7_idx) > 1L) {
  warning(sprintf("multiple columns match Q7; using the first: %s",
                  names(raw)[q7_idx[1]]))
  q7_idx <- q7_idx[1]
}
if (!length(q7_idx)) {
  warning("Q7 column ('How often do you use MEDORA') not found; ",
          "the item-scores CSV will omit it")
  q7_idx <- NULL
}

S <- sapply(seq_len(nrow(items)), function(i) {
  q  <- items$q[i]
  v  <- trimws(as.character(raw[[items$col[i]]]))
  lv <- if (q <= 16) LV_AGREE else SCALE[[as.character(q)]]
  miss <- setdiff(unique(v[!is.na(v)]), lv)
  if (length(miss))
    stop(sprintf("Q%d has unmapped responses: %s", q, paste(miss, collapse = " | ")))
  match(v, lv)
})
colnames(S) <- as.character(items$q)

n_miss <- sum(is.na(S))
if (n_miss > 0)
  warning(sprintf("%d missing item responses; dimension scores use available items", n_miss))

D <- sapply(DIMS, function(d) {
  cc <- which(items$dim == d)
  rowMeans(S[, cc, drop = FALSE], na.rm = TRUE)
})
D[is.nan(D)] <- NA

summ <- tibble(
  dim  = factor(DIMS, levels = DIMS),
  k    = as.integer(table(factor(items$dim, levels = DIMS))),
  n    = colSums(!is.na(D)),
  mean = colMeans(D, na.rm = TRUE),
  sd   = apply(D, 2, sd, na.rm = TRUE)
) %>%
  mutate(lo = mean - ERR_MULT * sd,
         hi = mean + ERR_MULT * sd)

pooled <- sapply(DIMS, function(d) mean(S[, which(items$dim == d)], na.rm = TRUE))
cat(sprintf("N = %d, missing item responses = %d\n", N_TOT, n_miss))
cat(sprintf("%-42s k  mean   SD    pooled-mean check\n", "dimension"))
for (i in seq_len(nrow(summ)))
  cat(sprintf("%-42s %d  %.3f  %.3f  %.3f\n",
              summ$dim[i], summ$k[i], summ$mean[i], summ$sd[i], pooled[i]))

dat <- summ %>%
  mutate(x   = as.numeric(factor(dim, levels = DIMS)),
         lab = str_wrap(as.character(dim), WRAP))

p <- ggplot(dat) +
  geom_hline(yintercept = 3, linetype = "dashed",
             colour = GREY, linewidth = 0.4) +
  geom_rect(aes(xmin = x - BAR_W / 2, xmax = x + BAR_W / 2,
                ymin = Y_FROM, ymax = mean, fill = dim),
            colour = NA, alpha = BAR_ALPHA) +
  scale_fill_manual(values = BAR_FILL, guide = "none") +
  geom_errorbar(aes(x = x, ymin = lo, ymax = hi),
                width = 0.17, linewidth = 0.6, colour = "#3A3A3A") +
  { if (SHOW_VAL) geom_text(
    data = dat,
    aes(x = x, y = hi + 0.11,
        label = sprintf(paste0("%.", VAL_DEC, "f \u00b1 %.", VAL_DEC, "f"),
                        mean, sd)),
    vjust = 0, size = 2.85, colour = INK, family = FONT) } +
  scale_y_continuous(limits = c(Y_FROM, Y_MAX), breaks = Y_FROM:5,
                     expand = expansion(mult = c(0.012, 0))) +
  scale_x_continuous(breaks = dat$x, labels = dat$lab,
                     expand = expansion(add = 0.62)) +
  labs(x = NULL, y = "Mean score (1\u20135)") +
  theme_minimal(base_family = FONT, base_size = 8.4) +
  theme(
    panel.grid        = element_blank(),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    panel.border      = element_blank(),

    axis.line         = element_line(colour = "black", linewidth = 0.35),
    axis.ticks        = element_line(colour = "black", linewidth = 0.35),
    axis.ticks.length = unit(0.12, "cm"),

    axis.text.x        = element_text(size = 7.1, colour = "black", lineheight = 1.12,
                                      margin = margin(t = 6)),
    axis.text.y        = element_text(size = 7.4, colour = "black"),
    axis.title.y       = element_text(size = 7.8, colour = "black",
                                      margin = margin(r = 5)),
    axis.title.x       = element_blank(),

    legend.position    = "none",
    plot.caption       = element_text(size = 6.3, colour = GREY, hjust = 0,
                                      lineheight = 1.2, margin = margin(t = 7)),
    plot.margin        = margin(t = 8, r = 8, b = 4, l = 4)
  )

ggsave(paste0(OUT, ".pdf"), p, width = W, height = H, device = cairo_pdf)

summ_out <- summ %>%
  mutate(dim = as.character(dim)) %>%
  mutate(across(c(mean, sd, lo, hi), ~ round(.x, 4)))
write_csv_utf8(summ_out, paste0(OUT, "_dimension_scores.csv"))

person_out <- as.data.frame(D) %>%
  mutate(ID = seq_len(nrow(D)), .before = 1)
write_csv_utf8(person_out, paste0(OUT, "_person_scores.csv"))

item_out <- as.data.frame(S)
colnames(item_out) <- paste0("Q", colnames(item_out))
if (!is.null(q7_idx)) {
  q7_df <- as.data.frame(raw[, q7_idx, drop = FALSE])
  item_out <- cbind(q7_df, item_out)
}
item_out <- item_out %>%
  mutate(ID = seq_len(nrow(item_out)), .before = 1)
write_csv_utf8(item_out, paste0(OUT, "_item_scores.csv"))

raw_out <- raw[, items$col, drop = FALSE]
colnames(raw_out) <- paste0("Q", items$q)
raw_out <- as.data.frame(raw_out) %>%
  mutate(ID = seq_len(nrow(raw_out)), .before = 1)
write_csv_utf8(raw_out, paste0(OUT, "_item_raw.csv"))

cat(sprintf(paste0("saved %s.pdf / %s_dimension_scores.csv / ",
                   "%s_person_scores.csv / %s_item_scores.csv / %s_item_raw.csv\n"),
            OUT, OUT, OUT, OUT, OUT))
