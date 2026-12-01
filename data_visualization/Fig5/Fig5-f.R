suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(ggplot2); library(tibble)
  library(stringr)
})

try(Sys.setlocale("LC_CTYPE", ""), silent = TRUE)

FILE  <- "Survey_data.xlsx"
.f    <- list.files(".", pattern = "^Survey_data\\.xlsx$")
.f    <- .f[!grepl("^~\\$", .f)]
if (length(.f)) FILE <- .f[1]
SHEET <- "Sheet1"
COL   <- 30
OUT   <- "fig5-f_latency_preference_bar"

FONT     <- "Arial"
SHOW_N   <- TRUE
W        <- 4
H        <- 1.6
WRAP     <- 112

PAL_MAIN <- c(
  cyan   = "#839FBF",
  blue   = "#CAE0CA",
  green  = "#ffe19e",
  yellow = "#FFC89D",
  peach  = "#F1AEA7",
  mauve  = "#c85e62",
  salmon = "#B17F9F"
)

INK  <- "#2B2B2B"
GREY <- "#6E6E6E"
GRID <- "#E6ECF1"

LV <- c("Within 10 seconds", "Within 30 seconds", "Within 1 minute",
        "Within 2 minutes",  "Within 5 minutes")

PAL <- setNames(rep(unname(PAL_MAIN["cyan"]), length(LV)), LV)
PAL <- setNames(alpha(unname(PAL), 0.7), names(PAL))
LAB <- c("< 10 s", "< 30 s", "< 1 min", "< 2 min", "< 5 min")

raw <- read_excel(FILE, sheet = SHEET)
v   <- trimws(as.character(raw[[COL]]))
miss <- setdiff(unique(v[!is.na(v)]), LV)
if (length(miss))
  stop(sprintf("Q25 has unmapped responses: %s", paste(miss, collapse = " | ")))

N_TOT <- length(v)
dat <- tibble(resp = factor(v, levels = LV)) %>%
  count(resp, name = "n") %>%
  tidyr::complete(resp, fill = list(n = 0)) %>%
  mutate(pct  = 100 * n / N_TOT,
         cum  = cumsum(pct),
         lab  = if (SHOW_N) sprintf("%.1f%%  (n = %d)", pct, n)
         else sprintf("%.1f%%", pct))

cat(sprintf("N = %d\n", N_TOT))
print(as.data.frame(dat %>% mutate(resp = as.character(resp))), digits = 3)
cat(sprintf("cumulative <= 30 s: %.1f%%   <= 1 min: %.1f%%   total: %.1f%%\n",
            dat$cum[2], dat$cum[3], dat$cum[5]))

YLV <- rev(LV)
dat <- dat %>% mutate(y = factor(as.character(resp), levels = YLV),
                      xlab = factor(as.character(resp), levels = LV))
X_MAX <- max(45, ceiling(max(dat$pct) / 5) * 5 + 10)

p <- ggplot(dat, aes(x = pct, y = y, fill = resp)) +
  geom_col(width = 0.66, colour = NA) +
  geom_text(aes(x = pct + 0.9, label = lab),
            hjust = 0, size = 2.95, colour = "black", family = FONT) +
  scale_fill_manual(values = PAL, guide = "none") +
  scale_y_discrete(labels = rev(LAB)) +
  scale_x_continuous(limits = c(0, X_MAX), expand = c(0, 0),
                     breaks = seq(0, 100, 10),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Respondents (%)", y = "Preferred time to completion") +
  theme_minimal(base_family = FONT, base_size = 8.4) +
  theme(
    panel.grid        = element_blank(),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    panel.border      = element_blank(),

    axis.line         = element_line(colour = "black", linewidth = 0.35),
    axis.ticks        = element_line(colour = "black", linewidth = 0.35),
    axis.ticks.length = unit(0.12, "cm"),

    axis.text.y        = element_text(size = 8.2, colour = "black"),
    axis.text.x        = element_text(size = 7.4, colour = "black"),
    axis.title.x       = element_text(size = 7.8, colour = "black",
                                      margin = margin(t = 5)),
    axis.title.y       = element_text(size = 7.8, colour = "black",
                                      margin = margin(r = 6)),

    legend.position    = "none",
    plot.caption       = element_text(size = 6.3, colour = GREY, hjust = 0,
                                      lineheight = 1.2, margin = margin(t = 7)),
    plot.margin        = margin(t = 8, r = 8, b = 4, l = 4)
  )

ggsave(paste0(OUT, ".pdf"), p, width = W, height = H, device = cairo_pdf)
cat(sprintf("saved %s.pdf / .png\n", OUT))
