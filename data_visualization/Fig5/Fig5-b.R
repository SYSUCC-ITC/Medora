pkgs <- c("readxl", "dplyr", "ggplot2", "scales")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressMessages({
  library(readxl); library(dplyr); library(ggplot2); library(scales)
})

XLSX  <- "Survey_data.xlsx"
SHEET <- "Sheet1"
COL   <- 7
OUT   <- "fig5-b_usage_frequency_donut"
FONT  <- "Arial"

R_BASE <- 2.0
R_W    <- 1.0
HOLE   <- 1.52

PAL_MAIN <- c(
  cyan      = "#839FBF",
  blue      = "#CAE0CA",
  green     = "#ffe19e",
  yellow  = "#FFC89D",
  peach     = "#F1AEA7",
  mauve     = "#c85e62",
  salmon    = "#B17F9F"

)
INK  <- "#2B2B2B"
GREY <- "#6E6E6E"

LV <- c("Less than once a month",
        "1-3 times per month",
        "1-2 times per week",
        "3-5 times per week",
        "Almost every day",
        "Multiple times a day")

PAL <- setNames(
  unname(PAL_MAIN[c("blue", "cyan", "green", "yellow", "peach", "mauve")]),
  LV
)
PAL <- setNames(alpha(unname(PAL), 0.7), names(PAL))
if (!file.exists(XLSX)) XLSX <- list.files(pattern = "\\.xlsx$")[1]
stopifnot(!is.na(XLSX))
raw <- read_excel(XLSX, sheet = SHEET)

vals <- trimws(as.character(raw[[names(raw)[COL]]]))
vals <- vals[!is.na(vals) & vals != "" & vals != "NA"]

extra <- setdiff(unique(vals), LV)
if (length(extra)) warning("Unexpected answer(s) appended: ", paste(extra, collapse = ", "))

dat <- tibble(freq = vals) %>%
  count(freq, name = "n") %>%
  mutate(freq = factor(freq, levels = c(intersect(LV, unique(vals)), extra))) %>%
  mutate(pct = n / sum(n) * 100) %>%
  arrange(freq)

N_TOT <- sum(dat$n)
dat <- dat %>% mutate(frac = n / sum(n),
                      ypos = cumsum(frac) - frac / 2)

p <- ggplot(dat, aes(x = R_BASE, y = frac, fill = freq)) +
  geom_col(width = R_W, colour = "white", linewidth = 1.1) +
  annotate("rect", xmin = 0, xmax = HOLE, ymin = 0, ymax = 1,
           fill = "white", colour = NA) +
  annotate("text", x = 0, y = 0, label = "Total", vjust = 1.1,
           fontface = "bold", size = 4.4, colour = INK, family = FONT) +
  annotate("text", x = 0, y = 0, label = sprintf("(n = %d)", N_TOT), vjust = 2.9,
           size = 3.4, colour = GREY, family = FONT) +
  coord_polar(theta = "y", start = 0, direction = -1, clip = "off") +
  xlim(0, R_BASE + R_W / 2 + 0.05) +
  scale_fill_manual(values = PAL, breaks = levels(dat$freq), name = NULL) +
  labs(title = "Usage frequency of the LLM assistant",
       subtitle = sprintf("N = %d respondents", N_TOT)) +
  theme_void(base_family = FONT) +
  theme(
    plot.title    = element_text(face = "bold", size = 11.5, colour = INK,
                                 hjust = 0, margin = margin(b = 2)),
    plot.subtitle = element_text(size = 8.8, colour = GREY, hjust = 0,
                                 margin = margin(b = 4)),
    plot.margin   = margin(8, 8, 6, 8),
    legend.position      = "bottom",
    legend.direction     = "horizontal",
    legend.text          = element_text(size = 8.2, colour = INK,
                                        margin = margin(r = 10)),
    legend.key.size      = unit(0.33, "cm"),
    legend.key.spacing.y = unit(0.16, "cm"),
    legend.key.spacing.x = unit(0.10, "cm"),
    legend.margin        = margin(t = 2, b = 0)
  ) +
  guides(fill = guide_legend(nrow = 4, byrow = FALSE,
                             override.aes = list(colour = NA)))

W <- 4.90; H <- 4.55
ggsave(paste0(OUT, ".pdf"), p, width = W, height = H,
       device = cairo_pdf, bg = "white")

print(as.data.frame(dat %>% select(freq, n, pct)), digits = 3)
cat(sprintf("\nTotal N = %d  ->  %s.pdf\n", N_TOT, OUT))
