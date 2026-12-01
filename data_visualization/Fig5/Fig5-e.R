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
COL   <- 29
OUT   <- "fig5-e_acceptability_bar"

FONT     <- "Arial"
SHOW_N   <- TRUE
SHOW_YAX <- TRUE
W        <- 2
H        <- 3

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

LV  <- c("Yes, acceptable", "No, unacceptable")
PAL <- setNames(c(unname(PAL_MAIN[["peach"]]),
                  unname(PAL_MAIN[["blue"]])), LV)
PAL <- setNames(alpha(unname(PAL), 0.7), names(PAL))

raw <- read_excel(FILE, sheet = SHEET)
v   <- trimws(as.character(raw[[COL]]))
miss <- setdiff(unique(v[!is.na(v)]), LV)
if (length(miss))
  stop(sprintf("Q24 has unmapped responses: %s", paste(miss, collapse = " | ")))

N_TOT <- length(v)
dat <- tibble(resp = factor(v, levels = LV)) %>%
  count(resp, name = "n") %>%
  tidyr::complete(resp, fill = list(n = 0)) %>%
  mutate(pct = 100 * n / N_TOT)

cat(sprintf("N = %d\n", N_TOT))
print(as.data.frame(dat))

lab_txt <- if (SHOW_N)
  sprintf("%.1f%%\n(n = %d)", dat$pct, dat$n) else sprintf("%.1f%%", dat$pct)

p <- ggplot(dat, aes(x = resp, y = pct, fill = resp)) +
  geom_col(width = 0.58, colour = NA) +
  geom_text(aes(label = lab_txt),
            vjust = -0.35, size = 3.0, lineheight = 1.1,
            colour = "black", family = FONT) +
  scale_fill_manual(values = PAL, guide = "none") +
  scale_x_discrete(labels = c("Yes,\nacceptable", "No,\nunacceptable")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, 0.02)),
                     labels = function(x) paste0(x, "%")) +
  labs(x = NULL, y = if (SHOW_YAX) "Respondents (%)" else NULL) +
  theme_minimal(base_family = FONT, base_size = 8.4) +
  theme(
    panel.grid        = element_blank(),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),
    panel.border      = element_blank(),

    axis.line         = element_line(colour = "black", linewidth = 0.35),
    axis.ticks        = element_line(colour = "black", linewidth = 0.35),
    axis.ticks.length = unit(0.12, "cm"),

    axis.text.x        = element_text(size = 8.2, colour = "black",
                                      lineheight = 1.12, margin = margin(t = 6)),
    axis.text.y        = if (SHOW_YAX)
      element_text(size = 7.4, colour = "black")
    else element_blank(),
    axis.title.y       = if (SHOW_YAX)
      element_text(size = 7.8, colour = "black",
                   margin = margin(r = 5))
    else element_blank(),

    axis.line.y        = if (SHOW_YAX)
      element_line(colour = "black", linewidth = 0.35)
    else element_blank(),
    axis.ticks.y       = if (SHOW_YAX)
      element_line(colour = "black", linewidth = 0.35)
    else element_blank(),

    legend.position    = "none",
    plot.caption       = element_text(size = 6.3, colour = GREY, hjust = 0,
                                      lineheight = 1.2, margin = margin(t = 7)),
    plot.margin        = margin(t = 8, r = 8, b = 4, l = 4)
  )

ggsave(paste0(OUT, ".pdf"), p, width = W, height = H, device = cairo_pdf)
cat(sprintf("saved %s.pdf / .png\n", OUT))
