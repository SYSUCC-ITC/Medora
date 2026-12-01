pkgs <- c("readxl", "dplyr", "ggplot2", "scales", "stringr")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

suppressMessages({
  library(readxl); library(dplyr); library(ggplot2); library(scales); library(stringr)
})

XLSX <- "Survey_data.xlsx"
SHEET <- "Sheet1"
COL   <- 1
OUT   <- "fig5-a_occupation_donut"

FONT <- "Arial"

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

PAL <- setNames(
  unname(PAL_MAIN[c("cyan", "blue", "green", "yellow",
                    "peach", "mauve", "salmon")]),
  c("Physician", "Nurse", "Researcher", "Other",
    "Administrator / manager", "Medical technician", "Pharmacist")
)
PAL <- setNames(alpha(unname(PAL), 0.7), names(PAL))
CYAN_COL <- unname(PAL_MAIN["cyan"])
PAL <- setNames(
  ifelse(unname(PAL) == CYAN_COL,
         alpha(unname(PAL), 0.3),
         alpha(unname(PAL), 0.7)),
  names(PAL)
)

if (!file.exists(XLSX)) XLSX <- list.files(pattern = "\\.xlsx$")[1]
stopifnot(!is.na(XLSX))

raw <- read_excel(XLSX, sheet = SHEET)

dat <- raw %>%
  transmute(occ = trimws(as.character(.data[[names(raw)[COL]]]))) %>%
  filter(!is.na(occ), occ != "", occ != "NA") %>%
  count(occ, name = "n") %>%
  mutate(pct = n / sum(n) * 100) %>%
  arrange(desc(n)) %>%
  mutate(occ = factor(occ, levels = occ))

N_TOT <- sum(dat$n)
missing <- setdiff(levels(dat$occ), names(PAL))
if (length(missing)) stop("Add colour(s) for: ", paste(missing, collapse = ", "))

dat <- dat %>%
  mutate(frac = n / sum(n),
         ypos = cumsum(frac) - frac / 2)

p <- ggplot(dat, aes(x = 2, y = frac, fill = occ)) +
  geom_col(width = R_W, colour = "white", linewidth = 1.1) +
  annotate("rect", xmin = 0, xmax = HOLE, ymin = 0, ymax = 1,
           fill = "white", colour = NA) +
  annotate("text", x = 0, y = 0, label = "Total", vjust = 1.1,
           fontface = "bold", size = 4.4, colour = INK, family = FONT) +
  annotate("text", x = 0, y = 0, label = sprintf("(n = %d)", N_TOT), vjust = 2.9,
           size = 3.4, colour = GREY, family = FONT) +
  coord_polar(theta = "y", start = 0, direction = -1, clip = "off") +
  xlim(0, R_BASE + R_W / 2 + 0.05) +
  scale_fill_manual(values = PAL, breaks = levels(dat$occ), name = NULL) +
  labs(title = "Profession distribution",
       subtitle = sprintf("N = %d respondents", N_TOT)) +
  theme_void(base_family = FONT) +
  theme(
    plot.title      = element_text(face = "bold", size = 11.5, colour = INK,
                                   hjust = 0, margin = margin(b = 2)),
    plot.subtitle   = element_text(size = 8.8, colour = GREY, hjust = 0,
                                   margin = margin(b = 4)),
    plot.margin     = margin(8, 8, 6, 8),
    legend.position = "bottom",
    legend.direction    = "horizontal",
    legend.text         = element_text(size = 8.2, colour = INK,
                                       margin = margin(r = 9)),
    legend.key.size     = unit(0.33, "cm"),
    legend.key.spacing.y = unit(0.16, "cm"),
    legend.key.spacing.x = unit(0.10, "cm"),
    legend.margin       = margin(t = 2, b = 0)
  ) +
  guides(fill = guide_legend(ncol = 2, byrow = FALSE,
                             override.aes = list(colour = NA)))

W <- 4.30; H <- 4.35
ggsave(paste0(OUT, ".pdf"), p, width = W, height = H,
       device = cairo_pdf, bg = "white")

print(as.data.frame(dat %>% select(occ, n, pct)), digits = 3)
cat(sprintf("\nTotal N = %d  ->  %s.pdf\n", N_TOT, OUT))
