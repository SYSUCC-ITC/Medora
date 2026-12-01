pkgs <- c("readxl", "dplyr", "ggplot2", "scales", "stringr", "forcats")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressMessages({
  library(readxl); library(dplyr); library(ggplot2)
  library(scales); library(stringr); library(forcats)
})

XLSX   <- "Survey_data.xlsx"
SHEET  <- "Sheet1"
COLS   <- c(8:13)
OUT    <- "fig5-c_agent_types_bar"
FONT   <- "Arial"
SHOW_N <- TRUE
WRAP   <- 20

PAL_MAIN <- c(
  blue   = "#839FBF", cyan  = "#489cd3", green = "#CAE0CA",
  yellow = "#fded95", peach = "#FFC89D", mauve = "#F1AEA7",
  salmon = "#c85e62"
)
INK  <- "#2B2B2B"; GREY <- "#6E6E6E"; GRID <- "#E6ECF1"

FILL_BAR <- alpha("#CAE0CA", 0.7)

LAB <- c(
  "Medical record generation / organization",
  "Clinical decision-making",
  "Medical quality management / control",
  "Doctor-patient communication",
  "Treatment risk and prognosis assessment",
  "Other"
)

if (!file.exists(XLSX)) XLSX <- list.files(pattern = "\\.xlsx$")[1]
stopifnot(!is.na(XLSX))
raw <- read_excel(XLSX, sheet = SHEET)

N_TOT <- nrow(raw)
cnt <- vapply(COLS, function(j) sum(as.numeric(raw[[j]]) == 1, na.rm = TRUE), numeric(1))

dat <- tibble(Item = LAB[seq_along(COLS)], n = as.integer(cnt)) %>%
  mutate(pct = n / N_TOT * 100) %>%
  arrange(desc(pct))

lv_desc <- dat$Item
dat$Item <- factor(dat$Item, levels = lv_desc)

p <- ggplot(dat, aes(x = Item, y = pct)) +
  geom_col(fill = FILL_BAR, width = 0.72, colour = NA) +
  geom_text(aes(y = pct + 1.6,
                label = if (SHOW_N) sprintf("%.1f%%\n(n = %d)", pct, n)
                else sprintf("%.1f%%", pct)),
            vjust = 0, size = 2.9, fontface = "bold", colour = INK,
            family = FONT, lineheight = 0.9) +
  scale_y_continuous(limits = c(0, 80), expand = c(0, 0),
                     breaks = seq(0, 80, 20),
                     labels = function(x) paste0(x, "%")) +
  scale_x_discrete(labels = function(x) str_wrap(x, WRAP)) +
  labs(x = NULL, y = "Respondents (%)") +
  theme_classic(base_family = FONT, base_size = 10) +
  theme(
    plot.title    = element_text(face = "bold", size = 11.5, colour = INK,
                                 hjust = 0, margin = margin(b = 2)),
    plot.subtitle = element_text(size = 8.6, colour = GREY, hjust = 0,
                                 margin = margin(b = 8)),

    axis.title.y  = element_text(size = 9.2, colour = "black",
                                 margin = margin(r = 7)),

    axis.text.y   = element_text(size = 8.6, colour = "black"),
    axis.text.x   = element_text(size = 8.4, colour = "black",
                                 lineheight = 0.95, vjust = 0.9),

    axis.line     = element_line(colour = "black", linewidth = 0.35),
    axis.ticks    = element_line(colour = "black", linewidth = 0.35),
    axis.ticks.length = unit(0.12, "cm"),

    panel.grid        = element_blank(),
    panel.grid.major  = element_blank(),
    panel.grid.minor  = element_blank(),

    plot.margin   = margin(8, 10, 8, 6)
  )

W <- 3.9; H <- 3
ggsave(paste0(OUT, ".pdf"), p, width = W, height = H,
       device = cairo_pdf, bg = "white")

print(as.data.frame(dat %>% mutate(Item = as.character(Item))), digits = 3)
cat(sprintf("\nDenominator N = %d  (total selections = %d)  ->  %s.pdf\n",
            N_TOT, sum(dat$n), OUT))
