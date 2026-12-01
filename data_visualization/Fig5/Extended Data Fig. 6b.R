suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2)
  library(stringr); library(tibble); library(patchwork)
})

try(Sys.setlocale("LC_CTYPE", ""), silent = TRUE)

FILE  <- "Survey_data.xlsx"
.f    <- list.files(".", pattern = "^Survey_data\\.xlsx$")
.f    <- .f[!grepl("^~\\$", .f)]
if (length(.f)) FILE <- .f[1]
SHEET <- "Sheet1"
OUT   <- "Extended Data Fig. 6b"

FONT  <- "Arial"
SHOW_QNO  <- TRUE
BAR_H     <- 0.62
W         <- 6.55
H         <- 5.2

LAB_LEVELS <- c("Agree", "Strongly agree")
MIN_LABEL  <- 4
LAB_N      <- FALSE
LAB_SIZE   <- 2.85
LAB_DEC    <- 1

PAL_MAIN <- c(blue     = "#1E88E5",
              cyan     = "#00ACC1",
              green    = "#4CAF50",
              bluegrey = "#839FBF",
              peach    = "#FFC89D",
              salmon   = "#F1AEA7",
              palegreen= "#CAE0CA",
              mauve    = "#B17F9F")

INK     <- "#2B2B2B"
GREY    <- "#6E6E6E"
GRID    <- "#E6ECF1"

LV <- c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree")

COL_SHARED <- c("Strongly disagree" = unname(PAL_MAIN[["blue"]]),
                "Disagree"          = unname(PAL_MAIN[["cyan"]]),
                "Neutral"           = unname(PAL_MAIN[["palegreen"]]),
                "Agree"             = unname(PAL_MAIN[["peach"]]),
                "Strongly agree"    = unname(PAL_MAIN[["salmon"]]))

DIM <- "Efficiency & Clinical Value"

COLS <- 17:21
raw  <- read_excel(FILE, sheet = SHEET)
N_TOT <- nrow(raw)

items <- tibble(
  q   = 12:16,
  lab = c("Less time collecting and organising information",
          "Reduces repetitive work",
          "Improves completeness / standardisation of outputs",
          "Results helpful for actual clinical work",
          "Reduces my workload"),
  col = COLS
)

cnt <- bind_rows(lapply(seq_len(nrow(items)), function(i) {
  v <- trimws(as.character(raw[[items$col[i]]]))
  tibble(q     = items$q[i],
         level = factor(LV, levels = LV),
         n     = vapply(LV, function(L) sum(v == L, na.rm = TRUE), numeric(1)))
}))

chk <- cnt %>% group_by(q) %>% summarise(s = sum(n), .groups = "drop")
if (any(chk$s != N_TOT))
  warning("some items do not sum to N, check the raw data: ",
          paste(chk$q[chk$s != N_TOT], collapse = ", "))

dat <- cnt %>%
  group_by(q) %>%
  mutate(pct  = n / sum(n) * 100,
         xmax = cumsum(pct),
         xmin = xmax - pct,
         xmid = (xmin + xmax) / 2) %>%
  ungroup() %>%
  left_join(items, by = "q")

y_of <- c(5, 4, 3, 2, 1)
names(y_of) <- as.character(12:16)
dat$y <- y_of[as.character(dat$q)]

BREAKS <- c(5, 4, 3, 2, 1)
lab_item <- paste0(if (SHOW_QNO) paste0("Q", items$q, "   ") else "",
                   str_wrap(items$lab, 30))

.lum <- function(h) {
  m <- col2rgb(h) / 255
  m <- ifelse(m <= 0.04045, m / 12.92, ((m + 0.055) / 1.055) ^ 2.4)
  as.numeric(0.2126 * m[1] + 0.7152 * m[2] + 0.0722 * m[3])
}
lab_seg <- dat %>%
  filter(as.character(level) %in% LAB_LEVELS, pct >= MIN_LABEL) %>%
  mutate(fill  = unname(COL_SHARED[as.character(level)]),
         txt   = if (LAB_N) sprintf(paste0("%.", LAB_DEC, "f%%\n(n = %d)"), pct, n)
                 else       sprintf(paste0("%.", LAB_DEC, "f%%"), pct),
         tcol  = vapply(fill, function(h) if (.lum(h) < 0.42) "white" else INK,
                        character(1)))

p <- ggplot(dat) +
  geom_rect(aes(xmin = xmin, xmax = xmax,
                ymin = y - BAR_H / 2, ymax = y + BAR_H / 2,
                fill = level),
            colour = "white", linewidth = 0.75) +
  geom_text(data = lab_seg,
            aes(x = xmid, y = y, label = txt),
            colour = lab_seg$tcol, size = LAB_SIZE, fontface = "bold",
            family = FONT, vjust = 0.5, lineheight = 0.92) +
  scale_fill_manual(values = COL_SHARED, guide = "none") +
  scale_x_continuous(limits = c(0, 100), expand = c(0, 0),
                     breaks = seq(0, 100, 25)) +
  scale_y_continuous(limits = c(0.30, 5.70), expand = c(0, 0),
                     breaks = BREAKS, labels = lab_item) +
  labs(x = "Respondents (%)", y = NULL, title = DIM) +
  theme_minimal(base_family = FONT, base_size = 8.4) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(colour = GRID, linewidth = 0.35),
    panel.border       = element_rect(colour = "#D7DEE5", fill = NA, linewidth = 0.4),
    axis.text.y        = element_text(size = 7.4, colour = INK, lineheight = 1.05,
                                      margin = margin(r = 5)),
    axis.text.x        = element_text(size = 7.4, colour = INK),
    axis.title.x       = element_text(size = 7.8, colour = INK, margin = margin(t = 5)),
    plot.title         = element_text(size = 9.8, face = "bold",
                                      colour = unname(PAL_MAIN[["green"]]),
                                      margin = margin(b = 2)),
    plot.title.position = "plot",
    legend.position    = "none",
    plot.margin        = margin(t = 6, r = 8, b = 2, l = 4)
  )

key <- tibble(level = factor(LV, levels = LV),
              fill  = unname(COL_SHARED[LV]))

LEG_TXT_AUTO <- TRUE
leg_tcol <- if (LEG_TXT_AUTO) {
  ifelse(vapply(key$fill, .lum, numeric(1)) < 0.42, "white", INK)
} else rep(INK, nrow(key))

leg <- ggplot(key, aes(x = level, y = 1)) +
  geom_tile(aes(fill = fill), width = 0.94, height = 0.66,
            colour = "white", linewidth = 0.8) +
  geom_text(aes(label = paste0("Score=", as.integer(level))),
            size = 2.2, fontface = "bold", colour = leg_tcol, family = FONT) +
  scale_fill_identity() +
  scale_x_discrete(labels = c("Strongly\ndisagree", "Disagree", "Neutral",
                              "Agree", "Strongly\nagree"),
                   expand = c(0.005, 0.005)) +
  scale_y_continuous(expand = c(0.02, 0.02)) +
  theme_void(base_family = FONT) +
  theme(axis.text.x = element_text(size = 7.1, colour = INK, lineheight = 0.92,
                                   margin = margin(t = 3)),
        plot.margin  = margin(t = 4, r = 8, b = 2, l = 4))

fig <- p / leg + plot_layout(heights = c(1, 0.10))

ggsave(paste0(OUT, ".pdf"), fig, width = W, height = H, device = cairo_pdf)
ggsave(paste0(OUT, ".png"), fig, width = W, height = H, dpi = 600, bg = "white")

cat(sprintf("saved %s.pdf / .png   (N = %d, %d items)\n", OUT, N_TOT, nrow(items)))
