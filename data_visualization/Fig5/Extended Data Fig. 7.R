suppressPackageStartupMessages({
  library(readxl); library(ggplot2); library(scales)
})

try(Sys.setlocale("LC_CTYPE", ""), silent = TRUE)

FILE  <- "Survey_data.xlsx"
.f    <- list.files(".", pattern = "^Survey_data\\.xlsx$")
.f    <- .f[!grepl("^~\\$", .f)]
if (length(.f)) FILE <- .f[1]
SHEET <- "Sheet1"
OUT   <- "Extended Data Fig. 7"

CATS <- c(
  Time          = 32,
  Functionality = 33,
  Training      = 34,
  Others        = 35
)

PAL <- c(Time          = "#839FBF",
         Functionality = "#CAE0CA",
         Training      = "#FFC89D",
         Others        = "#F1AEA7")

raw    <- read_excel(FILE, sheet = SHEET)
N_TOT  <- nrow(raw)

freq <- vapply(CATS, function(cc) {
  v <- trimws(as.character(raw[[cc]]))
  bad <- setdiff(unique(v[!is.na(v) & v != ""]), c("0", "1"))
  if (length(bad))
    stop("Q27 columns must be 0/1 coded; unexpected values: ",
         paste(bad, collapse = " | "))
  sum(v == "1", na.rm = TRUE)
}, integer(1))

df <- tibble::tibble(word = names(CATS),
                     freq = unname(freq),
                     prop = freq / N_TOT)

cat(sprintf("N = %d (multi-select, percentages do not sum to 100)\n", N_TOT))
print(as.data.frame(df))

df <- df[order(df$prop), ]
df$word <- factor(df$word, levels = df$word)

X_MAX <- max(0.45, ceiling(max(df$prop) * 100 / 5) * 5 / 100 + 0.1)

p <- ggplot(df, aes(x = prop, y = word, fill = word)) +
  geom_col(width = 0.65, colour = NA) +
  geom_text(aes(label = sprintf("%d (%.1f%%)", freq, prop * 100)),
            hjust = -0.08, size = 4.0, colour = "black") +
  scale_fill_manual(values = PAL, guide = "none") +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    breaks = seq(0, 1, by = 0.1),
    limits = c(0, X_MAX),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(x = "Respondents (%)", y = NULL) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "none",
    axis.line       = element_line(colour = "black"),
    axis.ticks      = element_line(colour = "black"),
    axis.text.x     = element_text(colour = "black"),
    axis.text.y     = element_text(size = 11, colour = "black"),
    axis.title.x    = element_text(size = 12),
    axis.title.y    = element_blank()
  )

ggsave(paste0(OUT, ".pdf"), p, width = 7, height = 4, device = cairo_pdf)
cat(sprintf("saved %s.pdf\n", OUT))
