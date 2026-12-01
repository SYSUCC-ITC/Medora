library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggalluvial)
library(stringr)

file_path <- "Fig4-f.xlsx"
df <- read_excel(file_path, sheet = "Sheet1")
names(df) <- trimws(names(df))

cols <- c("Agent", "Error Detectability",
          "Error Cause Classification", "Error Severity")

df4 <- df %>%
  select(all_of(cols)) %>%
  mutate(across(everything(), as.character)) %>%
  mutate(across(everything(), str_trim)) %>%
  filter(
    !is.na(Agent), Agent != "",
    !is.na(`Error Detectability`), `Error Detectability` != "",
    !is.na(`Error Cause Classification`), `Error Cause Classification` != "",
    !is.na(`Error Severity`), `Error Severity` != ""
  )

df4 <- df4 %>%
  mutate(
    `Error Cause Classification` = str_wrap(`Error Cause Classification`, width = 40),
    `Error Severity` = str_wrap(`Error Severity`, width = 15)
  )

df_count <- df4 %>%
  count(
    Agent,
    `Error Detectability`,
    `Error Cause Classification`,
    `Error Severity`,
    name = "Freq"
  )

df_lodes <- df_count %>%
  to_lodes_form(
    axes = cols,
    id = "alluvium",
    key = "Layer",
    value = "Category"
  )

strata_label <- df_count %>%
  pivot_longer(
    cols = all_of(cols),
    names_to = "Layer",
    values_to = "Category"
  ) %>%
  group_by(Layer, Category) %>%
  summarise(N = sum(Freq), .groups = "drop") %>%
  group_by(Layer) %>%
  mutate(
    Pct   = N / sum(N) * 100,
    Label = if_else(
      Layer == "Agent",
      paste0(Category, "\n(N=", N, ")"),
      paste0(Category, "\n(", sprintf("%.1f%%", Pct), ")")
    )
  ) %>%
  ungroup()

df_lodes <- df_lodes %>%
  left_join(strata_label %>% select(Layer, Category, Label),
            by = c("Layer", "Category"))

main_order <- c(
  "No Harm",
  "Easy",
  "Mild",
  "Moderate",
  "Difficult",
  "Severe",
  "Tumor Staging Det Agent",
  "VTE(Padua) Agent",
  "Trial Enroll QC Agen"
)

other_cats <- sort(setdiff(unique(df_lodes$Category), main_order))
all_levels <- c(main_order, other_cats)

df_lodes$Category <- factor(df_lodes$Category, levels = all_levels)
df_lodes$Layer    <- factor(df_lodes$Layer,    levels = cols)

layer_base_colors <- c(
  "Agent"                      = "#839FBF",
  "Error Detectability"        = "#CAE0CA",
  "Error Cause Classification" = "#FFC89D",
  "Error Severity"             = "#F1AEA7"
)

alpha_min <- 0.3
alpha_max <- 0.9

df_lodes$Key <- paste(df_lodes$Layer, df_lodes$Category, sep = " || ")

color_map <- c()
alpha_map <- c()
for (lyr in cols) {
  cats <- levels(droplevels(df_lodes$Category[df_lodes$Layer == lyr]))
  n <- length(cats)
  shades <- rep(layer_base_colors[lyr], n)
  names(shades) <- paste(lyr, cats, sep = " || ")
  color_map <- c(color_map, shades)
  
  alphas <- seq(alpha_min, alpha_max, length.out = n)
  names(alphas) <- paste(lyr, cats, sep = " || ")
  alpha_map <- c(alpha_map, alphas)
}

df_lodes$AlphaVal <- as.numeric(alpha_map[df_lodes$Key])

p <- ggplot(
  df_lodes,
  aes(
    x = Layer,
    stratum = Category,
    alluvium = alluvium,
    y = Freq,
    fill = Key,
    alpha = AlphaVal
  )
) +
  geom_flow(
    lode.guidance = "frontback",
    width = 0.1,
    color = "grey70"
  ) +
  geom_stratum(
    width = 0.4,
    color = "grey30"
  ) +
  geom_text(
    stat = "stratum",
    aes(label = Label, alpha = NULL),
    size = 2,
    check_overlap = FALSE
  ) +
  scale_fill_manual(values = color_map) +
  scale_alpha_identity() +
  scale_x_discrete(
    limits = cols,
    labels = c(
      "Agent",
      "Error\nDetectability",
      "Error Cause\nClassification",
      "Error\nSeverity"
    )
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    axis.text.x  = element_text(size = 8, color = "black"),
    axis.text.y  = element_blank(),
    axis.title   = element_blank(),
    panel.grid   = element_blank(),
    legend.position = "none",
    plot.title    = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5)
  )

print(p)

ggsave(
  filename = "sankey_plot.pdf",
  plot     = p,
  width    = 12,
  height   = 4,
  device   = cairo_pdf
)