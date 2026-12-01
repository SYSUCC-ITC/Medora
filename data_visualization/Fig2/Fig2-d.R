library(tidyverse)
library(readxl)
library(scales)

file_path <- "data4.xlsx"

df <- read_excel(file_path, sheet = "Sheet1", guess_max = 100000)

df <- df %>%
  mutate(Month = as.character(Month)) %>%
  mutate(Month = ifelse(nchar(Month) > 7, substr(Month, 1, 7), Month))

month_levels <- sort(unique(df$Month))

df <- df %>% mutate(Month = factor(Month, levels = month_levels))

monthly_total <- df %>%
  filter(!is.na(Month), !is.na(Runs)) %>%
  select(Month, Runs) %>%
  arrange(Month)

sheet3 <- df %>%
  filter(!is.na(Month), !is.na(Agent_cum)) %>%
  select(Month, Agent_cum) %>%
  arrange(Month)

y_bottom  <- 40
y_top     <- 300000
log_range <- log10(y_top) - log10(y_bottom)

z_max <- 100

sheet3 <- sheet3 %>%
  mutate(bar_top = 10^(log10(y_bottom) + (Agent_cum / z_max) * log_range))

z_breaks <- seq(0, z_max, by = 20)

p <- ggplot() +
  geom_rect(
    data = sheet3,
    aes(xmin = as.numeric(Month) - 0.35,
        xmax = as.numeric(Month) + 0.35,
        ymin = y_bottom,
        ymax = bar_top),
    fill = "#2874A6", alpha = 0.30
  ) +
  geom_line(data = monthly_total, aes(x = Month, y = Runs, group = 1),
            color = "#B03A2E", linewidth = 0.8) +
  geom_point(data = monthly_total, aes(x = Month, y = Runs),
             color = "#B03A2E", shape = 21, fill = "white",
             size = 2.2, stroke = 1.1) +
  geom_text(data = monthly_total,
            aes(x = Month, y = Runs, label = format(Runs, big.mark = ",")),
            vjust = -0.9, size = 2.2, color = "grey30") +
  geom_text(data = sheet3,
            aes(x = Month, y = bar_top, label = Agent_cum),
            vjust = -0.6, size = 2.2, color = "#1F618D") +
  annotation_logticks(
    sides = "l", linewidth = 0.4,
    short = unit(0.08, "cm"), mid = unit(0.15, "cm"), long = unit(0.22, "cm")
  ) +
  scale_y_log10(
    breaks = c(100, 1000, 10000, 100000),
    labels = c("100", "1,000", "10,000", "100,000"),
    limits = c(y_bottom, y_top),
    expand = expansion(mult = c(0, 0.10)),
    sec.axis = sec_axis(
      ~ (log10(.) - log10(y_bottom)) / log_range * z_max,
      name   = "Cumulative agents",
      breaks = z_breaks
    )
  ) +
  scale_x_discrete(drop = FALSE) +
  labs(x = NULL, y = "Monthly runs") +
  theme_classic(base_size = 10) +
  theme(
    axis.text.x        = element_text(angle = 45, hjust = 1, size = 7.5),
    axis.line.y.left    = element_line(color = "black"),
    axis.ticks.y.left   = element_line(color = "black"),
    axis.text.y.left    = element_text(color = "black"),
    axis.title.y.left   = element_text(color = "black"),
    axis.ticks.length.y = unit(0.22, "cm"),
    panel.grid.major.y = element_line(linetype = "dashed",
                                      linewidth = 0.3, color = "grey80"),
    axis.line.y.right   = element_line(color = "black"),
    axis.ticks.y.right  = element_line(color = "black"),
    axis.text.y.right   = element_text(color = "black"),
    axis.title.y.right  = element_text(color = "black")
  )

print(p)

ggsave("Figure_a_Total_Monthly_Usage.pdf", p,
       width = 7, height = 4.5, device = cairo_pdf)