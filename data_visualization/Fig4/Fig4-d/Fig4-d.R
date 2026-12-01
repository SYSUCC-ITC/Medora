# ==================== VTE ====================
library(ggplot2)
library(dplyr)
library(readxl)

# Read data
file_path <- "Fig4-VTE.xlsx"
data <- read_excel(file_path, sheet = 1)

# Fix Model order (kept unchanged)
model_levels <- c(
  "RUN1", "RUN2", "RUN3", "Plain model",
  "Admission only", "Qwen235b", "Qwen3.8-27b", "DeepSeekFlash V4.1"
)

# Plot data (no TNM filtering needed)
plot_data_VTE <- data %>%
  mutate(Model = trimws(Model)) %>%
  filter(!is.na(Model), !is.na(Accuracy)) %>%
  mutate(Model = factor(Model, levels = model_levels))

# ==================== Plot ====================
p_VTE <- ggplot(plot_data_VTE, aes(x = Model, y = Accuracy)) +
  geom_bar(stat = "identity", fill = "#FFC89D", width = 0.7) +
  labs(y = "Accuracy (%)", title = "VTE risk assessment") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    axis.text.y = element_text(size = 8),
    axis.title.x = element_blank(),
    plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.15, "cm"),
    legend.position = "none"
  ) +
  scale_y_continuous(
    labels = function(x) sprintf("%.0f", x * 100),
    breaks = seq(0.5, 1.0, by = 0.1)
  ) +
  coord_cartesian(ylim = c(0.5, 1.0))

print(p_VTE)
ggsave("VTE_accuracy.pdf", p_VTE, width = 3, height = 4)
