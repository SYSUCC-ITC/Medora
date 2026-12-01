library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)

data <- read_csv("Fig3-d-cancer.csv")

cancer_info <- data %>%
  select(cancer_type, number) %>%
  distinct() %>%
  arrange(desc(number))

cancer_type_order <- cancer_info$cancer_type
cancer_type_with_sample <- paste0(cancer_info$cancer_type, " (N=", cancer_info$number, ")")

label_map <- setNames(cancer_type_with_sample, cancer_type_order)

custom_colors <- c(
  "T stage" = "#CAE0CA",
  "N stage" = "#839FBF", 
  "M stage" = "#F1AEA7"
)

plot_data <- data %>%
  select(cancer_type, `T`, `N`, `M`) %>%
  pivot_longer(cols = -cancer_type, 
               names_to = "Metric", 
               values_to = "Agreement_Rate") %>%
  mutate(
    cancer_type_label = label_map[cancer_type],
    cancer_type_label = factor(cancer_type_label, levels = cancer_type_with_sample),
    Metric = factor(Metric, 
                    levels = c("T", "N", "M"),
                    labels = c("T stage", "N stage", "M stage"))
  ) %>%
  filter(!is.na(cancer_type_label), !is.na(Metric))

y_lower_limit <- 0.7
max_agreement <- max(plot_data$Agreement_Rate, na.rm = TRUE)
y_upper_limit <- max(1.0, max_agreement * 1.05)

p <- ggplot(plot_data, aes(x = cancer_type_label, y = Agreement_Rate, fill = Metric)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = custom_colors, name = "Metric") +
  labs(
    y = "Accuracy (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    axis.text.y = element_text(size = 8),
    axis.title.x = element_blank(),
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.15, "cm"),
    legend.position = "top"
  ) +
  scale_y_continuous(
    labels = function(x) sprintf("%.0f", x * 100),
    breaks = seq(0.5, 1.0, by = 0.1)
  ) +
  coord_cartesian(ylim = c(y_lower_limit, y_upper_limit))

print(p)

ggsave("TNM_agreement_by_cancer.pdf", p, width = 4, height = 4)