library(readxl)
library(dplyr)
library(ggplot2)
library(scales)

file_path <- "Fig3-e-data.xlsx"
df <- read_excel(file_path, sheet = "Sheet1")

dat <- df %>%
  select(AI, Gold_standard) %>%
  mutate(
    AI = trimws(as.character(AI)),
    Gold_standard = trimws(as.character(Gold_standard))
  ) %>%
  filter(
    !is.na(AI), !is.na(Gold_standard),
    AI != "", Gold_standard != ""
  )

overall_total <- nrow(dat)
overall_correct <- sum(dat$AI == dat$Gold_standard)
overall_accuracy <- overall_correct / overall_total

high_dat <- dat %>% filter(Gold_standard == "High")
high_total <- nrow(high_dat)
high_correct <- sum(high_dat$AI == high_dat$Gold_standard)
high_accuracy <- high_correct / high_total

low_dat <- dat %>% filter(Gold_standard == "Low")
low_total <- nrow(low_dat)
low_correct <- sum(low_dat$AI == low_dat$Gold_standard)
low_accuracy <- low_correct / low_total

data <- data.frame(
  Method = c("Total", "High risk", "Low risk"),
  Accurate_Count = c(overall_correct, high_correct, low_correct),
  Total_Count = c(overall_total, high_total, low_total),
  Accuracy_Rate = c(overall_accuracy, high_accuracy, low_accuracy)
) %>%
  mutate(
    Percentage = percent(Accuracy_Rate),
    Label = paste0(Accurate_Count, "/", Total_Count, "\n", Percentage)
  )

data$Method <- factor(data$Method, levels = c("Total", "High risk", "Low risk"))

P <- ggplot(data, aes(x = Method, y = Accuracy_Rate, fill = Method)) +
  geom_bar(stat = "identity", width = 0.6, alpha = 0.6) +
  geom_text(aes(label = Label), vjust = -0.3, size = 3) +
  scale_y_continuous(
    limits = c(0, 1.05),
    breaks = seq(0, 1, 0.2),
    labels = function(x) x * 100,
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(y = "Accuracy (%)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
    legend.position = "none",
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 9),
    axis.text = element_text(size = 9),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks = element_line(color = "black")
  ) +
  scale_fill_manual(values = c("#4CAF50", "#00ACC1", "#1E88E5"))

print(P)

ggsave("Accuracy.pdf", P, width = 3, height = 3.5)