# Load required packages
library(readxl)
library(dplyr)
library(ggplot2)
library(scales)

# Read Excel data
file_path <- "Fig3-f-data.xlsx"
df <- read_excel(file_path, sheet = "Sheet1")

# Select relevant columns and clean the data
dat <- df %>%
  select(AI_Judgment, Gold_Standard, Criterion) %>%
  mutate(
    AI_Judgment   = trimws(as.character(AI_Judgment)),
    Gold_Standard = trimws(as.character(Gold_Standard)),
    Criterion     = trimws(as.character(Criterion))
  ) %>%
  filter(
    !is.na(AI_Judgment), !is.na(Gold_Standard), !is.na(Criterion),
    AI_Judgment != "", Gold_Standard != "", Criterion != ""
  )

# Compute overall accuracy
overall_total    <- nrow(dat)
overall_correct  <- sum(dat$AI_Judgment == dat$Gold_Standard)
overall_accuracy <- overall_correct / overall_total

# Compute accuracy grouped by "Criterion"
group_stats <- dat %>%
  group_by(Criterion) %>%
  summarise(
    Accurate_Count = sum(AI_Judgment == Gold_Standard),
    Total_Count    = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Accuracy_Rate = Accurate_Count / Total_Count,
    Percentage    = percent(Accuracy_Rate, accuracy = 0.1),   # one decimal place
    Label         = paste0(Accurate_Count, "/", Total_Count, "\n", Percentage)
  )

# Map criterion values to display labels
group_stats <- group_stats %>%
  mutate(Method = case_when(
    Criterion == "Enrollment Criteria" ~ "Enrollment",
    Criterion == "Exclusion Criteria"  ~ "Exclusion",
    TRUE ~ Criterion
  ))

# Build overall row
overall_row <- data.frame(
  Method         = "Total",
  Accurate_Count = overall_correct,
  Total_Count    = overall_total,
  Accuracy_Rate  = overall_accuracy,
  Percentage     = percent(overall_accuracy, accuracy = 0.1),   # one decimal place
  Label          = paste0(overall_correct, "/", overall_total, "\n",
                          percent(overall_accuracy, accuracy = 0.1))
)

# Merge data
data <- bind_rows(
  overall_row,
  group_stats %>% select(Method, Accurate_Count, Total_Count, Accuracy_Rate, Percentage, Label)
)

# Set factor order for Method
data$Method <- factor(data$Method, levels = c("Total", "Enrollment", "Exclusion"))

data <- data %>%
  mutate(
    Method         = trimws(as.character(Method)),
    Accurate_Count = as.numeric(Accurate_Count),
    Total_Count    = as.numeric(Total_Count),
    Accuracy_Rate  = as.numeric(Accuracy_Rate)
  )

data <- data %>%
  mutate(
    Accuracy_Rate = ifelse(is.na(Accuracy_Rate) | Accuracy_Rate < 0 | Accuracy_Rate > 1,
                           Accurate_Count / Total_Count, Accuracy_Rate)
  )

data <- data %>%
  mutate(
    Percentage = percent(Accuracy_Rate, accuracy = 0.1),
    Label      = paste0(Accurate_Count, "/", Total_Count, "\n", Percentage)
  )

data$Method <- factor(data$Method, levels = c("Total", "Enrollment", "Exclusion"))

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
  scale_fill_manual(values = c("#FFC89D", "#F1AEA7", "#B17F9F"))

print(P)

out_pdf <- "accuracy.pdf"
ggsave(out_pdf, P, width = 3, height = 3.5)
message("Plot saved to: ", out_pdf)
