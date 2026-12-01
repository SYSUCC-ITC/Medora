library(readxl)
library(ggplot2)
library(dplyr)
library(patchwork)

file_path <- "data3.xlsx"

data_raw <- read_excel(file_path, sheet = 1)

if(!"Category" %in% names(data_raw)){
  stop("Column 'Category' does not exist in the data. Please check column names.")
}

all_categories <- unique(data_raw$Category[!is.na(data_raw$Category)])
cat("Found the following Category classes:\n")
print(all_categories)
cat(sprintf("There are %d categories. Including the combined plot, %d subplots will be generated.\n",
            length(all_categories), length(all_categories) + 1))

developer_colors <- c(
  "Healthcare Professionals Only" = "#c85e62",
  "Healthcare Professional-Led & Engineer-Supported" = "#f59c7c",
  "Engineer-Led & Healthcare Professional-Supported" = "#fded95"
)

plot_pie <- function(data, title){
  plot_data <- data %>%
    group_by(Developer) %>%
    summarise(count = n(), .groups = "drop") %>%
    mutate(percentage = count / sum(count) * 100,
           label = paste0(count, "\n(", round(percentage, 1), "%)"))
  
  p <- ggplot(plot_data, aes(x = "", y = count, fill = Developer)) +
    geom_bar(stat = "identity", width = 1, alpha = 0.8) +
    coord_polar(theta = "y") +
    geom_text(aes(label = label), 
              position = position_stack(vjust = 0.5), 
              size = 3,
              hjust = 0.5,
              vjust = 0.5,
              lineheight = 1.2) +
    scale_fill_manual(values = developer_colors) +
    labs(title = title) +
    theme_void() +
    theme(legend.position = "none",
          plot.title = element_text(hjust = 0.5, size = 10))
  return(p)
}

total_plot <- plot_pie(data_raw, title = "All Categories Combined")

category_plots <- list()
for(category_name in all_categories){
  subset_data <- data_raw %>% filter(Category == category_name)
  if(nrow(subset_data) == 0) next
  p <- plot_pie(subset_data, title = category_name)
  category_plots <- append(category_plots, list(p))
}

all_plots <- c(list(total_plot), category_plots)
n_plots <- length(all_plots)

if(n_plots == 6){
  combined <- wrap_plots(all_plots, ncol = 3)
} else {
  cat(sprintf("Actually generated %d subplots; they will be arranged automatically.\n", n_plots))
  combined <- wrap_plots(all_plots)
}

print(combined)
ggsave("combined_Developer.pdf", plot = combined, width = 8, height = 4, dpi = 300)



data_raw <- read_excel(file_path, sheet = 1)

if(!"Category" %in% names(data_raw)){
  stop("Column 'Category' does not exist in the data. Please check column names.")
}
if(!"Developer" %in% names(data_raw)){
  stop("Column 'Developer' does not exist in the data. Please check column names.")
}

data_raw <- data_raw %>%
  mutate(Developer = case_when(
    Developer == "Healthcare Professionals Only" ~ "HCPs Only",
    Developer == "Healthcare Professional-Led & Engineer-Supported" ~ "HCPs-led & Eng-sup",
    Developer == "Engineer-Led & Healthcare Professional-Supported" ~ "Eng-led & HCPs-sup",
    TRUE ~ Developer
  ))

developer_colors <- c(
  "HCPs Only" = "#c85e62",
  "HCPs-led & Eng-sup" = "#f59c7c",
  "Eng-led & HCPs-sup" = "#fded95"
)

total_data <- data_raw %>%
  group_by(Developer) %>%
  summarise(count = n(), .groups = "drop") %>%
  mutate(percentage = count / sum(count) * 100,
         label = paste0(count, " (", round(percentage, 1), "%)"))

total_plot <- ggplot(total_data, aes(x = "", y = count, fill = Developer)) +
  geom_bar(stat = "identity", width = 1, alpha = 0.8) +
  coord_polar(theta = "y") +
  geom_text(aes(label = label), 
            position = position_stack(vjust = 0.5), 
            size = 3.5) +
  scale_fill_manual(values = developer_colors, 
                    name = "Developer Type") +
  labs(title = "All Categories Combined") +
  theme_void() +
  theme(legend.position = "right",
        legend.title = element_text(size = 10),
        legend.text = element_text(size = 9),
        plot.title = element_text(hjust = 0.5, size = 12, face = "bold"))

print(total_plot)

ggsave("total_Developer_pie.pdf", plot = total_plot, width = 7, height = 5, dpi = 300)





