library(readxl)
library(ggplot2)
library(dplyr)
library(scales)

wb <- file.path(getwd(), "data5.xlsx")

df_ag <- read_excel(wb, sheet = "Sheet1") %>%
  select(x_raw = 1, y = 2) %>%
  filter(!is.na(x_raw), !is.na(y)) %>%
  arrange(x_raw)

df_us <- read_excel(wb, sheet = "Sheet2") %>%
  select(x_raw = 1, y = 2) %>%
  filter(!is.na(x_raw), !is.na(y)) %>%
  arrange(x_raw)

AG_MAX <- max(df_ag$x_raw)
US_MAX <- max(df_us$x_raw)

K <- US_MAX / AG_MAX

lv <- c("Cost vs. Number of deployed Agents", "Cost vs. Number of Users")

d_line <- bind_rows(
  df_ag %>% transmute(x = x_raw * K, y = y, series = lv[1]),
  df_us %>% transmute(x = x_raw,     y = y, series = lv[2])
) %>% mutate(series = factor(series, levels = lv))

HL_AG <- 77
HL_US <- 2209

pt_ag <- df_ag %>% filter(x_raw == HL_AG)
pt_us <- df_us %>% filter(x_raw == HL_US)
stopifnot(nrow(pt_ag) == 1, nrow(pt_us) == 1)

y_ag <- as.numeric(pt_ag$y); y_us <- as.numeric(pt_us$y)
x_ag_plot <- HL_AG * K
x_us_plot <- HL_US

cat(sprintf("Agents = %d   ->  Cost = %.4f\n", HL_AG, y_ag))
cat(sprintf("Users  = %d  ->  Cost = %.4f\n", HL_US, y_us))
cat(sprintf("Top axis conversion: Agents = Users / %.4f\n", K))

lab_ag <- sprintf("Agents = %s\nCost = %s", comma(HL_AG), comma(y_ag, accuracy = 0.01))
lab_us <- sprintf("Users = %s\nCost = %s",  comma(HL_US), comma(y_us, accuracy = 0.01))

col_vals <- setNames(c("#1B6CA8", "#C0392B"), lv)
col_ag <- unname(col_vals[1]); col_us <- unname(col_vals[2])

make_plot <- function(log_y = TRUE) {
  
  if (log_y) {
    y_scale <- scale_y_log10(name = "Cost (USD)", limits = c(4, 20000),
                             breaks = 10^(1:4), labels = comma)
    y_lab <- c(y_ag * 3.2, y_us * 2.4)
    extra <- annotation_logticks(sides = "l", short = unit(0.08, "cm"),
                                 mid = unit(0.15, "cm"), long = unit(0.25, "cm"))
  } else {
    y_scale <- scale_y_continuous(name = "Cost (USD)", limits = c(0, 17500),
                                  breaks = seq(0, 17500, 2500), labels = comma)
    y_lab <- c(y_ag, y_us) + 0.028 * 17500
    extra <- NULL
  }
  
  d_hl <- tibble(
    x      = c(x_ag_plot, x_us_plot),
    y      = c(y_ag, y_us),
    x_lab  = c(x_ag_plot + 130, x_us_plot),
    y_lab  = y_lab,
    lab    = c(lab_ag, lab_us),
    hjust  = c(0, 0.5),
    series = lv
  )
  
  ggplot(d_line, aes(x = x, y = y, colour = series)) +
    geom_line(linewidth = 1.05) +
    
    geom_point(data = d_hl, aes(x = x, y = y, fill = series),
               inherit.aes = FALSE, shape = 21, colour = "black",
               size = 5, stroke = 1.2, show.legend = FALSE) +
    
    geom_text(data = d_hl, aes(x = x_lab, y = y_lab, label = lab, colour = series,
                               hjust = hjust),
              inherit.aes = FALSE, show.legend = FALSE, vjust = 0,
              size = 3.9, lineheight = 0.95, fontface = "bold") +
    
    scale_x_continuous(
      name = "Number of Users",
      limits = c(0, US_MAX), expand = c(0, 0),
      breaks = seq(0, US_MAX, 500),
      sec.axis = sec_axis(~ .x / K,
                          name = "Number of deployed Agents",
                          breaks = seq(0, AG_MAX, 50),
                          labels = comma)
    ) +
    y_scale +
    scale_colour_manual(values = col_vals, name = NULL) +
    scale_fill_manual(values = col_vals, name = NULL) +
    extra +
    theme_bw(base_size = 13) +
    theme(
      panel.grid.major   = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.border       = element_rect(colour = "black", linewidth = 0.6, fill = NA),
      axis.text          = element_text(colour = "black", size = 11),
      axis.title.x.top   = element_text(size = 12.5, face = "bold", colour = col_ag,
                                        margin = margin(t = 2, b = 6)),
      axis.text.x.top    = element_text(colour = col_ag, size = 10.5),
      axis.title.x.bottom = element_text(size = 12.5, face = "bold", colour = col_us,
                                         margin = margin(t = 6)),
      axis.text.x.bottom  = element_text(colour = col_us, size = 10.5),
      axis.ticks.length   = unit(0.22, "cm"),
      legend.position     = c(0.78, 0.92),
      legend.justification = c(0.5, 1),
      legend.background   = element_rect(colour = "grey70", fill = "white", linewidth = 0.3),
      legend.key          = element_rect(fill = "white", colour = NA),
      legend.text         = element_text(size = 11),
      plot.margin         = margin(12, 14, 10, 10)
    )
}

p_log <- make_plot(log_y = TRUE)
ggsave("cost_dual_axis_logY.pdf", p_log, width = 7, height = 5)