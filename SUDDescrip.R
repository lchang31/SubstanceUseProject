# Load packages
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

# Import data
data <- read_excel("Results.xlsx")

# Look at the data
head(data)
str(data)

data <- data %>%
  rename(
    characteristic = 1,
    response = 2,
    count = 3
  )

head(data)

data <- data %>%
  mutate(
    likert = case_when(
      response == "Strongly disagree" ~ 1,
      response == "Somewhat disagree" ~ 2,
      response == "Neither agree nor disagree" ~ 3,
      response == "Somewhat agree" ~ 4,
      response == "Strongly agree" ~ 5
    )
  )

summary_stats <- data %>%
  group_by(characteristic) %>%
  summarise(
    n = sum(count),
    mean_likert = weighted.mean(likert, count),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_likert))

summary_stats

expanded_data <- data %>%
  uncount(count)

expanded_data <- expanded_data %>%
  mutate(
    likert = factor(
      likert,
      levels = 1:5,
      ordered = TRUE
    )
  )

median_stats <- expanded_data %>%
  group_by(characteristic) %>%
  summarise(
    median = median(as.numeric(likert)),
    Q1 = quantile(as.numeric(likert), 0.25),
    Q3 = quantile(as.numeric(likert), 0.75),
    .groups = "drop"
  ) %>%
  arrange(desc(median))

median_stats

# Percent agreement 
agreement <- data %>%
  group_by(characteristic) %>%
  summarise(
    total = sum(count),
    agree_n = sum(count[likert >= 4]),
    percent_agree = 100 * agree_n / total,
    .groups = "drop"
  ) %>%
  arrange(desc(percent_agree))

agreement

# Diverging plot 
diverging_data <- likert_plot %>%
  mutate(
    plot_percent = case_when(
      response == "Strongly disagree" ~ -percent,
      response == "Somewhat disagree" ~ -percent,
      response == "Neither agree nor disagree" ~ percent,
      response == "Somewhat agree" ~ percent,
      response == "Strongly agree" ~ percent
    )
  )

ggplot(
  diverging_data,
  aes(
    x = plot_percent,
    y = characteristic,
    fill = response
  )
) +
  scale_fill_manual(
    values = c(
      "Strongly disagree" = "#E8A0A0",          # pastel red
      "Somewhat disagree" = "#F4C2B8",          # pastel salmon
      "Neither agree nor disagree" = "#D9D9D9", # light gray
      "Somewhat agree" = "#A8D8C8",             # pastel green
      "Strongly agree" = "#79B9A5"               # deeper pastel green
    )
  )+
  geom_col(width = 0.75) +
  geom_vline(
    xintercept = 0,
    linewidth = 0.5
  ) +
  scale_x_continuous(
    labels = function(x) paste0(abs(x), "%")
  ) +
  labs(
    x = "Percentage of respondents",
    y = "Patient characteristic",
    fill = "Response",
    title = "Perceived Characteristics of 'Drug-Seeking Behavior'",
    subtitle = "Disagreement shown to the left and agreement to the right"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.y = element_blank()
  )


# Agreement plot 
ggplot(
  plot_data,
  aes(
    x = percent_agree,
    y = characteristic
  )
) +
  geom_col(
    fill = "#A8D8C8",
    width = 0.7
  ) +
  
  scale_x_continuous(
    limits = c(0, 90),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.08))
  ) +
  
  labs(
    x = "Respondents agreeing (%)",
    y = "Patient characteristic",
    title = "Perceived Characteristics of 'Drug-Seeking Behavior'",
  ) +
  
  theme_minimal() +
  
  theme(
    panel.grid.major.y = element_blank()
  )



  