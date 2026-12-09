library(dplyr)
library(readr)
library(ggplot2)
library(lubridate)
library(tidyr)
library(scales)

load <- function(file, sector_label) {
  read_csv(file, show_col_types = FALSE) |>
    mutate(sector = sector_label)
}

df <- bind_rows(
  load("off_merged_filings.csv",  "Office"),
  load("office_inact_merged.csv", "Office"),
  load("res_merged_filings.csv",  "Residential"),
  load("res_inact_merged.csv",    "Residential")
)

var <- "env_per_1k"   # or "env_hits", "n_words"

plot_df <- df |>
  mutate(year  = year(filing_date),
         value = .data[[var]]) |>
  filter(is.finite(value), form %in% c("10-K", "10-Q"), year >= 2001)

summ <- plot_df |>
  group_by(form, sector, year) |>
  summarise(Median = median(value),
            Q1     = quantile(value, 0.25),
            Q3     = quantile(value, 0.75),
            n      = n(),
            .groups = "drop")

summ_long <- summ |>
  pivot_longer(c(Median, Q1, Q3), names_to = "stat", values_to = "value") |>
  mutate(stat = factor(stat, levels = c("Median", "Q1", "Q3")))

p <- ggplot(summ_long,
            aes(x = year, y = value,
                colour = form, linetype = stat,
                group = interaction(form, stat))) +
  geom_line(linewidth = 1) +
  geom_point(data = filter(summ_long, stat == "Median"),
             aes(shape = form), size = 1.8) +
  facet_wrap(~ sector, nrow = 1, scales = "fixed") +  
  scale_y_continuous(
    breaks       = breaks_width(0.5),
    minor_breaks = breaks_width(0.05)
  ) +
  scale_colour_manual(values = c("10-K" = "#1f77b4", "10-Q" = "#d62728")) +
  scale_linetype_manual(
    values = c(Median = "solid", Q1 = "dashed", Q3 = "dotdash"),
    labels = c(Median = "Median", Q1 = "1st quartile", Q3 = "3rd quartile")
  ) +
  labs(x = "Filing year", y = "Environmental Disclosure",
       title = "Distribution of Environmental Disclosure",
       colour = "Form", shape = "Form", linetype = "Statistic") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom",
        legend.key.width = unit(2, "cm"),
        panel.grid.minor.y = element_blank())

p
