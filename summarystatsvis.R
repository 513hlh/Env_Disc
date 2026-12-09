library(dplyr)
library(readr)
library(tidyr)

#  Load and stack
load <- function(file, sector) {
  read_csv(file, show_col_types = FALSE) |>
    mutate(sector = sector)
}

df <- bind_rows(
  load("controls_office.csv",     "Office"),
  load("controls_inactoffice.csv","Office"),
  load("controls_res.csv",        "Residential"),
  load("controls_inactres.csv",   "Residential")
)

# Transformations
df <- df |>
  mutate(debt_asset  = SHORT_AND_LONG_TERM_DEBT / BS_TOT_ASSET,
         log_mkt     = log(HISTORICAL_MARKET_CAP),
         oper_margin = OPER_MARGIN,
         log_ltd     = log(BS_LT_BORROW))

df <- df |>
  arrange(equity, date) |>
  group_by(equity) |>
  mutate(ffo_growth = (SALES_REV_TURN - lag(SALES_REV_TURN)) / lag(SALES_REV_TURN)) |>
  ungroup()

vars <- c("debt_asset", "log_mkt", "oper_margin", "log_ltd", "ffo_growth")

winsorize <- function(x, p = 0.05) {
  x[!is.finite(x)] <- NA                       #
  lims <- quantile(x, c(p, 1 - p), na.rm = TRUE)
  pmin(pmax(x, lims[1]), lims[2])
}

df <- df |>
  mutate(across(all_of(vars), winsorize))
#  Summary table 
vars   <- c("debt_asset", "log_ltd", "ffo_growth", "oper_margin", "log_mkt")
labels <- c("Total Debt to Total Assets",
            "Log Long-term Debt",
            "Growth in Funds from Operations (FFO)",
            "Operating Profit Margin",
            "Log Market Capitalization")
make_table <- function(center_fn, digits = 3) {
  all_df <- bind_rows(mutate(df, sector = "All Sectors"), df)
  
  all_df |>
    select(sector, all_of(vars)) |>
    pivot_longer(-sector, names_to = "variable", values_to = "value") |>
    group_by(sector, variable) |>
    summarise(est = center_fn(value[is.finite(value)]),
              sd  = sd(value[is.finite(value)]),
              .groups = "drop") |>
    mutate(est = sprintf(paste0("%.", digits, "f"), est),
           sd  = sprintf(paste0("(%.", digits, "f)"), sd),
           variable = factor(variable, levels = vars, labels = labels)) |>
    pivot_longer(c(est, sd), names_to = "row", values_to = "cell") |>
    mutate(row = factor(row, levels = c("est", "sd"))) |>
    pivot_wider(names_from = sector, values_from = cell) |>
    arrange(variable, row) |>
    mutate(Variable = ifelse(row == "est", as.character(variable), "")) |>
    select(Variable, `All Sectors`, Residential, Office)
}

mean_table   <- make_table(mean)
median_table <- make_table(median)

print(mean_table,   n = Inf)
print(median_table, n = Inf)

write_csv(mean_table,   "summary_mean.csv")
write_csv(median_table, "summary_median.csv")
C:\Users\513hl\OneDrive\Documents
