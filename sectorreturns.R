sector_monthly <- monthly %>%
  group_by(sector, month) %>%
  summarise(sector_ret = mean(ret, na.rm = TRUE), .groups = "drop")

sector_avg <- sector_monthly %>%
  group_by(sector) %>%
  summarise(
    avg_monthly_ret = mean(sector_ret, na.rm = TRUE),
    sd_monthly_ret  = sd(sector_ret, na.rm = TRUE),
    n_months        = n(),
    .groups = "drop"
  )
sector_avg

library(dplyr)

monthly %>%
  group_by(sector) %>%
  summarise(
    avg_ret = mean(ret, na.rm = TRUE),
    n_obs   = sum(!is.na(ret)),
    .groups = "drop"
  )

