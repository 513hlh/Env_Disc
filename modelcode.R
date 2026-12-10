library(tidyverse)
library(slider)
library(fixest)
library(sandwich)



window         <- 24
max_stale_days <- 400
min_obs        <- 30
nw_lags        <- 3

controls_vec <- c("debt_asset", "ffo_growth", "OPER_MARGIN", "log_mkt", "lt_debt")

hist_res      <- read_csv("C:/Users/513hl/Downloads/hist_residential.csv", show_col_types = FALSE) |> mutate(sector = "Residential")
hist_inactres <- read_csv("C:/Users/hh3038a/Downloads/hist_inactres.csv", show_col_types = FALSE)         |> mutate(sector = "Residential")
hist_office   <- read_csv("C:/Users/hh3038a/Downloads/hist_office.csv", show_col_types = FALSE)           |> mutate(sector = "Office")
hist_inactoff <- read_csv("C:/Users/hh3038a/Downloads/hist_inactoff.csv", show_col_types = FALSE)         |> mutate(sector = "Office")

daily <- bind_rows(hist_res, hist_inactres, hist_office, hist_inactoff)

daily <- daily |> distinct(equity, date, .keep_all = TRUE)

sector_map <- daily |> distinct(equity, .keep_all = TRUE)

monthly <- daily |>
 mutate(month = ceiling_date(date, "month") - days(1)) |>
 group_by(equity, month) |>
 slice_max(date, n = 1, with_ties = FALSE) |>
 ungroup() |>
 arrange(equity, month) |>
 group_by(equity) |>
 mutate(prev_month_ok = lag(month) == floor_date(month, "month") - days(1),
        ret = if_else(prev_month_ok, price / lag(price) - 1, NA_real_)) |>
 ungroup() |>
 select(equity, month, price, ret) |>
 left_join(sector_map, by = "equity") |>
 mutate(office      = as.numeric(sector == "Office"),
        residential = 1 - office)

ctrl_res      <- read_csv("C:/Users/hh3038a/Downloads/controls_res.csv", show_col_types = FALSE)
ctrl_office   <- read_csv("C:/Users/hh3038a/Downloads/controls_office.csv", show_col_types = FALSE)
ctrl_inactres <- read_csv("C:/Users/hh3038a/Downloads/controls_inactres.csv", show_col_types = FALSE)
ctrl_inactoff <- read_csv("C:/Users/hh3038a/Downloads/controls_inactoffice.csv", show_col_types = FALSE)

df <- bind_rows(ctrl_res, ctrl_office, ctrl_inactres, ctrl_inactoff) |>
 distinct(equity, date, .keep_all = TRUE)

df <- df |>
 mutate(debt_asset = SHORT_AND_LONG_TERM_DEBT / BS_TOT_ASSET,
        log_mkt = log(HISTORICAL_MARKET_CAP),
        lt_debt = log(BS_LT_BORROW)
 )

df <- df |>
 arrange(equity, date) |>
 group_by(equity) |>
 mutate(ffo_growth = (SALES_REV_TURN - lag(SALES_REV_TURN)) / lag(SALES_REV_TURN)) |>
 ungroup()

controls <- df |>
 mutate(across(where(is.numeric), ~ if_else(is.finite(.x), .x, NA_real_))) |>
 select(equity, ctrl_date = date, all_of(controls_vec))

winsorize <- function(x, p = 0.05) {
 cuts <- quantile(x, c(p, 1 - p), na.rm = TRUE)
 pmin(pmax(x, cuts[1]), cuts[2])
}

controls <- controls |>
 mutate(across(all_of(controls_vec), winsorize))



build_panel <- function(forms) {
 f <- filings |> filter(form %in% forms)

 monthly |>
   left_join(f, join_by(equity, closest(month >= filing_date))) |>
   left_join(controls, join_by(equity, closest(month >= ctrl_date))) |>
   mutate(
     env_disc = if_else(as.numeric(month - filing_date) > max_stale_days, NA_real_, env_disc),
     across(all_of(controls_vec),
            ~ if_else(as.numeric(month - ctrl_date) > max_stale_days, NA_real_, .x))
   ) |>
   filter(!is.na(ret))
}

form_sets <- list("10-K" = "10-K",
                 "10-Q" = "10-Q",
                 "Both" = c("10-K", "10-Q"))

panels <- map(form_sets, build_panel)


# MODEL ONE
rhs <- paste(controls_vec, collapse = " + ")

fml1_base <- as.formula(paste("ret ~ env_disc * office +", rhs))
fml1_fe   <- as.formula(paste("ret ~ env_disc * office +", rhs, "| month"))
fml1_off  <- as.formula(paste("ret ~ env_disc * residential +", rhs, "| month"))

run_model1 <- function(fml) map(panels, \(p) feols(fml, data = p, cluster = ~equity))

m1_base <- run_model1(fml1_base)
m1_fe   <- run_model1(fml1_fe)
m1_off  <- run_model1(fml1_off)

show_model1 <- function(models, title) {
 cat("\n=====", title, "=====\n")
 etable(models[["10-K"]], models[["10-Q"]], models[["Both"]],
        headers = c("10-K only", "10-Q only", "Both"))
}

show_model1(m1_base, "Model 1a: baseline")
show_model1(m1_fe,   "Model 1b: month fixed effects")
show_model1(m1_off,  "Model 1c: Office slope (env_disc) with month fixed effects")


# MODEL TWO
ff <- read_csv("C:/Users/513hl/OneDrive/Documents/ff5_monthly.csv.csv",
              skip = 3, col_types = cols(.default = col_character())) |>
 rename(yyyymm = 1) |>
 mutate(yyyymm = str_trim(yyyymm)) |>
 filter(str_detect(yyyymm, "^[0-9]{6}$")) |>
 transmute(month  = ceiling_date(ymd(paste0(yyyymm, "01")), "month") - days(1),
           mkt_rf = as.numeric(`Mkt-RF`) / 100, smb = as.numeric(SMB) / 100,
           hml = as.numeric(HML) / 100, rmw = as.numeric(RMW) / 100,
           cma = as.numeric(CMA) / 100, rf = as.numeric(RF) / 100)

get_betas <- function(w) {
  if (nrow(w) < window) {
    return(tibble(b_mkt = NA_real_, b_smb = NA_real_, b_hml = NA_real_,
                  b_rmw = NA_real_, b_cma = NA_real_))
  }
  b <- coef(lm(ret_excess ~ mkt_rf + smb + hml + rmw + cma, data = w))
  tibble(b_mkt = unname(b["mkt_rf"]), b_smb = unname(b["smb"]), b_hml = unname(b["hml"]),
         b_rmw = unname(b["rmw"]), b_cma = unname(b["cma"]))
}

betas <- monthly |>
  inner_join(ff, by = "month") |>
  mutate(ret_excess = ret - rf) |>
  filter(!is.na(ret_excess)) |>
  arrange(equity, month) |>
  group_by(equity) |>
  group_modify(~ bind_cols(.x, slide_dfr(.x, get_betas, .before = window - 1))) |>
  mutate(across(starts_with("b_"), lag)) |>
  ungroup() |>
  select(equity, month, ret_excess, starts_with("b_"))

prep_stage2 <- function(panel) {
  panel |>
    select(equity, month, office, env_disc, all_of(controls_vec)) |>
    inner_join(betas, by = c("equity", "month")) |>
    filter(!is.na(env_disc)) |>
    group_by(month) |>
    mutate(tier = factor(ntile(env_disc, 3), levels = 1:3,
                         labels = c("Low", "Medium", "High"))) |>
    ungroup()
}

base_terms <- "ret_excess ~ b_mkt + b_smb + b_hml + b_rmw + b_cma"

specs2 <- list(
  "Interact MktRF" = as.formula(paste(base_terms, "+ tier + b_mkt:tier +", rhs)),
  "Interact CMA"   = as.formula(paste(base_terms, "+ tier + b_cma:tier +", rhs)),
  "Interact Both"  = as.formula(paste(base_terms, "+ tier + b_mkt:tier + b_cma:tier +", rhs))
)

specs2_sector <- map(specs2, \(f) update(f, . ~ . + office))

nw_se <- function(x) {
  x <- x[!is.na(x)]
  sqrt(NeweyWest(lm(x ~ 1), lag = nw_lags, prewhite = FALSE)[1, 1])
}

fama_macbeth <- function(data, formula) {
  d_all  <- data |> drop_na(all_of(all.vars(formula)))
  months <- d_all |> group_split(month) |> keep(\(d) nrow(d) >= min_obs)
  message(nrow(d_all), " complete rows; ", length(months), " months with >= ", min_obs, " REITs")
  
  runs <- map(months, safely(\(d) {
    fit <- lm(formula, data = d)
    b <- coef(fit)
    list(
      coefs = tibble(month = d$month[1], term = names(b), est = unname(b)),
      fit_stats = tibble(month = d$month[1], r2 = summary(fit)$r.squared,
                         adj_r2 = summary(fit)$adj.r.squared)
    )
  }))
  errs <- compact(map(runs, "error"))
  if (length(errs) > 0) message(length(errs), " months failed; first error: ", conditionMessage(errs[[1]]))
  
  successful <- compact(map(runs, "result"))
  by_month <- map(successful, "coefs") |> list_rbind()
  fit_stats <- map(successful, "fit_stats") |> list_rbind()
  if (nrow(by_month) == 0) return(tibble())
  
  by_month |>
    arrange(month) |>
    summarise(n_months = sum(!is.na(est)),
              mean  = mean(est, na.rm = TRUE),
              se    = sd(est, na.rm = TRUE) / sqrt(n_months),
              t     = mean / se,
              se_nw = nw_se(est),
              t_nw  = mean / se_nw,
              .by = term) |>
    mutate(avg_r2 = mean(fit_stats$r2, na.rm = TRUE),
           avg_adj_r2 = mean(fit_stats$adj_r2, na.rm = TRUE))
}

run_fm <- function(specs) {
  map(panels, \(p) {
    stage2 <- prep_stage2(p)
    map(specs, \(f) fama_macbeth(stage2, f)) |> list_rbind(names_to = "spec")
  }) |> list_rbind(names_to = "filings")
}

results2        <- run_fm(specs2)
results2_sector <- run_fm(specs2_sector)

print(results2, n = Inf)
print(results2_sector, n = Inf)


spec_labels <- c("Interact MktRF" = "MktRF only",
                 "Interact CMA"   = "CMA only",
                 "Interact Both"  = "Both")
term_order  <- c("b_mkt:tierMedium", "b_mkt:tierHigh", "b_cma:tierMedium", "b_cma:tierHigh")

make_chart <- function(results) {
  results |>
    filter(term %in% term_order) |>
    mutate(cell = sprintf("%+.4f (%.2f)", mean, t_nw)) |>
    select(spec, term, filings, cell) |>
    pivot_wider(names_from = filings, values_from = cell) |>
    arrange(match(spec, names(spec_labels)), match(term, term_order)) |>
    mutate(Spec = recode(spec, !!!spec_labels),
           Spec = if_else(duplicated(Spec), "", Spec)) |>
    select(Spec, Term = term, `10-K`, `10-Q`, Both)
}

chart        <- make_chart(results2)
chart_sector <- make_chart(results2_sector)
 print(chart, n = Inf)
 print(chart_sector, n = Inf)

results2_sector |> filter(term == "office") |> print()

make_r2_table <- function(results) {
  results |>
    distinct(filings, spec, avg_r2, avg_adj_r2) |>
    arrange(filings, spec)
}

print(make_r2_table(results2), n = Inf)
print(make_r2_table(results2_sector), n = Inf)
