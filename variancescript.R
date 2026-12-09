library(dplyr)
library(readr)
library(lubridate)

vars <- c("n_words", "env_hits", "env_per_1k")

load <- function(file, status) {
  read_csv(file, show_col_types = FALSE) %>%
    mutate(filing_date = as.Date(filing_date),
           status = status)
}

office <- bind_rows(load("off_merged_filings.csv", "active"),
                    load("office_inact_merged.csv", "inactive")) %>%
  distinct(ticker, form, filing_date, .keep_all = TRUE)   # drop duplicate filings

res <- bind_rows(load("res_merged_filings.csv", "active"),
                 load("res_inact_merged.csv", "inactive")) %>%
  distinct(ticker, form, filing_date, .keep_all = TRUE)



# Collinearity tests
fg <- function(X) {   # Farrar-Glauber chi-square
  R <- cor(X); n <- nrow(X); p <- ncol(X)
  chi <- -(n - 1 - (2 * p + 5) / 6) * log(det(R))
  df  <- p * (p - 1) / 2
  c(chi2 = chi, df = df, p = pchisq(chi, df, lower.tail = FALSE))
}

collin_tests <- function(df, label, check_identity = FALSE) {
  cat("\n==========", label, "==========\n")
  X <- df %>% select(all_of(vars)) %>% na.omit()
  cat("N =", nrow(X), "\n")
  if (check_identity)
    cat("\nIdentity holds?", isTRUE(all.equal(X$env_per_1k, X$env_hits / X$n_words * 1000)), "\n")
  cat("\nPearson:\n");  print(round(cor(X), 3))
  cat("\nSpearman:\n"); print(round(cor(X, method = "spearman"), 3))
  cat("\nVIF:\n"); print(round(diag(solve(cor(X))), 2))
  cat("\nEigenvalues:\n"); print(round(eigen(cor(X))$values, 4))
  cat("\nCondition number:", round(kappa(scale(X), exact = TRUE), 2), "\n")
  cat("\nFarrar-Glauber:\n"); print(fg(X))
}

within <- function(df) {
  df %>% group_by(ticker, form) %>%
    mutate(across(all_of(vars), ~ . - mean(., na.rm = TRUE))) %>%
    ungroup()
}

fd <- function(df) {
  df %>% arrange(ticker, form, filing_date) %>%
    group_by(ticker, form) %>%
    mutate(across(all_of(vars), ~ . - lag(.))) %>%
    ungroup()
}

for (s in c("office", "res")) {
  d <- get(s); S <- toupper(s)
  collin_tests(d, paste(S, "- pooled"), check_identity = TRUE)
  for (f in c("10-K", "10-Q"))
    collin_tests(filter(d, form == f), paste(S, "-", f))
  collin_tests(within(d), paste(S, "- within ticker"))
  collin_tests(fd(d),     paste(S, "- first differences"))
}

# 10-K vs 10-Q, same firm  year
pair_kq <- function(df) {
  df <- df %>% mutate(fy = year(filing_date %m-% months(3)))  # assumes Dec FYE
  
  k <- df %>% filter(form == "10-K") %>%
    group_by(ticker, fy) %>%
    summarise(across(all_of(vars), ~ mean(.x, na.rm = TRUE), .names = "k_{.col}"),
              .groups = "drop")
  
  q <- df %>% filter(form == "10-Q") %>%
    group_by(ticker, fy) %>%
    summarise(n_q = n(),
              across(all_of(vars), ~ mean(.x, na.rm = TRUE), .names = "q_{.col}"),
              .groups = "drop")
  
  inner_join(k, q, by = c("ticker", "fy"))
}

kq_tests <- function(df, label) {
  cat("\n==========", label, "==========\n")
  d <- pair_kq(df)
  cat("Matched firm-years:", nrow(d), "\n")
  cat("10-Qs per firm-year:\n"); print(table(d$n_q))
  
  for (v in vars) {
    dd <- d %>% transmute(ticker, k = .data[[paste0("k_", v)]], q = .data[[paste0("q_", v)]]) %>%
      filter(is.finite(k), is.finite(q))
    m1 <- lm(k ~ q, dd)
    m2 <- lm(k ~ q + factor(ticker), dd)
    w  <- dd %>% group_by(ticker) %>%
      mutate(kd = k - mean(k), qd = q - mean(q)) %>% ungroup()
    r  <- dd %>% filter(q > 0) %>% mutate(ratio = k / q)
    
    cat("\n---", v, "---\n")
    cat("Pearson:", round(cor(dd$k, dd$q), 3),
        " Spearman:", round(cor(dd$k, dd$q, method = "spearman"), 3), "\n")
    cat("Pooled   slope =", round(coef(m1)["q"], 3), " R2 =", round(summary(m1)$r.squared, 3), "\n")
    cat("Firm FE  slope =", round(coef(m2)["q"], 3), " R2 =", round(summary(m2)$r.squared, 3), "\n")
    cat("Within-firm correlation:", round(cor(w$kd, w$qd), 3), "\n")
    cat("k/q ratio (q > 0 only):\n"); print(round(quantile(r$ratio, c(0, .1, .25, .5, .75, .9, 1)), 2))
  }
  
  w <- d %>% select(k_env_per_1k, q_env_per_1k, k_n_words, q_n_words) %>%
    filter(if_all(everything(), is.finite))
  cat("\nWide-format VIF:\n"); print(round(diag(solve(cor(w))), 2))
  
  d3 <- filter(d, n_q == 3)
  cat("\nComplete firm-years only (n_q == 3):", nrow(d3), "\n")
  cat("Spearman k vs q env_per_1k:",
      round(cor(d3$k_env_per_1k, d3$q_env_per_1k, method = "spearman",
                use = "complete.obs"), 3), "\n")
}

kq_tests(office, "OFFICE 10-K vs 10-Q")
kq_tests(res,    "RES 10-K vs 10-Q")
