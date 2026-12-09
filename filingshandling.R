library(httr2); library(rvest); library(dplyr); library(purrr)
library(stringr); library(tidyr); library(stringi)

install.packages("tidyr") 
install.packages("rvest") 
install.packages("purrr") 
install.packages("stringr") 
install.packages("stringi") 

install.packages("httr2")

ua <- "Hailey Hartman hh3038a@american.edu"   # SEC requires a real contact

res <- c("AIV US Equity", "AMH US Equity", "BHM US Equity", "BRT US Equity",
         "CLPR US Equity", "CPT US Equity", "CSR US Equity",
         "ELME US Equity", "ELS US Equity", "ESS US Equity",
         "INVH US Equity", "IRT US Equity", "MAA US Equity",
         "MRP US Equity", "NXRT US Equity", "SUI US Equity",
         "UDR US Equity", "UMH US Equity", "VMRK US Equity")
tickers <- str_remove(res, " US Equity")

env_terms <- readLines("env_words.txt", warn = FALSE) |>
  paste(collapse = " ") |> str_split(",") |> unlist() |>
  str_squish() |> str_to_lower() |> unique()
env_terms <- env_terms[env_terms != ""]
env_rx <- paste0("\\b", str_replace_all(env_terms, "\\s+", "\\\\s+"), "\\b")

sec_get <- function(url) {
  Sys.sleep(0.15)                          # SEC limit is 10 requests/sec
  request(url) |> req_user_agent(ua) |> req_retry(max_tries = 3) |> req_perform()
}


tk <- sec_get("https://www.sec.gov/files/company_tickers.json") |> resp_body_json()
cik_map <- bind_rows(lapply(tk, as_tibble)) |>
  transmute(ticker, cik = sprintf("%010d", cik_str)) |>
  filter(ticker %in% tickers)
setdiff(tickers, cik_map$ticker)   # not found: add CIKs by hand if needed

get_filings <- function(cik) {
  j <- sec_get(sprintf("https://data.sec.gov/submissions/CIK%s.json", cik)) |>
    resp_body_json(simplifyVector = TRUE)
  recent <- as_tibble(j$filings$recent)
  older <- if (length(j$filings$files) > 0)
    map_dfr(j$filings$files$name, \(f)
            sec_get(paste0("https://data.sec.gov/submissions/", f)) |>
              resp_body_json(simplifyVector = TRUE) |> as_tibble())
  bind_rows(recent, older) |>
    filter(form %in% c("10-K", "10-Q")) |>
    transmute(form, filing_date = as.Date(filingDate),
              accession = accessionNumber, doc = primaryDocument)
}

filings <- cik_map |>
  mutate(f = map(cik, possibly(get_filings, NULL))) |>
  unnest(f) |>
  filter(filing_date >= as.Date("2017-01-01")) |>
  filter(filing_date <= as.Date("2020-01-01")) |>
  mutate(sector = "res",
         url = sprintf("https://www.sec.gov/Archives/edgar/data/%s/%s/%s",
                       as.integer(cik), str_remove_all(accession, "-"), doc))

nrow(filings)                                     

# Download and extract MD&A
get_text <- function(url) {
  sec_get(url) |> resp_body_string() |> read_html() |> html_text2() |>
    str_replace_all("[\u00a0\u2009]", " ")
}

extract_mdna <- function(txt, form) {
  pats <- if (form == "10-K")
    c("(?i)item\\s*7\\s*[\\.\\-:–—]?\\s*management.{0,5}s\\s+discussion",
      "(?i)item\\s*7a\\s*[\\.\\-:–—]?\\s*quantitative|(?i)item\\s*8\\s*[\\.\\-:–—]?\\s*financial")
  else
    c("(?i)item\\s*2\\s*[\\.\\-:–—]?\\s*management.{0,5}s\\s+discussion",
      "(?i)item\\s*3\\s*[\\.\\-:–—]?\\s*quantitative")
  starts <- str_locate_all(txt, pats[1])[[1]][, "start"]
  ends   <- str_locate_all(txt, pats[2])[[1]][, "start"]
  if (!length(starts) || !length(ends)) return(NA_character_)
  spans <- expand.grid(s = starts, e = ends) |> filter(e > s) |>
    mutate(len = e - s) |> slice_max(len, n = 1, with_ties = FALSE)
  if (!nrow(spans)) return(NA_character_)
  substr(txt, spans$s, spans$e)
}

filings <- filings |>
  mutate(mdna = map2_chr(url, form,
                         possibly(\(u, f) extract_mdna(get_text(u), f), NA_character_)))

# Count dictionary matches
count_terms <- function(text) {
  if (is.na(text)) return(tibble(term = env_terms, n = NA_integer_))
  tibble(term = env_terms, n = stri_count_regex(str_to_lower(text), env_rx))
}

results <- filings |>
  mutate(n_words = stri_count_words(mdna),
         counts  = map(mdna, count_terms))

long <- results |>
  select(ticker, sector, form, filing_date, n_words, counts) |>
  unnest(counts)

summary_tbl <- long |>
  group_by(ticker, sector, form, filing_date, n_words) |>
  summarise(env_hits = sum(n, na.rm = TRUE), .groups = "drop") |>
  mutate(env_per_1k = env_hits / n_words * 1000)


write.csv(summary_tbl,  "res_17_20_10kq", row.names = FALSE)
