install.packages("Rblpapi")
library(Rblpapi)
library(dplyr)
install.packages("dplyr")

blpConnect()

res <- c("AIV US Equity", "AMH US Equity", "BHM US Equity", "BRT US Equity", 
         "CLPR US Equity", "CPT US Equity", "CSR US Equity",
         "ELME US Equity", "ELS US Equity", "ESS US Equity", 
         "INVH US Equity", "IRT US Equity", "MAA US Equity", 
         "MRP US Equity", "NXRT US Equity", "SUI US Equity", 
         "UDR US Equity", "UMH US Equity", "VMRK US Equity")
inactive_res <- c("ACC US Equity", "AEC US Equity", "AML US Equity", "ANL US Equity",
                  "APRO US Equity", "APTS US Equity", "ARC US Equity", "ASN US Equity",
                  "AVB US Equity", "BNP US Equity", "BRE US Equity", "CCG US Equity",
                  "CLP US Equity", "CPJ US Equity", "EDR US Equity", "EQR US Equity",
                  "GBP US Equity", "GCT US Equity", "HME US Equity", "MHC US Equity",
                  "MRTI US Equity", "PPS US Equity", "RPI US Equity",
                  "SMT US Equity", "SRW US Equity", "TCR US Equity", "TCT US Equity")

  
hist_res <- bdh(
  securities = res, 
  fields = "PX_LAST", 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)
hist_inactres <- bdh(
  securities = inactive_res, 
  fields = "PX_LAST", 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)


office <- c("ARE US Equity", "BDN US Equity", "BXP US Equity", 
         "CDP US Equity", "CMCT US Equity", "CUZ US Equity",
         "DEA US Equity", "DEI US Equity", "ESBA US Equity", 
         "FSP US Equity", "HIW US Equity", "HPP US Equity", 
         "KRC US Equity", "NLOP US Equity", "ONL US Equity", 
         "PDM US Equity", "PSTL US Equity", "SLG US Equity", "VNO US Equity")
inactive_office <- c("AFR US Equity", "AMV US Equity", "ARI US Equity", "BMR US Equity",
                     "CEI US Equity", "CIO US Equity", "CLI US Equity", "COE US Equity",
                     "CRE US Equity", "CRO US Equity", "CWH US Equity", "CXP US Equity",
                     "DLR US Equity", "EOP US Equity", "EQC US Equity", "ESRT US Equity",
                     "FPO US Equity", "GL US Equity", "GLB US Equity", "GOV US Equity",
                     "GPP US Equity", "GPT US Equity", "HRP US Equity", "HTA US Equity",
                     "KE US Equity", "MPG US Equity", "MRTI US Equity", "MSW US Equity",
                     "NRE US Equity", "NYC US Equity", "NYRT US Equity", "OFC US Equity",
                     "OPI US Equity", "PCE US Equity", "PGE US Equity", "PGRE US Equity",
                     "PKY US Equity", "PP US Equity", "RA US Equity", "RPB US Equity",
                     "SIR US Equity", "SPK US Equity", "TIER US Equity", "TRZ US Equity")


hist_off <- bdh(
  securities = office, 
  fields = "PX_LAST", 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)

hist_inactoff <- bdh(
  securities = inactive_office, 
  fields = "PX_LAST", 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)

unnest_bdh <- function(x) {
  bind_rows(x, .id = "equity") |>
    rename(price = PX_LAST) |>
    select(equity, date, price)
}

hist_res_df  <- unnest_bdh(hist_res)
hist_inactres_df  <- unnest_bdh(hist_inactres)
hist_off_df  <- unnest_bdh(hist_off)
hist_inactoff_df  <- unnest_bdh(hist_inactoff)

setwd("C:/Users/hh3038a/Downloads")

C:\Users\hh3038a\Downloads
write.csv(hist_res_df,  "hist_residential.csv", row.names = FALSE)
write.csv(hist_off_df,  "hist_office.csv",      row.names = FALSE)
write.csv(hist_inactoff_df,  "hist_inactoff.csv",  row.names = FALSE)
write.csv(hist_inactres_df, "hist_inactres.csv",      row.names = FALSE)

controls <- c("OPER_MARGIN","BS_LT_BORROW","SHORT_AND_LONG_TERM_DEBT", "ARD_TOTAL_EXPENSES",
              "SALES_REV_TURN", "HISTORICAL_MARKET_CAP", "BS_TOT_ASSET")


cont_res <- bdh(
  securities = res, 
  fields = controls, 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)

cont_inactres <- bdh(
  securities = inactive_res, 
  fields = controls, 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)

cont_off <- bdh(
  securities = office, 
  fields = controls, 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)

cont_inactoff <- bdh(
  securities = inactive_office, 
  fields = controls, 
  start.date = as.Date("2000-01-01"),
  end.date = as.Date("2026-01-01"),
  simplify = T
)

unnest_bdh <- function(x) {
  bind_rows(x, .id = "equity") |>
    select(equity, date, BS_LT_BORROW, SHORT_AND_LONG_TERM_DEBT,
            SALES_REV_TURN, HISTORICAL_MARKET_CAP,
           BS_TOT_ASSET, OPER_MARGIN)
}
cont_res_df <- unnest_bdh(cont_res)
cont_off_df <- unnest_bdh(cont_off)
cont_inactres_df <- unnest_bdh(cont_inactres)
cont_inactoff_df <- unnest_bdh(cont_inactoff)

write.csv(cont_res_df,  "controls_res.csv", row.names = FALSE)
write.csv(cont_off_df,  "controls_office.csv",      row.names = FALSE)
write.csv(cont_inactres_df,  "controls_inactres.csv", row.names = FALSE)
write.csv(cont_inactoff_df,  "controls_inactoffice.csv",      row.names = FALSE)


