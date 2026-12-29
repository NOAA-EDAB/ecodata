# Processing single-species stock mortality and biomass data

# Read more about this data at https://noaa-edab.github.io/tech-doc/stockstatus.html

library(dplyr)
library(tidyr)
library(ggplot2)

raw.dir <- here::here('data-raw')
stock_status_Rds <- "stock_status.rds"

get_stocks <- function(save_clean = F) {
  stock_status <- readRDS(file.path(raw.dir, stock_status_Rds)) |>
    dplyr::mutate(
      `Last assessment` = dplyr::case_when(
        stringr::str_detect(Stock, "Longfin inshore squid") ~ 2026,
        stringr::str_detect(Stock, "Haddock") ~ 2026,
        stringr::str_detect(Stock, 'herring') ~ 2026,
        stringr::str_detect(Stock, "plaice") ~ 2026,
        TRUE ~ `Last assessment`
      ),
      Value = dplyr::case_when(
        stringr::str_detect(Stock, "Longfin inshore squid") & Var == "B.Bmsy" ~
          1.49,
        stringr::str_detect(Stock, "Haddock - Georges") & Var == "B.Bmsy" ~
          1.09,
        stringr::str_detect(Stock, "Haddock - Gulf") & Var == "B.Bmsy" ~ 1.45,
        stringr::str_detect(Stock, 'herring') & Var == "B.Bmsy" ~ 0.19,
        stringr::str_detect(Stock, "plaice") & Var == "B.Bmsy" ~ 1.35,

        stringr::str_detect(Stock, "Longfin inshore squid") & Var == "F.Fmsy" ~
          0.21,
        stringr::str_detect(Stock, "Haddock - Georges") & Var == "F.Fmsy" ~
          0.78,
        stringr::str_detect(Stock, "Haddock - Gulf") & Var == "F.Fmsy" ~ 0.63,
        stringr::str_detect(Stock, 'herring') & Var == "F.Fmsy" ~ 0.44,
        stringr::str_detect(Stock, "plaice") & Var == "F.Fmsy" ~ 0.23,
        TRUE ~ Value
      )
    )

  if (save_clean) {
    usethis::use_data(stock_status, overwrite = T)
  } else {
    return(stock_status)
  }
}

get_stocks(save_clean = T)
