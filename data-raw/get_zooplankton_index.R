## Zooplankton Index
raw.dir <- here::here("data-raw/")

# Define file paths for Calanus finmarchicus index and center of gravity
calfin_index_raw <- "Zoop_Calanus_finmarchicus_ALL_REGIONS_seasonal_index.csv"
calfin_cog_raw <- "Zoop_Calanus_finmarchicus_Full_Shelf_center_of_gravity.csv"

# Define file paths for Euphausiids index and center of gravity
euph_index_raw <- "Group_Euphausiacea_ALL_REGIONS_seasonal_index.csv"
euph_cog_raw <- "Group_Euphausiacea_Full_Shelf_center_of_gravity.csv"

# Define file paths for small calanoida index and center of gravity
smcalanoida_index_raw <- "Group_SmCalanoida_ALL_REGIONS_seasonal_index.csv"
smcalanoida_cog_raw <- "Group_SmCalanoida_Full_Shelf_center_of_gravity.csv"

# Define file paths for large calanoida index and center of gravity
lgcalanoida_index_raw <- "Group_LgCalanoida_ALL_REGIONS_seasonal_index.csv"
lgcalanoida_cog_raw <- "Group_LgCalanoida_Full_Shelf_center_of_gravity.csv"

# Define file paths for small copepods index and center of gravity
smallcopesoe_index_raw <- "Group_Smallcope_SOE_ALL_REGIONS_seasonal_index.csv"
smallcopesoe_cog_raw <- "Group_Smallcope_SOE_Full_Shelf_center_of_gravity.csv"

# Define file paths for total abundance index and center of gravity
total_abundance_index_raw <- "Group_Total_Abundance_ALL_REGIONS_seasonal_index.csv"
total_abundance_cog_raw <- "Group_Total_Abundance_Full_Shelf_center_of_gravity.csv"

get_zooplankton_index <- function(save_clean = F) {
  # Load input files for Calanus finmarchicus index and center of gravity
  calfin_index <- read.csv(file.path(raw.dir, calfin_index_raw)) |>
    dplyr::select(-se_natural, -type) |>
    dplyr::mutate(Species = c("Calfin"))

  calfin_cog <- read.csv(file.path(raw.dir, calfin_cog_raw)) |>
    dplyr::select(-integration_method, -type) |>
    dplyr::mutate(Species = c("Calfin"))

  # Load input files for Euphausiids index and center of gravity
  euph_index <- read.csv(file.path(raw.dir, euph_index_raw)) |>
    dplyr::select(-se_natural, -type) |>
    dplyr::mutate(Species = c("Euph"))

  euph_cog <- read.csv(file.path(raw.dir, euph_cog_raw)) |>
    dplyr::select(-integration_method, -type) |>
    dplyr::mutate(Species = c("Euph"))

  # Load input files for small calanoida index and center of gravity
  smcalanoida_index <- read.csv(file.path(raw.dir, smcalanoida_index_raw)) |>
    dplyr::select(-se_natural, -type) |>
    dplyr::mutate(Species = c("Smcalanoida"))

  smcalanoida_cog <- read.csv(file.path(raw.dir, smcalanoida_cog_raw)) |>
    dplyr::select(-integration_method, -type) |>
    dplyr::mutate(Species = c("Smcalanoida"))

  # Load input files for large calanoida index and center of gravity
  lgcalanoida_index <- read.csv(file.path(raw.dir, lgcalanoida_index_raw)) |>
    dplyr::select(-se_natural, -type) |>
    dplyr::mutate(Species = c("Lgcalanoida"))

  lgcalanoida_cog <- read.csv(file.path(raw.dir, lgcalanoida_cog_raw)) |>
    dplyr::select(-integration_method, -type) |>
    dplyr::mutate(Species = c("Lgcalanoida"))

  # Load input files for small copepods index and center of gravity
  smallcopesoe_index <- read.csv(file.path(raw.dir, smallcopesoe_index_raw)) |>
    dplyr::select(-se_natural, -type) |>
    dplyr::mutate(Species = c("Smallcopesoe"))

  smallcopesoe_cog <- read.csv(file.path(raw.dir, smallcopesoe_cog_raw)) |>
    dplyr::select(-integration_method, -type) |>
    dplyr::mutate(Species = c("Smallcopesoe"))

  # Load input files for total abundance index and center of gravity
  total_abundance_index <- read.csv(file.path(
    raw.dir,
    total_abundance_index_raw
  )) |>
    dplyr::select(-se_natural, -type) |>
    dplyr::mutate(Species = c("Total"))

  total_abundance_cog <- read.csv(file.path(
    raw.dir,
    total_abundance_cog_raw
  )) |>
    dplyr::select(-integration_method, -type) |>
    dplyr::mutate(Species = c("Total"))

  zooplankton_seasonal_index <- rbind(
    calfin_index,
    euph_index,
    smcalanoida_index,
    lgcalanoida_index,
    smallcopesoe_index,
    total_abundance_index
  ) |>
    dplyr::rename(
      Time = year,
      EPU = region,
      `Log Abundance Index Estimate` = log_est,
      `Log Abundance Index Estimate SE` = se,
      `Abundance Index Estimate` = est,
      `Abundance Index Estimate Lower` = lwr,
      `Abundance Index Estimate Upper` = upr
    ) |>
    tidyr::pivot_longer(
      cols = c(
        "Log Abundance Index Estimate",
        "Log Abundance Index Estimate SE",
        "Abundance Index Estimate",
        "Abundance Index Estimate Lower",
        "Abundance Index Estimate Upper"
      ),
      names_to = "Var",
      values_to = "Value"
    ) |>
    dplyr::mutate(
      EPU = dplyr::recode(EPU, "Full_Shelf" = "AllEPU"),
      Units = dplyr::case_when(
        Var == "Log Abundance" ~ "",
        Var != "Log Abundance" ~ "numbers per 100 cu m volume"
      )
    ) |>
    tidyr::unite(col = "Var", season, Species, Var, sep = " ")

  zooplankton_cog <- rbind(
    calfin_cog,
    euph_cog,
    smcalanoida_cog,
    lgcalanoida_cog,
    smallcopesoe_cog,
    total_abundance_cog
  ) |>
    dplyr::select(-lwr_x, -upr_x, -lwr_y, -upr_y) |>
    dplyr::rename(
      Time = year,
      `Eastward Center of Gravity` = est_x,
      `Eastward Center of Gravity SE` = se_x,
      `Northward Center of Gravity` = est_y,
      `Northward Center of Gravity SE` = se_y
    ) |>
    dplyr::mutate(EPU = c("AllEPU"), Units = c("km")) |>
    tidyr::pivot_longer(
      cols = c(
        "Eastward Center of Gravity",
        "Eastward Center of Gravity SE",
        "Northward Center of Gravity",
        "Northward Center of Gravity SE"
      ),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite(col = "Var", Species, Var, sep = " ")

  zooplankton_index <- rbind(zooplankton_seasonal_index, zooplankton_cog) |>
    dplyr::select(Time, EPU, Var, Value, Units) |>
    tibble::as_tibble()

  if (save_clean) {
    usethis::use_data(zooplankton_index, overwrite = T)
  } else {
    return(zooplankton_index)
  }
}
get_zooplankton_index(save_clean = T)
