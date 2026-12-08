## Zooplankton Index
raw.dir <- here::here("data-raw/")

# Define file paths for zooplankton index
zooplankton_index_path <- "zooplankton_seasonal_regional_abundance_indices_phenology - Scott Large - NOAA Federal.csv"

# Define file paths for zooplankton range edges
euphausiid_range_path <- "Group_Euphausiacea_Full_Shelf_range_edges - Scott Large - NOAA Federal.csv"
large_calanoida_range_path <- "Group_LgCalanoida_Full_Shelf_range_edges - Scott Large - NOAA Federal.csv"
small_calanoida_range_path <- "Group_SmCalanoida_Full_Shelf_range_edges - Scott Large - NOAA Federal.csv"
small_copepod_soe_range_path <- "Group_Smallcope_SOE_Full_Shelf_range_edges - Scott Large - NOAA Federal.csv"
calanus_finmarchicus_range_path <- "Zoop_Calanus_finmarchicus_Full_Shelf_range_edges - Scott Large - NOAA Federal.csv"

get_zooplankton_index <- function(save_clean = F) {
  # Load input file for zooplankton index
  zooplankton_index_raw <- read.csv(file.path(
    raw.dir,
    zooplankton_index_path
  )) |>
    dplyr::rename(
      Time = year,
      EPU = region,
      `Log Abundance Index Estimate` = log_est,
      `Log Abundance Index Estimate SE` = se,
      `Abundance Index Estimate` = est_arithmetic,
      `Annual Regional Sum` = annual_regional_sum,
      `Seasonal Proportion` = seasonal_proportion
    ) |>
    dplyr::mutate(EPU = dplyr::recode(EPU, "Full_Shelf" = "All")) |>
    tidyr::pivot_longer(
      cols = c(
        "Log Abundance Index Estimate",
        "Log Abundance Index Estimate SE",
        "Abundance Index Estimate",
        "Annual Regional Sum",
        "Seasonal Proportion"
      ),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite(col = "Var", Var, season, common_name, sep = "_") |>
    dplyr::mutate(
      Var = gsub(
        "Sum_Spring|Sum_Fall|Sum_Winter|Sum_Summer",
        "Sum",
        Var
      )
    ) |>
    dplyr::distinct() |>
    dplyr::select(Time, EPU, Var, Value)

  # Load input file for euphausiid range edges
  euphausiid_range_raw <- read.csv(file.path(
    raw.dir,
    euphausiid_range_path
  )) |>
    dplyr::rename(
      Time = year,
      `Trailing Edge` = Trailing_Edge_Y,
      `Leading Edge` = Leading_Edge_Y
    ) |>
    dplyr::mutate(Species = c("Euphausiacea"), EPU = c("All")) |>
    tidyr::pivot_longer(
      cols = c("Trailing Edge", "Leading Edge"),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite("Var", Var, Species) |>
    dplyr::distinct() |>
    dplyr::select(Time, EPU, Var, Value)

  # Load input file for large calanoida range edges
  large_calanoida_range_raw <- read.csv(file.path(
    raw.dir,
    large_calanoida_range_path
  )) |>
    dplyr::rename(
      Time = year,
      `Trailing Edge` = Trailing_Edge_Y,
      `Leading Edge` = Leading_Edge_Y
    ) |>
    dplyr::mutate(Species = c("Lgcalanoida"), EPU = c("All")) |>
    tidyr::pivot_longer(
      cols = c("Trailing Edge", "Leading Edge"),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite("Var", Var, Species) |>
    dplyr::distinct() |>
    dplyr::select(Time, EPU, Var, Value)

  # Load input file for small calanoida range edges
  small_calanoida_range_raw <- read.csv(file.path(
    raw.dir,
    small_calanoida_range_path
  )) |>
    dplyr::rename(
      Time = year,
      `Trailing Edge` = Trailing_Edge_Y,
      `Leading Edge` = Leading_Edge_Y
    ) |>
    dplyr::mutate(Species = c("Smcalanoida"), EPU = c("All")) |>
    tidyr::pivot_longer(
      cols = c("Trailing Edge", "Leading Edge"),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite("Var", Var, Species) |>
    dplyr::distinct() |>
    dplyr::select(Time, EPU, Var, Value)

  # Load input file for small copepod soe range edges
  small_copepod_soe_range_raw <- read.csv(file.path(
    raw.dir,
    small_copepod_soe_range_path
  )) |>
    dplyr::rename(
      Time = year,
      `Trailing Edge` = Trailing_Edge_Y,
      `Leading Edge` = Leading_Edge_Y
    ) |>
    dplyr::mutate(Species = c("Smallcope Soe"), EPU = c("All")) |>
    tidyr::pivot_longer(
      cols = c("Trailing Edge", "Leading Edge"),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite("Var", Var, Species) |>
    dplyr::distinct() |>
    dplyr::select(Time, EPU, Var, Value)

  # Load input file for calanus finmarchicus range edges
  calanus_finmarchicus_range_raw <- read.csv(file.path(
    raw.dir,
    calanus_finmarchicus_range_path
  )) |>
    dplyr::rename(
      Time = year,
      `Trailing Edge` = Trailing_Edge_Y,
      `Leading Edge` = Leading_Edge_Y
    ) |>
    dplyr::mutate(Species = c("Calanus Finmarchicus"), EPU = c("All")) |>
    tidyr::pivot_longer(
      cols = c("Trailing Edge", "Leading Edge"),
      names_to = "Var",
      values_to = "Value"
    ) |>
    tidyr::unite("Var", Var, Species) |>
    dplyr::distinct() |>
    dplyr::select(Time, EPU, Var, Value)

  zooplankton_index <- rbind(
    zooplankton_index_raw,
    euphausiid_range_raw,
    large_calanoida_range_raw,
    small_calanoida_range_raw,
    small_copepod_soe_range_raw,
    calanus_finmarchicus_range_raw
  ) |>
    tibble::as_tibble()

  if (save_clean) {
    usethis::use_data(zooplankton_index, overwrite = T)
  } else {
    return(zooplankton_index)
  }
}
get_zooplankton_index(save_clean = T)
