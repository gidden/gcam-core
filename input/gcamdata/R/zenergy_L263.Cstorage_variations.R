

module_energy_L263.Cstorage_variations <- function(command, ...) {
  # --- inputs ---
  MODULE_INPUTS <-
    c(FILE = "common/GCAM_region_names", # mapping region ids to names
      FILE = "energy/A61.Cstorage_curves", # for onshore supply curves
      FILE = "energy/A61.Cstorage_curves_offshore", # for offshore curves
      "L161_Gidden2025_MtC_Totals")
  
  # --- outputs ---
  # different kinds of storage mapping to what is in L161_Gidden2025_MtC_Totals
  storage_locales <- c("Onshore", "Offshore")
  storage_categories <- c("technical_potential", "prudent_potential", "current_oil_and_gas_potential")
  vol_combos <- expand.grid(locale=storage_locales, category=storage_categories)
  vol_dfs <- paste0("L263.cstorage_volume_", vol_combos$category, "_", vol_combos$locale)
  
  # develop multipliers identical to L261.Cstorage
  cost_multipliers <- data.frame(
    multiplier = c("high", "default", "low", "lowest"),
    value = c(0.8, 1.0, 3, 10)
  )
  cost_combos <- expand.grid(locale=storage_locales, kind=cost_multipliers$multiplier)
  cost_dfs <- paste0("L263.cstorage_cost_", cost_combos$kind, "_", cost_combos$locale)
  
  # order is volume_kind_locale then cost_kind_locale
  MODULE_OUTPUTS <- c(vol_dfs, cost_dfs)
  # --- module body ---
  if(command == driver.DECLARE_INPUTS) {
    return(MODULE_INPUTS)
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(MODULE_OUTPUTS)
  } else if(command == driver.MAKE) {
    
    all_data <- list(...)[[1]]
    
  return_data(MODULE_OUTPUTS)
} else {
  stop("Unknown command")
}
}