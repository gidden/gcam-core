# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

# TODO: write docs

#' module_energy_cstorage_variations_xml
#'
#' Construct XML data structure for \code{cstorage_cost_*xml} and \code{cstorage_volume_*xml}.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputts
module_energy_cstorage_variations_xml <- function(command, ...) {
  # xml file combinations
  storage_locales <- c("Onshore", "Offshore")
  storage_categories <- c("technical_potential", "prudent_potential", "current_oil_and_gas_potential")
  vol_combos <- expand.grid(locale=storage_locales, category=storage_categories)
  cost_multipliers <- c("high", "default", "low", "lowest")
  cost_combos <- expand.grid(locale=storage_locales, kind=cost_multipliers)
  
  # --- inputs ---
  # order is volume_kind_locale then cost_kind_locale
  vol_df_names <- paste0("L263.cstorage_volume_", vol_combos$category, "_", vol_combos$locale)
  cost_df_names <- paste0("L263.cstorage_cost_", cost_combos$kind, "_", cost_combos$locale)
  MODULE_INPUTS <- c(vol_df_names, cost_df_names)
  
  # --- outputs ---
  # order is volume_kind_locale then cost_kind_locale
  vol_fnames <- paste0("cstorage_volume_", vol_combos$category, "_", vol_combos$locale, ".xml")
  cost_fnames <- paste0("cstorage_cost_", cost_combos$kind, "_", cost_combos$locale, ".xml")
  MODULE_OUTPUTS <- c(vol_fnames, cost_fnames)
  
  # --- module body ---
  if(command == driver.DECLARE_INPUTS) {
    return(MODULE_INPUTS)
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(MODULE_OUTPUTS)
  } else if(command == driver.MAKE) {
    
    all_data <- list(...)[[1]]
    
    # --- Produce outputs ---
    for (i in seq_along(vol_fnames)) {
      create_xml(vol_fnames[[i]]) %>%
        add_xml_data(get_data(all_data, vol_df_names[[i]]), "RsrcCurvesAvail") %>%
        add_precursors(vol_df_names[[i]]) ->
        x
      assign(vol_fnames[[i]], x)
      
      create_xml(cost_fnames[[i]]) %>%
          add_xml_data(get_data(all_data, cost_df_names[[i]]), "RsrcCurvesExtCost") %>%
          add_precursors(cost_df_names[[i]]) ->
          y
        assign(cost_fnames[[i]], y)
      }
    
    return_data(MODULE_OUTPUTS)
  } else {
    stop("Unknown command")
  }
}
