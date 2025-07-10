# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

# TODO: write docs

#' module_energy_ccs_supply_lowest_xml
#'
#' Construct XML data structure for \code{ccs_supply_lowest.xml}.
#'
#' @param command API command to execute
#' @param ... other optional parameters, depending on command
#' @return Depends on \code{command}: either a vector of required inputs,
#' a vector of output names, or (if \code{command} is "MAKE") all
#' the generated outputs: \code{ccs_supply_lowest.xml}. The corresponding file in the
#' original data system was \code{batch_ccs_supply_lowest.xml.R} (energy XML).
module_energy_cstorage_variations_xml <- function(command, ...) {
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
  vol_files <- paste0("cstorage_volume_", vol_combos$category, "_", vol_combos$locale, ".xml")
  
  # develop multipliers identical to L261.Cstorage
  cost_multipliers <- data.frame(
    multiplier = c("high", "default", "low", "lowest"),
    value = c(0.8, 1.0, 3, 10)
  )
  cost_combos <- expand.grid(locale=storage_locales, kind=cost_multipliers$multiplier)
  cost_files <- paste0("cstorage_cost_", cost_combos$kind, "_", cost_combos$locale, ".xml")
  
  # order is volume_kind_locale then cost_kind_locale
  MODULE_OUTPUTS <- c(vol_files, cost_files)
  
  # --- module body ---
  if(command == driver.DECLARE_INPUTS) {
    return(MODULE_INPUTS)
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(MODULE_OUTPUTS)
  } else if(command == driver.MAKE) {
    
    all_data <- list(...)[[1]]
    
    # Load required inputs
    GCAM_region_names <- get_data(all_data, "common/GCAM_region_names")
    A61.Cstorage_curves <- get_data(all_data, "energy/A61.Cstorage_curves")
    A61.Cstorage_curves_offshore <- get_data(all_data, "energy/A61.Cstorage_curves_offshore")
    L161_Gidden2025_MtC_Totals <- get_data(all_data, "L161_Gidden2025_MtC_Totals")
    
    # Create helper variables
    curve_data <- list(
      Onshore = A61.Cstorage_curves,
      Offshore = A61.Cstorage_curves_offshore
    )
    
    # --- volumetric data ---
    # Define the create_vol_df function
    create_volume_df <- function(data, curve_data, kind) {
      data %>%
        # Filter data where storage_type matches `kind`
        filter(storage_type == kind) %>%
        # Melt the DataFrame (convert wide to long format)
        pivot_longer(
          cols = storage_kinds,
          names_to = "category",
          values_to = "volume"
        ) %>%
        # Merge (join) with the curve_data for the given `kind`
        # Equivalent to pandas merge(..., how='cross')
        mutate(dummy_key = 1) %>% # Create a key for cross join
        left_join(curve_data[[kind]] %>% mutate(dummy_key = 1), by = "dummy_key") %>%
        select(-c(dummy_key)) %>% # Remove temporary column after cross join
        # Merge with regions on GCAM_region_ID
        left_join_error_no_match(GCAM_region_names, by = "GCAM_region_ID") %>%
        # Create new column based on formula
        mutate(available = round(fraction * volume, DIGITS_COST)) %>%
        # Drop unnecessary columns
        select(-c(storage_type, volume, fraction, GCAM_region_ID, cost_2005USDtCO2)) %>%
        # Sort by specific columns
        arrange(category, region, grade)
    }
    
    # develop volume dataframes
    vol_dfs <- list(
      Onshore = create_volume_df(L161_Gidden2025_MtC_Totals, curve_data, 'Onshore'),
      Offshore = create_volume_df(L161_Gidden2025_MtC_Totals, curve_data, 'Offshore')
    )
    
    # --- cost data ---
    # a function to create cost dataframes
    create_cost_df <- function(curve_data, kind) {
      factor <- emissions.CONV_C_CO2 / gdp_deflator(2005, 1990)
      
      curve_data[[kind]] %>%
        # Cross join with `regions`
        mutate(dummy_key = 1) %>%
        left_join(GCAM_region_names %>% mutate(dummy_key = 1), by = "dummy_key") %>%
        select(-dummy_key) %>%  # Remove temporary key column
        
        # Cross join with `multipliers`
        mutate(dummy_key = 1) %>%
        left_join(multipliers %>% mutate(dummy_key = 1), by = "dummy_key") %>%
        select(-dummy_key) %>%  # Remove temporary key column
        
        # Compute extraction cost dynamically, similar to assign(lambda ...)
        mutate(extractioncost = round(cost_2005USDtCO2 * value * factor, energy.DIGITS_COST)) %>%
        
        # Drop unnecessary columns
        select(-c(fraction, value, GCAM_region_ID, cost_2005USDtCO2)) %>%
        
        # Sort by specified columns
        arrange(multiplier, region, grade)
    }
    
    # develop cost dataframes
    cost_dfs <- list(
      Onshore = create_cost_df(curve_data, 'Onshore'),
      Offshore = create_cost_df(curve_data, 'Offshore')
    )
    
    # --- Produce outputs ---
    # order is volume_kind_locale then cost_kind_locale
    for (locale in storage_locales) {
      for (cat in storage_categories) { # volume
        fname <- paste0("cstorage_volume_", cat, "_", locale, ".xml")
        create_xml(fname) %>%
          add_xml_data(vol_dfs[[locale]] %>% filter(category == cat) %>% select(-category), "RsrcCurvesAvail") %>%
          add_precursors("L161_Gidden2025_MtC_Totals") ->
          x
        assign(fname, x)
      }
      for (kind in cost_multipliers$multiplier) { # costs
        fname <- paste0("cstorage_cost_", kind, "_", locale, ".xml")
        create_xml(fname) %>%
          add_xml_data(cost_dfs[[locale]] %>% filter(multiplier == kind) %>% select(-multiplier), "RsrcCurvesExtCost") %>%
          add_precursors("L161_Gidden2025_MtC_Totals") ->
          x
        assign(fname, x)
      }
    }
    
    return_data(MODULE_OUTPUTS)
  } else {
    stop("Unknown command")
  }
}
