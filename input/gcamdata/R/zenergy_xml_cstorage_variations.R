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
  if(command == driver.DECLARE_INPUTS) {
    return(c(FILE = "common/GCAM_region_names", # mapping region ids to names
             FILE = "energy/A61.Cstorage_curves", # for onshore supply curves
             FILE = "energy/A61.Cstorage_curves_offshore", # for offshore curves
             "L161_Gidden2025_MtC_Totals"
    ))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c(XML = "ccs_supply_lowest2.xml"))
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
    regions <- GCAM_region_names
    storage_kinds <- c("technical_potential", "prudent_potential", "current_oil_and_gas_potential")
    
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
        left_join_error_no_match(regions, by = "GCAM_region_ID") %>%
        # Create new column based on formula
        mutate(available = round(fraction * volume, DIGITS_COST)) %>%
        # Drop unnecessary columns
        select(-c(storage_type, volume, fraction, GCAM_region_ID, cost_2005USDtCO2)) %>%
        # Sort by specific columns
        arrange(category, region, grade)
    }
    
    # develop volume dataframes
    onshore_vol <- create_volume_df(L161_Gidden2025_MtC_Totals, curve_data, 'Onshore')
    offshore_vol <- create_volume_df(L161_Gidden2025_MtC_Totals, curve_data, 'Offshore')
    
    # --- cost data ---
    
    # develop multipliers identical to L261.Cstorage
    multipliers <- data.frame(
      multiplier = c("high", "default", "low", "lowest"),
      value = c(0.8, 1.0, 3, 10)
    )
    
    # a function to create cost dataframes
    create_cost_df <- function(curve_data, kind) {
      factor <- emissions.CONV_C_CO2 / gdp_deflator(2005, 1990)
      
      curve_data[[kind]] %>%
        # Cross join with `regions`
        mutate(dummy_key = 1) %>%
        left_join(regions %>% mutate(dummy_key = 1), by = "dummy_key") %>%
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
    onshore_cost <- create_cost_df(curve_data, 'Onshore')
    offshore_cost <- create_cost_df(curve_data, 'Offshore')
    
    # Produce outputs
    create_xml("ccs_supply_lowest2.xml") %>%
      add_xml_data(L261.RsrcCurves_C_lowest, "RsrcCurves") %>%
      add_precursors("L161_Gidden2025_MtC_Totals") ->
      ccs_supply_lowest2.xml
    
    return_data(ccs_supply_lowest2.xml)
  } else {
    stop("Unknown command")
  }
}
