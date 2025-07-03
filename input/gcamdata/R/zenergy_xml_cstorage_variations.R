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
             FILE = "energy/A61.globaltech_cost", # for offshore cost
             "L161_Gidden2025_MtC_Totals"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    #return(c(XML = "ccs_supply_lowest.xml"))
    return()
  } else if(command == driver.MAKE) {
    
    all_data <- list(...)[[1]]
    
    # Load required inputs
    GCAM_region_names <- get_data(all_data, "common/GCAM_region_names")
    A61.Cstorage_curves <- get_data(all_data, "energy/A61.Cstorage_curves")
    
    # --- costs ---
    # Starting with variations for onshore costs costs
    # Note that the multipliers were created for the SSPs and that high, low, and lowest is the level of CCS use and not cost.
    # these data are taken from the code in zenergy_L261.CStorage.R
    multipliers <- data.frame(
      kind = c("high", "default", "low", "lowest"),
      multiplier = c(0.8, 1.0, 3, 10)
    )
    L261.Cstorage_onshore_costs <- A61.Cstorage_curves %>%
      mutate(value = round(cost_2005USDtCO2 * emissions.CONV_C_CO2 / gdp_deflator(2005, 1990), energy.DIGITS_COST)) %>%
      select(-c(fraction, cost_2005USDtCO2)) %>%
      repeat_add_columns(as_tibble(multipliers))  %>%
      mutate(extractioncost = multiplier * value) %>%
      select(-c(multiplier, value)) %>%
      repeat_add_columns(tibble(region = unique(GCAM_region_names$region)))
      
    # STOPPING HERE. TODO: loop over dataframe and create xml files. I think the below will work
    # Split the dataframe into groups
    grouped_data <- df %>%
      group_split(group)
    
    # Loop over each group
    for (subset_df in grouped_data) {
      group_name <- subset_df$group[1] # Extract group name
      cat("Subset for group:", group_name, "\n")
      print(subset_df)
    }
    
    
    # --- volumes ---
  
    # below are the lines from zenergy_L161.Cstorage that generates the grades
    # NOTE: Not including any offshore carbon resources in the onshore resource estimates. Offshore is considered an unlimited resource
    filter(!grepl("Offshore", variable)) %>%
    # Repeat by number of grades, and multiply by the fraction of the total resource assigned to each grade
    repeat_add_columns(tibble(grade = unique(A61.Cstorage_curves$grade))) %>%
    left_join_error_no_match(A61.Cstorage_curves, by = "grade") %>%
    mutate(available = value * fraction)
  
    # -- haven't gotten past here yet --
  
    # ===================================================
    
    # Produce outputs
    create_xml("ccs_supply_lowest.xml") %>%
      add_xml_data(L261.RsrcCurves_C_lowest, "RsrcCurves") %>%
      add_precursors("L261.RsrcCurves_C_lowest") ->
      ccs_supply_lowest.xml
    
    return_data(ccs_supply_lowest.xml)
  } else {
    stop("Unknown command")
  }
}
