# Build the core geography and population inputs.
source("_meta/data-raw/ctu_population.R")
# source("_meta/data-raw/cprg_geography.R")
source("_meta/data-raw/census_county_population.R")
# source("_meta/data-raw/state_demographer_population.R")
source("_meta/data-raw/state_population.R")
source("_meta/data-raw/cprg_county_population.R")
source("_meta/data-raw/cprg_county_proportions.R")

# Prepare the emissions factor data before compiling emissions by gas.
source("_meta/data-raw/epa_ghg_factor_hub.R")

# These compilers consume sector-level outputs from the other data pipelines.
source("_meta/data-raw/compile_county_emissions.R")
source("_meta/data-raw/compile_ctu_emissions.R")
source("_meta/data-raw/compile_emissions_by_gas.R")
