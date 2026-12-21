# wastewater ----

source("_waste/data-raw/wastewater/00_compile_wastewater_emissions.R")
# creates county_wastewater_emissions.rds and ctu_wastewater_emissions.rds


# solid waste ----

# 2005-2024 ----

## MN ----
### source data ----
source("_waste/data-raw/solid_waste/01_compile_mpca_score.R") # MPCA SCORE activity data
# RDS lives in data-raw
source("_waste/data-raw/solid_waste/01_mpca_waste_characterization.R") # MPCA waste composition data (2013)
# RDS lives in data-raw

### emissions calculations ----
source("_waste/data-raw/solid_waste/02_compile_landfill_mn.R")
source("_waste/data-raw/solid_waste/02_compile_organics_mn.R")
source("_waste/data-raw/solid_waste/02_compile_incineration_mn.R")

### combine emissions ----
source("_waste/data-raw/solid_waste/03_compile_solid_waste_mn.R")


## WI ----
source("_waste/data-raw/solid_waste/03_compile_solid_waste_wi.R")
source("_waste/data-raw/solid_waste/03_compile_solid_waste_gas_wi.R")

## MN and WI combined ----
source("_waste/data-raw/solid_waste/04_compile_final_solid_waste_allyrs.R")

## Scaled to CTUs ----
source("_waste/data-raw/solid_waste/05_compile_final_solid_waste_ctu_allyrs.R")
