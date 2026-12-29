rm(list = ls())
# =============================================================================
# Electricity Pipeline — Compilation Script
# =============================================================================
# Builds county- and CTU-level electricity consumption and emissions
# estimates for the seven-county Twin Cities metro, 2005–2024
# (2024 CTU values are a county-proportion forecast; see
# 05_calculate_ctu_electricity_emissions.R).

# 00 — ONE-TIME SETUP (spatial and reference inputs) ---------------------------
# Rarely change; outputs are already in _energy/data(-raw). Set to TRUE to rebuild.

run_setup <- TRUE

if (run_setup) {
  # Cornerstone Sustainability Data Initiative eGRID 2024 data for MROW subregion
  source("_energy/data-raw/cornerstone_egrid.R")

  # Utility service territory layers and CTU x utility intersections
  # Outputs: MN_elecUtils.RDS, MN_fed_natGasUtils.RDS,
  #          ctu_elec_utility_intersect.RDS, ctu_ng_utility_intersect.RDS
  source("_energy/data-raw/minnesota_electricUtilities.R")
  source("_energy/data-raw/minnesota_natGasUtilities.R")
  source("_energy/data-raw/utility_ctu_geo_intersect.R")

  # NREL SLOPE county/city energy estimates (used for collar counties and
  # county sector proportions)
  # Output: nrel_slope/nrel_emissions_inv_county.RDS
  source("_energy/data-raw/nrel_slope_energy.R")

  # Municipal electric utilities by class from 7610 filings
  # Output: MNelecMunis_activityData_2014_2023.RDS
  source("_energy/data-raw/muniElectrics_7610_elecByClass_2013_2023.R")
}

# 01 — DATA INGESTION ---------------------------------------------------------
# Running these requires the utility files from the mirrored Teams folders.

# 01_compile_minnesota_7610_reporting_electricity.R
# MN PUC 7610 electric utility filings into county-level MWh by utility.
# Handles GRE/Connexus overlap and keeps MVEC as its own utility.
# Outputs: county_elec_7610.rds, county_elec_7610_known_gaps.rds
source("_energy/data-raw/01_compile_minnesota_7610_reporting_electricity.R")

# run ctu ingestion scripts only when new data is received. Xcel in particular is
# a heavy run time
run_ctu_sources <- TRUE

if (run_ctu_sources) {
  # Utility data requests
  # Outputs: connexus_electric_activity.RDS, connexus_electric_county_activity.RDS,
  #          dakota_electric_activity.RDS
  source("_energy/data-raw/01_compile_connexus_electricity_activity.R")
  source("_energy/data-raw/01_compile_dakota_electric_activity.R")

  # CTU sources shared with the natural gas pipeline. Already run by
  # _run_natural_gas.R; set to TRUE when running electricity on its own.
  # 01_compile_xcel_ctu.R is slow.
  run_shared_ctu_sources <- FALSE

  if (run_shared_ctu_sources) {
    # Outputs: Xcel_elecNG_activityData_2015_2023.RDS,
    #          ctu_electricity_emissions_2015_2018.rds (SQL records),
    #          rii_electricity_2007_2023.RDS
    source("_energy/data-raw/01_compile_xcel_ctu.R")
    source("_energy/data-raw/01_compile_sql_utility_records.R")
    source("_energy/data-raw/01_compile_rii_ctu_elec_natgas.R")
  }
}

# 02 — COUNTY AND CTU COMPILATION ---------------------------------------------

# 02_compile_eia_county_elec_activity.R
# Combines 7610 county data with EIA-861 utility totals; fills missing
# utility-years (GRE family composite for 2023+, suspect filings, gaps).
# Outputs: county_elec_activity.RDS, utility_county_elec_activity.RDS
source("_energy/data-raw/02_compile_eia_county_elec_activity.R")

# 02_compile_ctu_elec.R
# Combines CTU utility data (Xcel, Connexus, Dakota Electric, munis, RII, SQL).
# Output: ctu_utility_mwh.RDS
source("_energy/data-raw/02_compile_ctu_elec.R")

# 03 — MODELING ----------------------------------------------------------------

# Random forest models predicting CTU residential and business MWh where no
# utility data exists (2010 onward, limited by UrbanSim).
# Outputs: predicted_coctu_residential_mwh.rds, predicted_coctu_business_mwh.rds
source("_energy/data-raw/03_predict_ctu_residential_elec.R")
source("_energy/data-raw/03_predict_ctu_business_elec.R")

# 04 — CTU COALESCING ----------------------------------------------------------

# 04_combine_ctu_electricity.R
# Stitches utility actuals and RF predictions; scales to utility totals.
# Output: ctu_elec_combined.rds
source("_energy/data-raw/04_combine_ctu_electricity.R")

# 05 — EMISSIONS AND COUNTY SECTORS --------------------------------------------

# 05_calculate_ctu_electricity_emissions.R
# Backcasts 2005-2009 and forecasts 2024 CTU MWh from county proportions
# (forecast is temporary until utility CTU data is available); applies eGRID.
# Output: _ctu_electricity_emissions.RDS
source("_energy/data-raw/05_calculate_ctu_electricity_emissions.R")

# 05_compile_temporal_county_mc_elec_proportion.R
# County sector split from CTU emissions and county totals.
# Outputs: county_elec_activity_by_sector.RDS, county_elec_emissions_by_sector.RDS
source("_energy/data-raw/05_compile_temporal_county_mc_elec_proportion.R")

# Collar counties (Chisago, Sherburne, St. Croix, Pierce) — NREL proportioning.
# Deferred for this inventory update; uncomment to rebuild.
# source("_energy/data-raw/compile_temporal_county_nrel_proportion.R")
