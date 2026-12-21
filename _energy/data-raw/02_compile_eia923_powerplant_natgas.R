# 02_compile_eia923_powerplant_natgas.R
# Natural gas burned for electricity generation at Minnesota power plants,
# by county and year, from EIA-923. Replaces the GHGRP-based power plant
# series in 05_compile_temporal_county_mc_proportion.R.
#
# Why EIA-923 instead of GHGRP:
#   - covers 2005 onward with no backcast, and continues past GHGRP's last year
#   - covers every plant >= 1 MW; GHGRP misses plants under its reporting
#     threshold (Shakopee Energy Park) and files pre-1990 simple-cycle
#     turbines as general combustion (Inver Hills)
#   - reports gas used for electricity separately from useful thermal output
#     (steam/heat from CHP plants, e.g. Cottage Grove's steam to 3M). Both are
#     kept: total gas is the point-source subtraction for county buildings,
#     the electric part is what would double count with the electricity inventory
#
# Power plants = EIA electric utility and non-CHP independent power producer
# plants, plus LSP-Cottage Grove (an independent CHP plant that GHGRP also
# treated as a power plant). Industrial and commercial CHP plants (Flint Hills,
# UMN, St Paul Cogeneration, etc.) stay in the industrial/commercial accounting.
#
# Known data issue: EIA-923 implies a 2023 heat rate at High Bridge ~8% below
# its typical range (likely under-reported fuel). Values are used as reported.
#
# Inputs:  _energy/data-raw/eia_923/eia923_generation_fuel.rds
#          _energy/data-raw/eia_860/eia860_plants.rds
# Output:  _energy/data/powerplant_natgas_plants.rds (plant x year; aggregated to
#          county in 03_compile_county_buildings_natgas.R)

source("R/_load_pkgs.R")

eia923 <- readRDS(file.path(here::here(), "_energy/data-raw/eia_923/eia923_generation_fuel.rds"))
eia860_plants <- readRDS(file.path(here::here(), "_energy/data-raw/eia_860/eia860_plants.rds"))

powerplant_sectors <- c("Electric Utility", "NAICS-22 Non-Cogen")
powerplant_additions <- c(55010L) # LSP-Cottage Grove (NAICS-22 Cogen)

# Plant locations don't move; use each plant's most recent EIA-860 record
plant_county <- eia860_plants %>%
  filter(!is.na(county)) %>%
  arrange(desc(report_year)) %>%
  distinct(plant_code, .keep_all = TRUE) %>%
  select(plant_id = plant_code, state, county_name = county)

powerplant_gas <- eia923 %>%
  filter(
    state == "MN",
    fuel_code == "NG",
    sector_name %in% powerplant_sectors | plant_id %in% powerplant_additions
  ) %>%
  left_join(plant_county, by = c("plant_id", "state"))

stopifnot(
  "Natural gas should be in Mcf" = all(tolower(powerplant_gas$physical_unit) == "mcf"),
  "Power plants without a county" = !any(is.na(powerplant_gas$county_name))
)

# Plant-level annual totals (name from the most recent year)
powerplant_plants <- powerplant_gas %>%
  group_by(plant_id) %>%
  mutate(plant_name = last(plant_name, order_by = emissions_year)) %>%
  group_by(emissions_year, county_name, plant_id, plant_name) %>%
  summarise(
    mcf_total = sum(total_fuel_qty, na.rm = TRUE),
    mcf_elec = sum(elec_fuel_qty, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(mcf_thermal = mcf_total - mcf_elec)

powerplant_plants <- powerplant_plants %>%
  filter(mcf_total > 0) %>%
  mutate(data_source = "eia_923")

# ── Checks ───────────────────────────────────────────────────────────────────

seven_county <- c("Anoka", "Carver", "Dakota", "Hennepin", "Ramsey", "Scott", "Washington")

message("\nPower plants in the 7-county region (avg MMcf/yr, years with gas use):")
powerplant_plants %>%
  filter(county_name %in% seven_county) %>%
  group_by(county_name, plant_name) %>%
  summarise(
    years = paste(range(emissions_year), collapse = "-"),
    avg_mmcf_total = round(mean(mcf_total) / 1000),
    avg_mmcf_elec = round(mean(mcf_elec) / 1000),
    .groups = "drop"
  ) %>%
  arrange(county_name, desc(avg_mmcf_total)) %>%
  print(n = 30)

message("\n7-county power plant gas by year (MMcf):")
powerplant_plants %>%
  filter(county_name %in% seven_county) %>%
  group_by(emissions_year) %>%
  summarise(
    mmcf_total = round(sum(mcf_total) / 1000),
    mmcf_elec = round(sum(mcf_elec) / 1000)
  ) %>%
  print(n = 30)

# ── Save ─────────────────────────────────────────────────────────────────────

saveRDS(powerplant_plants, file.path(here::here(), "_energy/data/powerplant_natgas_plants.rds"))

message(sprintf(
  "\nSaved powerplant_natgas_plants.rds: %d plant-years, %d-%d",
  nrow(powerplant_plants),
  min(powerplant_plants$emissions_year), max(powerplant_plants$emissions_year)
))
