# 03_compile_county_buildings_natgas.R
# County natural gas delivered to buildings: 7610 utility deliveries minus
# large point sources (power plants and industrial combustion).
#
#   county utility total (7610)
#     - power plants (EIA-923 total gas: electricity + CHP thermal, in years
#       the plant's gas is inside the 7610 totals)
#     - refineries (GHGRP, in years their gas is inside the 7610 totals)
#     - industrial combustion (GHGRP subpart C non-powerplant + MPCA industrial;
#       district energy, campuses and airport terminals stay in buildings)
#     = county buildings (residential + commercial)
#
# This is the county total that CTU inventories are scaled against when
# carrying CTU data forward, and the starting point for the sector split in
# 05_compile_temporal_county_mc_proportion.R.
#
# Industrial combustion is measured/modeled through industrial_last_year
# (GHGRP's last available year). After that it is held at each county's
# 2021-2023 average share of (7610 total - power plants), so a power plant
# swing doesn't move the industrial estimate.
#
# Inputs:  _energy/data/county_natgas_activity.RDS
#          _energy/data/powerplant_natgas_plants.rds
#          _industrial/data/fuel_combustion_activity.rds
#          _industrial/data/mpca_fuel_activity.RDS
# Output:  _energy/data/county_buildings_natgas.rds

source("R/_load_pkgs.R")

industrial_last_year <- 2023L
industrial_share_years <- 2021:2023

# county 7610 totals
county_mcf <- readRDS("_energy/data/county_natgas_activity.RDS") %>%
  filter(!county_name %in% c("Chisago", "Sherburne")) %>%
  distinct(county_name, emissions_year, mcf_delivered)

stopifnot(
  "county_natgas_activity should have one total per county-year" =
    !any(duplicated(county_mcf[c("county_name", "emissions_year")]))
)

# ── Power plants ─────────────────────────────────────────────────────────────
# (02_compile_eia923_powerplant_natgas.R)
# Only subtract a plant's gas in years it is inside the 7610 county totals.
# Plants whose gas is not delivered by a 7610-reporting utility (e.g. direct interstate
# pipeline service) in some years are listed here with the first year they are.

# EIA-860 "Natural Gas LDC Name" / "Pipeline Name" (reported from 2016) is the
# evidence for these; 9999 = never inside the 7610 totals.
powerplant_outside_7610 <- tribble(
  ~plant_id, ~first_year_in_7610, ~note,
  55010L,    2018L,               "LSP-Cottage Grove: MERC + Northern Natural; not in MERC's 7610 filings before 2018",
  7844L,     9999L,               "Minnesota River: served directly by Northern Natural (no LDC)"
)

powerplant <- readRDS(file.path(
  here::here(), "_energy/data/powerplant_natgas_plants.rds"
)) %>%
  left_join(select(powerplant_outside_7610, plant_id, first_year_in_7610), by = "plant_id") %>%
  mutate(in_7610 = is.na(first_year_in_7610) | emissions_year >= first_year_in_7610)

message("\nPower plant gas not subtracted (outside 7610 totals), MMcf:")
powerplant %>%
  filter(!in_7610) %>%
  group_by(plant_name) %>%
  summarise(years = paste(range(emissions_year), collapse = "-"), mmcf = round(sum(mcf_total) / 1000)) %>%
  print()

# Total gas (electric + CHP thermal) is subtracted: neither is building use.
# The thermal part is kept separately so 05_ can count it as industrial.
powerplant_natgas <- powerplant %>%
  filter(in_7610) %>%
  group_by(emissions_year, county_name) %>%
  summarise(
    mcf_powerplant = sum(mcf_total),
    mcf_powerplant_thermal = sum(mcf_thermal),
    .groups = "drop"
  )

# ── Refineries ───────────────────────────────────────────────────────────────
# Refinery gas (GHGRP) is kept out of the industrial combustion below and
# subtracted here only in years it is inside the 7610 county totals.
# first_year_in_7610 = NA means never inside the 7610 totals (not subtracted).
# Where refinery gas comes from (utility vs. direct interstate pipeline) is
# not documented; these are working assumptions.

refinery_in_7610 <- tribble(
  ~facility_name,                             ~first_year_in_7610, ~note,
  "St. Paul Park Refining Company, LLC",      2018L,               "Assumed: MERC's Washington deliveries jump from ~0 to 3.9M Mcf in 2018",
  "Flint Hills Resources Pine Bend Refinery", NA_integer_,         "EIA-860: served directly by Northern Natural (no LDC); not subtracted"
)

refinery_natgas <- readRDS(file.path(
  here::here(), "_industrial/data/fuel_combustion_activity.rds"
)) %>%
  filter(
    general_fuel_type == "Natural Gas",
    facility_name %in% refinery_in_7610$facility_name
  ) %>%
  left_join(select(refinery_in_7610, facility_name, first_year_in_7610), by = "facility_name") %>%
  filter(!is.na(first_year_in_7610), reporting_year >= first_year_in_7610) %>%
  group_by(county_name, emissions_year = as.integer(reporting_year)) %>%
  summarise(mcf_refinery = sum(value_activity / 1000, na.rm = TRUE), .groups = "drop")

# ── Industrial combustion ────────────────────────────────────────────────────

# Facilities whose gas heats buildings (district energy, campuses, airport
# terminals) stay in county buildings rather than being subtracted as
# industrial: their gas is also in the utility CTU business data. Pipeline
# compressor fuel is excluded too, since it is not delivered by a 7610 utility.
ghgrp_not_industrial <- c(
  "ENERGY CENTER MINNEAPOLIS", # downtown Minneapolis district steam
  "NRG ENERGY CENTER MINNEAPOLIS", # earlier name of the same facility
  "DISTRICT ENERGY ST PAUL INC-HANS O NYMAN", # downtown St. Paul district heat
  "ST PAUL COGENERATION", # heat to District Energy St Paul
  "HENNEPIN COUNTY ENERGY CENTER", # county/downtown buildings
  "UNIVERSITY OF MN - TWIN CITIES", # campus
  "METROPOLITAN AIRPORTS COMMISSION", # airport terminals
  "Farmington Compressor Station (Farmington, MN)" # pipeline fuel, not 7610
)

mpca_not_industrial <- c(
  "Thomson Reuters Eagan Campus",
  "Thomson Legal & Regulatory Eagan Mfg", # earlier name of the same campus
  "HB Fuller Co - Corporate Campus- Vadnais",
  "4Front Technology and Office Campus"
)

## ghgrp - industrial combustion

subpart_c_emissions <- readRDS(file.path(
  here::here(), "_industrial/data/fuel_combustion_activity.rds"
))

# All natural gas combustion by county-year (industrial, non-powerplant)
ghgrp_industrial_combustion <- subpart_c_emissions %>%
  filter(
    general_fuel_type == "Natural Gas",
    power_plant == FALSE,
    !county_name %in% c("Sherburne", "Chisago")
  )

ghgrp_facilities <- ghgrp_industrial_combustion %>%
  distinct(city_name, facility_name)

ghgrp_county_combustion <- ghgrp_industrial_combustion %>%
  filter(!facility_name %in% c(
    "Flint Hills Resources Pine Bend Refinery",
    "St. Paul Park Refining Company, LLC",
    ghgrp_not_industrial
  )) %>%
  group_by(county_name, reporting_year) %>%
  summarize(
    mcf_ghgrp_industrial = sum(value_activity / 1000, na.rm = TRUE),
    n_facilities = n_distinct(facility_name),
    .groups = "drop"
  ) %>%
  rename(emissions_year = reporting_year)

# ── MPCA industrial natural gas ───────────────────────────────────────────────
mpca_industrial <- readRDS("_industrial/data/mpca_fuel_activity.RDS") %>%
  mutate(ctu_name = str_replace_all(ctu_name, "St.", "Saint")) %>%
  filter(
    sector == "Industrial",
    fuel_type == "Natural Gas",
    !county_name %in% c("Sherburne", "Chisago")
  ) %>%
  rename(emissions_year = inventory_year)

mpca_facilities <- mpca_industrial %>%
  distinct(ctu_name, source_name)

# Facilities present in GHGRP are excluded from MPCA to avoid double-counting.
# Matches identified by cross-referencing ghgrp_facilities and mpca_facilities;
# MPCA renames facilities across years so we match on source_name patterns
# rather than exact strings.
mpca_ghgrp_overlap <- c(
  # 3M Cottage Grove — multiple MPCA entries for same complex
  "3M - Cottage Grove - Specialty Additives",
  "3M - Cottage Grove - Utilities/Support Svcs",
  "3M - Cottage Grove Center Utilities",
  "3M - Cottage Grove - Abrasive Systems Division",
  "3M - Cottage Grove",
  "3M Cottage Grove",
  "3M - Cottage Grove - Bldg 133/Traffic Safety",
  "3M - Cottage Grove - Tape Manufacturing",
  # 3M Maplewood
  "3M CO",
  # Anchor Glass Shakopee
  "Anchor Glass Container Corp",
  # Consolidated Precision Products Bloomington
  "Consolidated Precision Products",
  "Consolidated Precision Products - Minneapolis",
  # Gerdau Saint Paul
  "Gerdau Ameristeel US Inc - Saint Paul Mill",
  "Gerdau - Saint Paul Mill",
  # Gopher Resource Eagan
  "Gopher Resource",
  "Gopher Resource LLC",
  # Honeywell Plymouth
  "Honeywell-Plymouth Operations",
  "Honeywell - Plymouth Operation",
  # Polar Semiconductor Bloomington
  "Polar Semiconductor LLC",
  # Rahr Malting Shakopee
  "Rahr Malting Co",
  "Rahr Malting Co.",
  # SkyWater Technology Bloomington
  "SkyWater Technology Foundry",
  "SkyWater Technology Foundry INC",
  # WestRock Saint Paul
  "WestRock MN Corp",
  # Flint Hills Pine Bend Refinery (Dakota) — all MPCA name variants
  "Flint Hills Resources Pine Bend Refinery",
  "Flint Hills Resources Pine Bend LLC - Wescott Terminal",
  "Flint Hills Resources Pine Bend LLC - Savage",
  # Saint Paul Park Refinery (Washington) — all MPCA name variants
  "Saint Paul Park Refining Co LLC",
  "Saint Paul Park Refining Co LLC dba Marathon Saint Paul Park Refinery",
  "Marathon Saint Paul Park Refinery"
)

mpca_county <- mpca_industrial %>%
  filter(!source_name %in% c(mpca_ghgrp_overlap, mpca_not_industrial)) %>%
  group_by(county_name, emissions_year) %>%
  summarize(
    mcf_mpca_industrial = sum(value_activity / 1000, na.rm = TRUE),
    .groups = "drop"
  )

### extend back to 2005
# Step 1) extend MPCA back to 2011.
# Step 2) sum MPCA and GHGRP counties
# Step 3) extend the summation back to 2005.
# Seems more stable than individual extensions backward

all_industrial_counties <- union(
  unique(ghgrp_county_combustion$county_name),
  unique(mpca_county$county_name)
)

# Step 1
mpca_county_backcasted <- expand.grid(
  emissions_year = 2011:industrial_last_year,
  county_name = all_industrial_counties,
  stringsAsFactors = FALSE
) %>%
  left_join(mpca_county, by = c("emissions_year", "county_name")) %>%
  group_by(county_name) %>%
  arrange(emissions_year) %>%
  mutate(
    mcf_mpca_industrial = na_kalman(mcf_mpca_industrial),
    mpca_data_type = case_when(
      emissions_year >= 2016 ~ "measured",
      TRUE ~ "backcasted"
    )
  ) %>%
  ungroup()

# Step 2
industrial_combined_2011_on <- expand.grid(
  emissions_year = 2011:industrial_last_year,
  county_name = all_industrial_counties,
  stringsAsFactors = FALSE
) %>%
  left_join(
    ghgrp_county_combustion %>% select(emissions_year, county_name, mcf_ghgrp_industrial),
    by = c("emissions_year", "county_name")
  ) %>%
  left_join(
    mpca_county_backcasted %>% select(emissions_year, county_name, mcf_mpca_industrial),
    by = c("emissions_year", "county_name")
  ) %>%
  mutate(
    mcf_ghgrp_industrial = replace_na(mcf_ghgrp_industrial, 0),
    mcf_mpca_industrial = replace_na(mcf_mpca_industrial, 0),
    mcf_industrial_combined = mcf_ghgrp_industrial + mcf_mpca_industrial
  )

# Step 3
industrial_combustion_full <- expand.grid(
  emissions_year = 2005:industrial_last_year,
  county_name = all_industrial_counties,
  stringsAsFactors = FALSE
) %>%
  left_join(
    industrial_combined_2011_on %>%
      select(emissions_year, county_name, mcf_industrial_combined),
    by = c("emissions_year", "county_name")
  ) %>%
  group_by(county_name) %>%
  arrange(emissions_year) %>%
  mutate(
    mcf_industrial_combined = na_kalman(mcf_industrial_combined),
    data_type = case_when(
      emissions_year >= 2011 ~ "measured/modeled",
      TRUE ~ "backcasted"
    )
  ) %>%
  ungroup()


## examine how emissions change at the breakpoints
ggplot(
  industrial_combustion_full,
  aes(x = emissions_year, y = mcf_industrial_combined, col = county_name)
) +
  geom_line() +
  geom_vline(xintercept = c(2011, 2016), linetype = "dashed", alpha = 0.4) +
  labs(
    title = "Industrial natural gas: combined GHGRP + MPCA with backcast",
    subtitle = "Dashed lines: GHGRP start (2011), MPCA start (2016)",
    y = "mcf", x = NULL
  )


# ── County buildings total ───────────────────────────────────────────────────

county_buildings_mcf <- county_mcf %>%
  left_join(powerplant_natgas, by = c("county_name", "emissions_year")) %>%
  left_join(refinery_natgas, by = c("county_name", "emissions_year")) %>%
  left_join(
    select(industrial_combustion_full, county_name, emissions_year, mcf_industrial_combined, data_type),
    by = c("county_name", "emissions_year")
  ) %>%
  mutate(
    across(c(mcf_powerplant, mcf_powerplant_thermal, mcf_refinery), ~ replace_na(.x, 0)),
    mcf_less_powerplant = mcf_delivered - mcf_powerplant
  )

# Hold industrial and refinery at their recent shares of non-power-plant gas
# after the last measured year
industrial_share <- county_buildings_mcf %>%
  filter(emissions_year %in% industrial_share_years) %>%
  group_by(county_name) %>%
  summarise(
    industrial_share = mean(replace_na(mcf_industrial_combined, 0) / mcf_less_powerplant),
    refinery_share = mean(mcf_refinery / mcf_less_powerplant),
    .groups = "drop"
  )

message(
  "\nIndustrial and refinery shares of (7610 - power plants), ",
  min(industrial_share_years), "-", max(industrial_share_years), ":"
)
print(industrial_share)

county_buildings <- county_buildings_mcf %>%
  left_join(industrial_share, by = "county_name") %>%
  mutate(
    industrial_data_type = case_when(
      emissions_year > industrial_last_year ~ paste0("held_", min(industrial_share_years), "_", max(industrial_share_years), "_share"),
      is.na(mcf_industrial_combined) ~ "none",
      TRUE ~ data_type
    ),
    mcf_industrial = case_when(
      emissions_year > industrial_last_year ~ mcf_less_powerplant * industrial_share,
      TRUE ~ replace_na(mcf_industrial_combined, 0)
    ),
    mcf_refinery = case_when(
      emissions_year > industrial_last_year ~ mcf_less_powerplant * refinery_share,
      TRUE ~ mcf_refinery
    ),
    mcf_buildings = mcf_delivered - mcf_powerplant - mcf_industrial - mcf_refinery
  ) %>%
  select(
    emissions_year, county_name, mcf_delivered, mcf_powerplant,
    mcf_powerplant_thermal, mcf_refinery, mcf_industrial, industrial_data_type,
    mcf_buildings
  ) %>%
  arrange(county_name, emissions_year)

# ── Checks ───────────────────────────────────────────────────────────────────

stopifnot(
  "Negative county buildings gas" = all(county_buildings$mcf_buildings >= 0, na.rm = TRUE),
  "Point sources exceed 7610 total" =
    all(county_buildings$mcf_powerplant + county_buildings$mcf_industrial +
      county_buildings$mcf_refinery <= county_buildings$mcf_delivered, na.rm = TRUE)
)

p_county_buildings <- county_buildings %>%
  select(emissions_year, county_name, Delivered = mcf_delivered, Buildings = mcf_buildings) %>%
  pivot_longer(c(Delivered, Buildings), names_to = "series", values_to = "mcf") %>%
  ggplot(aes(emissions_year, mcf / 1e6, linetype = series)) +
  geom_line() +
  geom_vline(xintercept = industrial_last_year + 0.5, linetype = "dotted", alpha = 0.5) +
  facet_wrap(~county_name, scales = "free_y") +
  labs(
    title = "County natural gas: 7610 deliveries vs. buildings",
    subtitle = "Buildings = 7610 - power plants - refineries - industrial; dotted line: industrial held after this year",
    x = NULL, y = "Million Mcf", linetype = NULL
  )
p_county_buildings

# ── Save ─────────────────────────────────────────────────────────────────────

saveRDS(county_buildings, file.path(here::here(), "_energy/data/county_buildings_natgas.rds"))

message(sprintf(
  "\nSaved county_buildings_natgas.rds: %d county-years, %d-%d",
  nrow(county_buildings), min(county_buildings$emissions_year), max(county_buildings$emissions_year)
))
