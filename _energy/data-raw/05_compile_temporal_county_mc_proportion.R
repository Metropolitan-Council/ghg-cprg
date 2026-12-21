# develop natural gas sector proportioning script based on met council data analyses
# basic process is:
#   county utility total (7610)
#     - power plants (EIA-923; CHP thermal gas counted as industrial) } from
#     - refineries (GHGRP, years inside 7610)                          } 03_
#     - industrial combustion (GHGRP subpart C + MPCA industrial)      } script
#     - residential  (CTU model-derived)
#     = commercial remainder


source("R/_load_pkgs.R")
source("R/global_warming_potential.R")

# CTU natural gas (residential + business)

ctu_ng <- readRDS(file.path(
  here::here(), "_energy/data/_ctu_natgas_emissions.rds"
))

# county 7610 totals with power plants and industrial combustion separated
# (03_compile_county_buildings_natgas.R)
county_buildings <- readRDS(file.path(
  here::here(), "_energy/data/county_buildings_natgas.rds"
))

# ── Sector aggregation from CTU model ────────────────────────────────────────

county_res <- ctu_ng %>%
  filter(
    sector == "Residential",
    source == "Natural Gas"
  ) %>%
  group_by(county_name, emissions_year, sector, category, source) %>%
  summarize(mcf = sum(mcf), .groups = "drop")

county_business_rf <- ctu_ng %>%
  filter(
    sector == "Business",
    source == "Natural Gas"
  ) %>%
  group_by(county_name, emissions_year) %>%
  summarize(mcf_business_rf = sum(mcf, na.rm = TRUE), .groups = "drop")

# ── Build wide county table with all sectors + residual ──────────────────────

county_wide <- county_buildings %>%
  left_join(
    county_res %>%
      group_by(county_name, emissions_year) %>%
      summarise(Residential = sum(mcf), .groups = "drop"),
    by = c("county_name", "emissions_year")
  ) %>%
  transmute(
    county_name, emissions_year, mcf_delivered,
    Residential,
    # CHP thermal gas (e.g. Cottage Grove steam to 3M) is industrial use;
    # only gas burned for electricity is labeled Powerplant
    Industrial = mcf_industrial + mcf_powerplant_thermal,
    Powerplant = mcf_powerplant - mcf_powerplant_thermal,
    Refinery_measured = mcf_refinery
  ) %>%
  left_join(county_business_rf, by = c("county_name", "emissions_year")) %>%
  rename(Business = mcf_business_rf) %>%
  mutate(
    Business = replace_na(Business, 0),
    Residual = mcf_delivered - (Residential + Business + Industrial + Powerplant + Refinery_measured)
  )

# ── Save pre-adjustment residual diagnostic graph ────────────────────────────

# (a) Residual diagnostic with bold residual line
p_residual_diagnostic <- county_wide %>%
  filter(emissions_year >= 2013) %>%
  pivot_longer(Residential:Residual, names_to = "sector", values_to = "mcf") %>%
  ggplot(aes(
    x = emissions_year, y = mcf / 1e6, color = sector,
    linewidth = sector
  )) +
  geom_line() +
  geom_point(size = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.3) +
  scale_linewidth_manual(values = c(
    "Residual" = 1.2, "Residential" = 0.5,
    "Business" = 0.5, "Industrial" = 0.5,
    "Powerplant" = 0.5, "Refinery_measured" = 0.5
  ), guide = "none") +
  facet_wrap(~county_name, scales = "free_y") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Natural Gas: All Sectors + Residual vs 7610 Total (pre-adjustment)",
    x = NULL, y = "MCF (millions)", color = "Sector"
  ) +
  theme_minimal()
p_residual_diagnostic

# (b) Stacked bar for 2022 with 7610 total overlay
county_wide %>%
  filter(emissions_year == 2022) %>%
  pivot_longer(c(Residential, Business, Industrial, Powerplant),
    names_to = "sector", values_to = "mcf"
  ) %>%
  ggplot(aes(x = county_name)) +
  geom_col(aes(y = mcf / 1e6, fill = sector)) +
  geom_point(aes(y = mcf_delivered / 1e6), size = 3, shape = 95, stroke = 3) +
  geom_hline(yintercept = 0, alpha = 0.3) +
  scale_fill_manual(values = c(
    "Residential" = "#2166AC",
    "Business"    = "#B2182B",
    "Industrial"  = "#F4A582",
    "Powerplant"  = "#4DAF4A"
  )) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "2022 Natural Gas: Sector Breakdown vs 7610 Total",
    subtitle = "Black marks = 7610 county total",
    x = NULL, y = "MCF (millions)", fill = "Sector"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ── Adjust residential and business to absorb residual ───────────────────────

# 2013-2015 benchmark: average residual as % of (res + business)
residual_benchmark <- county_wide %>%
  filter(
    emissions_year %in% 2013:2015,
    county_name != "Washington"
  ) %>%
  group_by(county_name) %>%
  summarize(
    mean_residual_pct = mean(Residual / (Residential + Business), na.rm = TRUE),
    .groups = "drop"
  )

county_adjusted <- county_wide %>%
  left_join(residual_benchmark, by = "county_name") %>%
  mutate(
    # Washington: measured refinery gas plus any remaining residual becomes
    # Refinery (same total as before measured refinery gas was split out)
    Refinery = if_else(county_name == "Washington",
      mcf_delivered - (Residential + Business + Industrial + Powerplant),
      Refinery_measured
    ),
    # Determine year-specific or benchmark residual
    effective_residual = case_when(
      county_name == "Washington" ~ 0,
      emissions_year >= 2013 ~ Residual,
      TRUE ~ (Residential + Business) * mean_residual_pct
    ),
    # For negative residuals: first absorb from Business up to Industrial amount
    industrial_overlap = case_when(
      effective_residual < 0 ~ pmin(abs(effective_residual), Industrial),
      TRUE ~ 0
    ),
    Business = Business - industrial_overlap,
    remaining_residual = effective_residual + industrial_overlap, # closer to zero or positive
    # Distribute whatever remains proportionally across res and business
    adj_factor = if_else(
      county_name == "Washington" | (Residential + Business) == 0,
      1,
      1 + remaining_residual / (Residential + Business)
    ),
    Residential = Residential * adj_factor,
    Business = Business * adj_factor
  ) %>%
  select(
    -mean_residual_pct, -adj_factor, -effective_residual,
    -industrial_overlap, -remaining_residual, -Refinery_measured
  )

# ── Final output ─────────────────────────────────────────────────────────────

county_mcf_activity <- county_adjusted %>%
  select(county_name, emissions_year, Residential, Business, Industrial, Powerplant, Refinery) %>%
  pivot_longer(Residential:Refinery, names_to = "sector", values_to = "value_activity") %>%
  filter(value_activity != 0 | sector != "Refinery") %>% # drop zero-Refinery rows for non-Washington
  mutate(
    # power plant gas is kept here for reference only; it is accounted for in
    # the electricity inventory and excluded from emissions below
    category = if_else(sector == "Powerplant", "Electricity generation", "Building fuel"),
    source = "Natural gas",
    unit_activity = "MCF delivered"
  )

county_mcf_activity %>%
  ggplot(aes(x = emissions_year, y = value_activity / 1e6, color = sector)) +
  geom_line() +
  geom_point(size = 1) +
  facet_wrap(~county_name, scales = "free_y") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Natural Gas Deliveries by Sector (adjusted)",
    x = NULL, y = "MCF (millions)", color = "Sector"
  ) +
  theme_minimal()

write_rds(county_mcf_activity, here("_energy", "data", "county_natgas_activity_by_sector.RDS"))

### convert to emissions

source("_energy/data-raw/_energy_emissions_factors.R")

county_emissions_by_gas <- county_mcf_activity %>%
  # exclude gas burned for electricity to avoid double counting with the
  # electricity inventory
  filter(sector != "Powerplant") %>%
  group_by(county_name, emissions_year, sector, category, source) %>%
  summarize(mcf = sum(value_activity)) %>%
  ungroup() %>%
  mutate(
    CO2_emissions_mt = mcf * epa_emissionsHub_naturalGas_factor_lbsCO2_perMCF %>%
      units::as_units("pound") %>%
      units::set_units("metric_ton") %>%
      as.numeric(),
    CH4_emissions_mt = mcf * epa_emissionsHub_naturalGas_factor_lbsCH4_perMCF %>%
      units::as_units("pound") %>%
      units::set_units("metric_ton") %>%
      as.numeric(),
    N2O_emissions_mt = mcf * epa_emissionsHub_naturalGas_factor_lbsN2O_perMCF %>%
      units::as_units("pound") %>%
      units::set_units("metric_ton") %>%
      as.numeric(),
    CO2e_emissions_mt = CO2_emissions_mt + CH4_emissions_mt + N2O_emissions_mt
  )

write_rds(county_emissions_by_gas, here("_energy", "data", "county_natgas_emissions_by_gas.RDS"))

county_emissions_out <- county_emissions_by_gas %>%
  select(county_name, emissions_year, sector, category, source, value_emissions = CO2e_emissions_mt) %>%
  mutate(
    unit_emissions = "Metric tons CO2e",
    data_source = case_when(
      sector == "Residential" ~ "Met Council modeling",
      sector == "Business" ~ "Met Council modeling",
      sector == "Refinery" ~ "St. Paul Park refinery (GHGRP) and unaccounted Washington County natural gas",
      sector == "Industrial" & emissions_year > 2023 ~ "EPA and MPCA reporting, held at 2021-2023 share; EIA-923 CHP thermal",
      sector == "Industrial" & emissions_year >= 2011 ~ "EPA and MPCA reporting; EIA-923 CHP thermal",
      sector == "Industrial" & emissions_year < 2011 ~ "EPA and MPCA extrapolation; EIA-923 CHP thermal",
    ),
    factor_source = "Federal Register EPA; 40 CFR Part 98"
  )

write_rds(
  county_emissions_out,
  here("_energy", "data", "county_natgas_emissions_by_sector.RDS")
)
