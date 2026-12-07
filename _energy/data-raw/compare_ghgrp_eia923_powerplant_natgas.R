# compare_ghgrp_eia923_powerplant_natgas.R
# QA: compare power plant natural gas use from GHGRP (current source for the
# power plant subtraction in 05_compile_temporal_county_mc_proportion.R)
# against EIA-923, plant by plant and year by year.
#
# Question: is the GHGRP/EIA gap stable enough to switch the power plant
# series to EIA-923 (which continues past GHGRP's last year)?
#
# Inputs:  _industrial/data/fuel_combustion_activity.rds  (GHGRP subpart C/D)
#          _energy/data-raw/eia_923/eia923_generation_fuel.rds
# Outputs: plant_compare, year_compare (tables); p_ratio, p_totals (ggplots)
#
# Notes:
#   - GHGRP activity is in scf and has no heat content here, so its MMBtu is
#     estimated with EPA's default natural gas HHV (1.026 MMBtu/Mcf, 40 CFR 98
#     Table C-1). EIA reports measured MMBtu. Comparing MMBtu removes most of
#     the heat-content difference; comparing Mcf shows the raw volume gap.
#   - EIA total fuel use (electric + useful thermal) is used, since GHGRP
#     covers all combustion units at the facility.
#   - The plant crosswalk below should move to a 02_ power plant script if the
#     series is switched to EIA-923, and be loaded from there.

source("R/_load_pkgs.R")
library(ggplot2)

ghgrp_hhv_mmbtu_per_mcf <- 1.026

# ── Plant crosswalk (GHGRP facility name -> EIA plant id) ───────────────────

plant_xwalk <- tribble(
  ~plant_label,          ~ghgrp_facility_name,           ~eia_plant_id, ~county_name,
  "High Bridge",         "High Bridge",                  1912L,         "Ramsey",
  "Riverside",           "Riverside (1927)",             1927L,         "Hennepin",
  "Black Dog",           "Black Dog",                    1904L,         "Dakota",
  "Cottage Grove",       "Cottage Grove Cogeneration",   55010L,        "Washington",
  "Blue Lake",           "Blue Lake Generating Plant",   8027L,         "Scott",
  "Inver Hills",         "Inver Hills Generating Plant", 1913L,         "Dakota",
  "Elk River",           "Elk River",                    2039L,         "Sherburne",
  "Allen S King",        "Allen S King",                 1915L,         "Washington",
  "Sherburne County",    "Sherburne County",             6090L,         "Sherburne",
  "Shakopee Energy Park", NA_character_,                 60647L,        "Scott"
)

# ── GHGRP ────────────────────────────────────────────────────────────────────

ghgrp_raw <- readRDS(file.path(here::here(), "_industrial/data/fuel_combustion_activity.rds"))

# Match by facility name regardless of the power_plant flag (Inver Hills is
# flagged FALSE in GHGRP)
ghgrp_pp <- ghgrp_raw %>%
  filter(
    general_fuel_type == "Natural Gas",
    facility_name %in% plant_xwalk$ghgrp_facility_name
  ) %>%
  group_by(ghgrp_facility_name = facility_name, emissions_year = as.integer(reporting_year)) %>%
  summarise(
    ghgrp_mcf = sum(value_activity, na.rm = TRUE) / 1000,
    ghgrp_power_plant_flag = any(power_plant),
    .groups = "drop"
  ) %>%
  mutate(ghgrp_mmbtu_est = ghgrp_mcf * ghgrp_hhv_mmbtu_per_mcf) %>%
  inner_join(select(plant_xwalk, plant_label, ghgrp_facility_name), by = "ghgrp_facility_name")

stopifnot(
  "GHGRP natural gas activity expected in scf" =
    all(ghgrp_raw$units_activity[ghgrp_raw$general_fuel_type == "Natural Gas"] == "scf")
)

# ── EIA-923 ──────────────────────────────────────────────────────────────────

eia_pp <- readRDS(file.path(here::here(), "_energy/data-raw/eia_923/eia923_generation_fuel.rds")) %>%
  filter(fuel_code == "NG", plant_id %in% plant_xwalk$eia_plant_id) %>%
  group_by(eia_plant_id = plant_id, emissions_year) %>%
  summarise(
    eia_mcf = sum(total_fuel_qty, na.rm = TRUE),
    eia_mmbtu = sum(total_fuel_mmbtu, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  inner_join(select(plant_xwalk, plant_label, eia_plant_id), by = "eia_plant_id")

# ── Compare ──────────────────────────────────────────────────────────────────

ghgrp_years <- range(ghgrp_pp$emissions_year)

plant_compare <- full_join(
  select(ghgrp_pp, plant_label, emissions_year, ghgrp_mcf, ghgrp_mmbtu_est, ghgrp_power_plant_flag),
  select(eia_pp, plant_label, emissions_year, eia_mcf, eia_mmbtu),
  by = c("plant_label", "emissions_year")
) %>%
  filter(between(emissions_year, ghgrp_years[1], ghgrp_years[2])) %>%
  mutate(
    source_coverage = case_when(
      !is.na(ghgrp_mcf) & !is.na(eia_mcf) ~ "both",
      is.na(ghgrp_mcf) ~ "EIA only",
      TRUE ~ "GHGRP only"
    ),
    ratio_mcf = ghgrp_mcf / eia_mcf,
    ratio_mmbtu = ghgrp_mmbtu_est / eia_mmbtu
  ) %>%
  arrange(plant_label, emissions_year)

message("\nCoverage by plant (plant-years in GHGRP's year range):")
plant_compare %>%
  count(plant_label, source_coverage) %>%
  pivot_wider(names_from = source_coverage, values_from = n, values_fill = 0) %>%
  print(n = 20)

message("\nGHGRP / EIA ratio by plant (years in both, MMBtu basis):")
plant_compare %>%
  filter(source_coverage == "both", eia_mmbtu > 0) %>%
  group_by(plant_label) %>%
  summarise(
    years = n(),
    median_ratio = median(ratio_mmbtu),
    min_ratio = min(ratio_mmbtu),
    max_ratio = max(ratio_mmbtu),
    mean_eia_mmcf = mean(eia_mcf) / 1000,
    .groups = "drop"
  ) %>%
  arrange(desc(mean_eia_mmcf)) %>%
  print(n = 20)

# Totals over plants present in both sources that year
year_compare <- plant_compare %>%
  filter(source_coverage == "both") %>%
  group_by(emissions_year) %>%
  summarise(
    across(c(ghgrp_mcf, ghgrp_mmbtu_est, eia_mcf, eia_mmbtu), sum),
    .groups = "drop"
  ) %>%
  mutate(
    ratio_mcf = ghgrp_mcf / eia_mcf,
    ratio_mmbtu = ghgrp_mmbtu_est / eia_mmbtu
  )

message("\nAll matched plants, by year:")
print(year_compare, n = 20)

# ── Plots ────────────────────────────────────────────────────────────────────

theme_compare <- theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold", hjust = 0),
    plot.title.position = "plot",
    legend.position = "top",
    legend.justification = "left"
  )

# Ratio by plant: a flat line near a constant means the switch is safe
p_ratio <- plant_compare %>%
  filter(source_coverage == "both", eia_mmbtu > 0) %>%
  ggplot(aes(emissions_year, ratio_mmbtu)) +
  geom_hline(yintercept = 1, color = "grey60", linewidth = 0.4) +
  geom_line(color = "#257de0", linewidth = 0.6) +
  geom_point(color = "#257de0", size = 1.6) +
  facet_wrap(~plant_label, scales = "free_y") +
  labs(
    title = "GHGRP / EIA-923 natural gas use by plant",
    subtitle = "MMBtu basis (GHGRP estimated at 1.026 MMBtu/Mcf); 1.0 = sources agree",
    x = NULL, y = "GHGRP / EIA"
  ) +
  theme_compare

# Annual totals for the matched plants, both sources
p_totals <- year_compare %>%
  select(emissions_year, GHGRP = ghgrp_mmbtu_est, `EIA-923` = eia_mmbtu) %>%
  pivot_longer(-emissions_year, names_to = "source", values_to = "mmbtu") %>%
  ggplot(aes(emissions_year, mmbtu / 1e6, color = source)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.6) +
  scale_color_manual(values = c(GHGRP = "#257de0", `EIA-923` = "#f47230"), name = NULL) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    title = "Power plant natural gas use, matched plants",
    subtitle = "Plants present in both sources each year",
    x = NULL, y = "Million MMBtu"
  ) +
  theme_compare

p_ratio
p_totals
