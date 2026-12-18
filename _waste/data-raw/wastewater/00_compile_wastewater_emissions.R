# Municipal wastewater emissions (EPA SIT Wastewater Module, per-capita method)
# County level: 11-county CPRG area, census county population
# CTU level: 7-county region, Met Council CTU population
source("R/_load_pkgs.R")
source("R/global_warming_potential.R")

# last inventory year; population may run further but the inventory stops here
max_year <- 2024

# 01 ----------------------------------------------------------------------
source("_waste/data-raw/wastewater/01_compile_ww_constants.R")
source("_waste/data-raw/wastewater/01_compile_ww_protein_consumption.R")

# 02 ----------------------------------------------------------------------
source("_waste/data-raw/wastewater/02_compile_ww_municipal_ch4.R")
source("_waste/data-raw/wastewater/02_compile_ww_municipal_n2o_direct.R")

# 03 ----------------------------------------------------------------------
source("_waste/data-raw/wastewater/03_compile_ww_municipal_n2o_effluent.R")


# shared calculation ------------------------------------------------------
# takes any table with `population` and `emissions_year`,
# returns one row per input row and source
calc_wastewater_emissions <- function(df) {
  df %>%
    mutate(
      Municipal_CH4 = calculate_mww_ch4_emissions(population, emissions_year)$value_emissions,
      Municipal_N2O_direct = calculate_mww_n2o_direct_emissions(population, emissions_year)$value_emissions,
      Municipal_N2O_effluent = calculate_mww_n2o_effluent_emissions(population, emissions_year)$value_emissions
    ) %>%
    pivot_longer(
      cols = starts_with("Municipal_"),
      names_to = "source",
      values_to = "value_emissions"
    ) %>%
    mutate(
      sector = "Waste",
      category = "Wastewater",
      data_source = "EPA State Inventory Tool - Wastewater Module",
      units_emissions = if_else(source == "Municipal_CH4", "Metric tons CH4", "Metric tons N2O"),
      mt_co2e = value_emissions * if_else(source == "Municipal_CH4", gwp$ch4, gwp$n2o)
    )
}


# County-level emissions (11-county CPRG area) ----------------------------
county_wastewater_emissions <- readRDS("_meta/data/census_county_population.RDS") %>%
  filter(cprg_area) %>%
  mutate(
    emissions_year = as.numeric(population_year),
    state = state_abb
  ) %>%
  filter(between(emissions_year, 2005, max_year)) %>%
  calc_wastewater_emissions() %>%
  select(
    emissions_year, geoid, county_name, state_name, state,
    sector, category, source, data_source,
    value_emissions, units_emissions, mt_co2e
  ) %>%
  arrange(state, county_name, emissions_year, source)

county_wastewater_emissions_meta <-
  bind_rows(
    tibble::tribble(
      ~"Column", ~"Class", ~"Description",
      "emissions_year", class(county_wastewater_emissions$emissions_year), "Emissions estimation year"
    ),
    readRDS("_meta/data/cprg_county_meta.RDS") %>% filter(Column == "geoid"),
    tibble::tribble(
      ~"Column", ~"Class", ~"Description",
      "county_name", class(county_wastewater_emissions$county_name), "County name",
      "state_name", class(county_wastewater_emissions$state_name), "State name",
      "state", class(county_wastewater_emissions$state), "State name (abbreviated)",
      "sector", class(county_wastewater_emissions$sector), "Emissions sector. One of Transportation, Energy, Waste, Nature, Agriculture",
      "category", class(county_wastewater_emissions$category), "Category of emissions within given sector",
      "source", class(county_wastewater_emissions$source), "Source of emissions. Most detailed sub-category in this table",
      "data_source", class(county_wastewater_emissions$data_source), "Activity data source",
      "value_emissions", class(county_wastewater_emissions$value_emissions), "Numerical value of emissions",
      "units_emissions", class(county_wastewater_emissions$units_emissions), "Units and gas type of emissions",
      "mt_co2e", class(county_wastewater_emissions$mt_co2e), "Metric tons of gas in CO2 equivalency"
    )
  )

saveRDS(county_wastewater_emissions, "./_waste/data/county_wastewater_emissions.rds")
saveRDS(county_wastewater_emissions_meta, "./_waste/data/county_wastewater_emissions_meta.rds")


# CTU-level emissions (7-county only) -------------------------------------
ctu_wastewater_emissions <- readRDS("_meta/data/ctu_population.RDS") %>%
  rename(emissions_year = inventory_year, population = ctu_population) %>%
  filter(between(emissions_year, 2005, max_year)) %>%
  calc_wastewater_emissions() %>%
  select(
    emissions_year, geoid, ctuid, ctu_name, ctu_class,
    sector, category, source, data_source,
    value_emissions, units_emissions, mt_co2e
  ) %>%
  arrange(ctu_name, emissions_year, source)


# checks ------------------------------------------------------------------
stopifnot(
  "Missing county wastewater emissions" = !anyNA(county_wastewater_emissions$mt_co2e),
  "Missing CTU wastewater emissions" = !anyNA(ctu_wastewater_emissions$mt_co2e),
  "County wastewater years incomplete" =
    setequal(unique(county_wastewater_emissions$emissions_year), 2005:max_year),
  "CTU wastewater years incomplete" =
    setequal(unique(ctu_wastewater_emissions$emissions_year), 2005:max_year)
)

# 7-county totals from county (census) and CTU (Met Council) populations
# should track closely; any gap comes only from the two population sources
waldo::compare(
  county_wastewater_emissions %>%
    filter(state == "MN", !county_name %in% c("Sherburne", "Chisago")) %>%
    summarize(mt_co2e = sum(mt_co2e), .by = emissions_year),
  ctu_wastewater_emissions %>%
    summarize(mt_co2e = sum(mt_co2e), .by = emissions_year),
  tolerance = 0.02,
  max_diffs = 20
)

ctu_wastewater_emissions_meta <-
  bind_rows(
    tibble::tribble(
      ~"Column", ~"Class", ~"Description",
      "emissions_year", class(ctu_wastewater_emissions$emissions_year), "Emissions estimation year"
    ),
    readRDS("_meta/data/cprg_county_meta.RDS") %>% filter(Column == "geoid"),
    tibble::tribble(
      ~"Column", ~"Class", ~"Description",
      "ctuid", class(ctu_wastewater_emissions$ctuid), "CTU census tag",
      "ctu_name", class(ctu_wastewater_emissions$ctu_name), "CTU name",
      "ctu_class", class(ctu_wastewater_emissions$ctu_class), "CTU class (either CITY, TOWNSHIP, or UNORGANIZED TERRITORY)",
      "sector", class(ctu_wastewater_emissions$sector), "Emissions sector. One of Transportation, Energy, Waste, Nature, Agriculture",
      "category", class(ctu_wastewater_emissions$category), "Category of emissions within given sector",
      "source", class(ctu_wastewater_emissions$source), "Source of emissions. Most detailed sub-category in this table",
      "data_source", class(ctu_wastewater_emissions$data_source), "Activity data source",
      "value_emissions", class(ctu_wastewater_emissions$value_emissions), "Numerical value of emissions",
      "units_emissions", class(ctu_wastewater_emissions$units_emissions), "Units and gas type of emissions",
      "mt_co2e", class(ctu_wastewater_emissions$mt_co2e), "Metric tons of gas in CO2 equivalency"
    )
  )

saveRDS(ctu_wastewater_emissions, "./_waste/data/ctu_wastewater_emissions.rds")
saveRDS(ctu_wastewater_emissions_meta, "./_waste/data/ctu_wastewater_emissions_meta.rds")
