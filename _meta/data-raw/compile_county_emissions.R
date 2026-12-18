# compile emissions from all sectors into a single data table
source("R/_load_pkgs.R")
cprg_county <- readRDS("_meta/data/cprg_county.RDS")

cprg_county_pop <- readRDS("_meta/data/census_county_population.RDS") %>%
  filter(cprg_area == TRUE) %>%
  mutate(
    population_year = as.numeric(population_year)
  ) %>%
  select(-cprg_area)

# transportation -----
transportation_emissions <- readRDS("_transportation/data/onroad_emissions.RDS") %>%
  ungroup() %>%
  filter(emissions_year >= 2005) %>%
  mutate(
    sector = "Transportation",
    geog_level = "county",
    source = "On-road",
    category,
    data_source = data_source,
    factor_source = moves_edition,
    value_emissions = round(emissions_metric_tons_co2e, digits = 2),
    unit_emissions = "Metric tons CO2e"
  ) %>%
  select(
    emissions_year,
    geog_level,
    county_name,
    sector,
    category,
    source,
    value_emissions,
    unit_emissions,
    data_source,
    factor_source
  )

aviation_emissions <- readRDS("_transportation/data/aviation_emissions.RDS") %>%
  ungroup() %>%
  mutate(
    sector = "Transportation",
    geog_level = "county",
    county_name = geog_name,
    source = "MSP airport",
    category = "Aviation",
    data_source = data_source,
    factor_source = data_source,
    value_emissions = round(value_emissions, digits = 2),
    unit_emissions = "Metric tons CO2e",
    emissions_year = inventory_year
  ) %>%
  bind_rows(readRDS("_transportation/data/reliever_airport_emissions.RDS") %>%
    mutate(
      geog_level = "county",
      county_name = geog_name,
      source = "Reliever airport",
      category = "Aviation",
      value_emissions = round(value_emissions, digits = 2),
      unit_emissions = "Metric tons CO2e",
      emissions_year = inventory_year
    )) %>%
  ungroup() %>%
  filter(emissions_year >= 2005) %>%
  select(names(transportation_emissions))


# waste -----
## wastewater ----
ww_emissions <- readRDS("_waste/data/county_wastewater_emissions.rds") %>%
  mutate(
    geog_level = "county",
    factor_source = data_source,
    value_emissions = mt_co2e,
    unit_emissions = "Metric tons CO2e",
    emissions_year = as.numeric(emissions_year)
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))


## solid waste -----
solid_waste <- readRDS("_waste/data/county_solid_waste_emissions.RDS") %>%
  left_join(cprg_county %>% select(county_name, geoid), by = c("geoid")) %>%
  ungroup() %>%
  mutate(
    geog_level = "county",
    unit_emissions = "Metric tons CO2e"
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))


# energy -----

## electricity ----

collar_electric_emissions <- readRDS("_energy/data/electric_natgas_nrel_proportioned_expanded.RDS") %>%
  filter(
    source == "Electricity",
    county_name %in% c("St. Croix", "Pierce", "Chisago", "Sherburne")
  ) %>%
  mutate(
    sector = str_to_title(sector),
    geog_level = "county",
    source = paste(sector, "electricity")
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))

electric_emissions <- readRDS("_energy/data/county_elec_emissions_by_sector.RDS") %>%
  mutate(
    geog_level = "county",
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions)) %>%
  bind_rows(collar_electric_emissions)

## natural gas ----

wi_natural_gas_emissions <- readRDS("_energy/data/electric_natgas_nrel_proportioned_expanded.RDS") %>%
  filter(
    source == "Natural gas",
    county_name %in% c("St. Croix", "Pierce")
  ) %>%
  mutate(
    sector = str_to_title(sector),
    geog_level = "county",
    category = "Building fuel",
    source = paste(sector, "natural gas")
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))

natural_gas_emissions <- readRDS("_energy/data/county_natgas_emissions_by_sector.RDS") %>%
  filter(
    source == "Natural gas",
    sector != "Powerplant",
    sector != "Refinery"
  ) %>%
  mutate(
    sector = if_else(sector == "Business",
      "Commercial",
      sector
    ),
    geog_level = "county",
    source = paste(sector, "natural gas")
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions)) %>%
  bind_rows(wi_natural_gas_emissions)


## propane and kerosene ----

propane_kerosene_emissions <- readRDS("_energy/data/county_propane_fueloil_activity_emissions.RDS") %>%
  group_by() %>%
  mutate(
    geog_level = "county",
    category = "Building fuel",
    source = "Residential liquid fuel",
    data_source = "EIA SEDS; ACS",
    factor_source = "EPA GHG Emission Factors Hub (2021)"
  ) %>%
  rename(unit_emissions = units_emissions) %>%
  select(names(transportation_emissions))

# agriculture ----


agriculture_emissions <- readRDS("_agriculture/data/agricultural_emissions_county.rds") %>%
  left_join(cprg_county %>% select(county_name, geoid), by = join_by(geoid)) %>%
  mutate(
    emissions_year = inventory_year,
    sector = "Agriculture",
    geog_level = "county",
    category = category,
    value_emissions = mt_co2e,
    unit_emissions = "Metric tons CO2e",
    source = stringr::str_to_sentence(source),
    data_source = data_source,
    factor_source = factor_source
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))


# industrial ----

industrial_emissions <- readRDS("_industrial/data/modeled_industrial_baseline_emissions.RDS") %>%
  ungroup() %>%
  mutate(
    value_emissions,
    unit_emissions = "Metric tons CO2e",
    emissions_year = as.numeric(inventory_year),
    geog_level = "county",
    source = str_to_sentence(source),
    category = case_when(
      category == "Stationary combustion" & source == "Natural gas" ~ str_to_sentence(paste(sector, source)),
      category == "Stationary combustion" & source != "Natural gas" ~ str_to_sentence(paste(sector, "fuel combustion")),
      TRUE ~ category
    )
  ) %>%
  group_by(emissions_year, unit_emissions, county_name, geog_level, county_id, sector, category, source, data_source, factor_source) %>%
  summarize(value_emissions = sum(value_emissions), .groups = "keep") %>%
  ungroup() %>%
  select(names(transportation_emissions))


# natural systems ----

natural_systems_sequestration <- readRDS("_nature/data/nlcd_county_landcover_sequestration_allyrs.RDS") %>%
  filter(inventory_year >= 2005) %>%
  mutate(
    emissions_year = inventory_year,
    sector = "Natural Systems",
    geog_level = "county",
    category = "Sequestration",
    factor_source = "Various primary literature",
    value_emissions = sequestration_potential,
    unit_emissions = "Metric tons CO2e"
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))

freshwater_emissions <- readRDS("_nature/data/nhd_ctu_waterways_emissions_allyrs.RDS") %>%
  filter(inventory_year >= 2005) %>%
  mutate(
    emissions_year = inventory_year,
    sector = "Natural Systems",
    geog_level = "county",
    category = "Freshwater",
    source = stringr::str_to_sentence(str_replace_all(source, "_", " ")),
    value_emissions = mt_co2e,
    unit_emissions = "Metric tons CO2e"
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))


# combine and write metadata----

emissions_all <- bind_rows(
  transportation_emissions,
  aviation_emissions,
  propane_kerosene_emissions,
  electric_emissions,
  natural_gas_emissions,
  industrial_emissions,
  ww_emissions,
  solid_waste,
  agriculture_emissions,
  natural_systems_sequestration,
  freshwater_emissions
) %>%
  left_join(
    cprg_county %>%
      sf::st_drop_geometry() %>%
      select(county_name, geoid),
    by = "county_name"
  ) %>%
  mutate(
    category = factor(
      category,
      c(
        "Electricity",
        "Building fuel",
        "Passenger vehicles",
        "Buses",
        "Trucks",
        "Aviation",
        "Wastewater",
        "Solid waste",
        "Livestock",
        "Cropland",
        "Commercial fuel combustion",
        "Commercial natural gas",
        "Industrial fuel combustion",
        "Industrial natural gas",
        "Industrial processes",
        "Refinery processes",
        "Sequestration",
        "Freshwater"
      ),
      ordered = TRUE
    )
  ) %>%
  #  join county population and calculate per capita emissions
  left_join(
    cprg_county_pop %>%
      select(
        geoid,
        population_year,
        county_total_population = population,
        population_data_source
      ),
    by = join_by(geoid, emissions_year == population_year)
  ) %>%
  rowwise() %>%
  mutate(
    emissions_per_capita = round(value_emissions / county_total_population, digits = 2),
    value_emissions = round(value_emissions, digits = 2)
  ) %>%
  select(emissions_year, geog_level, geoid, county_name, everything()) %>%
  ungroup()

emissions_all_meta <- bind_rows(
  tibble::tribble(
    ~"Column", ~"Class", ~"Description",
    "emissions_year", class(emissions_all$emissions_year), "Emissions estimation year",
    "geog_level", class(emissions_all$geog_level), "Geography level; city or county"
  ) %>% mutate(Class = as.list(Class)),
  readRDS("_meta/data/cprg_county_meta.RDS") %>%
    filter(Column == "geoid") %>%
    mutate(Class = as.list(Class)),
  tibble::tribble(
    ~"Column", ~"Class", ~"Description",
    "county_name", class(emissions_all$emissions_year), "Name of geographic area",
    "sector", class(emissions_all$sector), paste0(
      "Emissions sector. One of ",
      paste0(unique(emissions_all$sector), collapse = ", ")
    ),
    "category", class(emissions_all$category), "Category of emissions within given sector",
    "source", class(emissions_all$source), "Source of emissions. Most detailed sub-category in this table",
    "value_emissions", class(emissions_all$value_emissions), "Annual total metric tons CO~2~ and CO~2~ equivalent attributed to the given geography for given year",
    "data_source", class(emissions_all$data_source), "Activity data source",
    "factor_source", class(emissions_all$factor_source), "Emissions factor data source",
    "county_total_population", class(emissions_all$county_total_population), "Total geography population",
    "population_data_source", class(emissions_all$population_data_source), "Population data source",
    "emissions_per_capita", class(emissions_all$emissions_per_capita), "Metric tons CO~2~e per person living in given county for given sector and category"
  ) %>% mutate(Class = as.list(Class))
)


# waldo::compare(emissions_all, readRDS("_meta/data/cprg_county_emissions.RDS"))


saveRDS(emissions_all, "_meta/data/cprg_county_emissions.RDS")
saveRDS(emissions_all_meta, "_meta/data/cprg_county_emissions_meta.RDS")
write.csv(emissions_all, "_meta/data/cprg_county_emissions.CSV", row.names = FALSE)

### carbon stock

natural_systems_stock <- readRDS("_nature/data/nlcd_county_landcover_sequestration_allyrs.RDS") %>%
  filter(inventory_year >= 2005) %>%
  mutate(
    emissions_year = inventory_year,
    sector = "Natural Systems",
    geog_level = "county",
    category = "Sequestration",
    factor_source = "Various primary literature",
    value_emissions = round(stock_potential, digits = 2),
    unit_emissions = "Metric tons CO2e"
  ) %>%
  ungroup() %>%
  select(names(transportation_emissions))

saveRDS(natural_systems_stock, "_meta/data/cprg_county_carbon_stock.RDS")
# saveRDS(emissions_all_meta, "_meta/data/cprg_county_carbon_stock_meta.RDS")

# save emissions to shared drive location
# source("R/fetch_path.R")

# if (fs::dir_exists(fetch_path())) {
#   write.csv(emissions_all, paste0(fetch_path(), "/cprg_county_emissions.CSV"), row.names = FALSE)
# }
