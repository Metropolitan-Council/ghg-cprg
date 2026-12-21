source("R/_load_pkgs.R")
cprg_county <- readRDS("_meta/data/cprg_county.RDS")
cprg_county_meta <- readRDS("_meta/data/cprg_county_meta.RDS")

state_population <- readRDS("_meta/data/state_population.RDS")
census_county_population <- readRDS("_meta/data/census_county_population.RDS")
census_county_population_meta <- readRDS("_meta/data/census_county_population_meta.RDS")

cprg_county_proportions <- census_county_population %>%
  filter(cprg_area == TRUE) %>%
  mutate(
    county_population = population,
    population_year = as.numeric(population_year)
  ) %>%
  left_join(state_population,
    by = c("state_name", "population_year", "population_data_source")
  ) %>%
  mutate(
    county_proportion_of_state_pop = round(county_population / state_population, digits = 6)
  ) %>%
  select(
    state_name, geoid, county_name, population_year, county_population,
    state_population, county_proportion_of_state_pop,
    population_data_source
  )


stopifnot(
  "Missing county proportions" = !anyNA(cprg_county_proportions$county_proportion_of_state_pop),
  "Each county should appear once per year" =
    !anyDuplicated(cprg_county_proportions[c("geoid", "population_year")])
)

cprg_county_proportions_meta <- bind_rows(
  cprg_county_meta,
  census_county_population_meta,
  tribble(
    ~Column, ~Class, ~Description,
    "county_population", class(cprg_county_proportions$county_population), "Total county population estimate",
    "state_population", class(cprg_county_proportions$state_population), "Total state population estimate",
    "county_proportion_of_state_pop", class(cprg_county_proportions$county_proportion_of_state_pop), "Proportion of the county population relative to the total state population",
  )
) %>%
  filter(Column %in% names(cprg_county_proportions)) %>%
  unique()


saveRDS(cprg_county_proportions, "_meta/data/cprg_county_proportions.RDS")
saveRDS(cprg_county_proportions_meta, "_meta/data/cprg_county_proportions_meta.RDS")
