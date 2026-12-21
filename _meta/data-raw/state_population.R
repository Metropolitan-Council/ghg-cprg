source("R/_load_pkgs.R")
cprg_county_meta <- readRDS("_meta/data/cprg_county_meta.RDS")

# run county population first
census_county_population <- readRDS("_meta/data/census_county_population.RDS")


state_population <- census_county_population %>%
  group_by(state_name, state_abb, population_data_source, population_year) %>%
  summarize(
    state_population = sum(population, na.rm = T),
    .groups = "keep"
  ) %>%
  clean_names() %>%
  ungroup() %>%
  mutate(population_year = as.numeric(population_year))
# state totals are summed from the same Census county series used everywhere
# else, so county/state proportions share one source in every year.
# State demographer totals remain in state_population_demographer.RDS

# create metadata
state_population_meta <-
  bind_rows(
    cprg_county_meta,
    tribble(
      ~Column, ~Class, ~Description,
      "population_year", class(state_population$population_year), "Population estimate year",
      "state_population", class(state_population$state_population), "Total state population estimate",
      "population_data_source", class(state_population$population_data_source), "Population estimate data source"
    )
  ) %>%
  filter(Column %in% names(state_population))

saveRDS(state_population, "_meta/data/state_population.RDS")
saveRDS(state_population_meta, "_meta/data/state_population_meta.RDS")
