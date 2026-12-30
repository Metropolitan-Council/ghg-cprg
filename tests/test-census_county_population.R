census_county_population <- readRDS(file.path(here::here(), "_meta/data/census_county_population.RDS")) %>%
  mutate(population_year = as.numeric(population_year))
cprg_county <- readRDS(file.path(here::here(), "_meta/data/cprg_county.RDS"))

# update when the inventory is extended
inventory_years <- 2005:2025

cprg_population <- census_county_population %>%
  filter(cprg_area)

testthat::test_that("County population has expected columns", {
  testthat::expect_equal(
    names(census_county_population),
    c(
      "geoid", "county_name", "state_name", "state_abb", "population_year",
      "population_data_source", "cprg_area", "population"
    )
  )
})

testthat::test_that("All counties are complete in all inventory years", {
  # every Minnesota and Wisconsin county is present
  county_counts <- census_county_population %>%
    distinct(state_name, geoid) %>%
    count(state_name)

  testthat::expect_equal(county_counts$state_name, c("Minnesota", "Wisconsin"))
  testthat::expect_equal(county_counts$n, c(87, 72))

  # every county has a row in every inventory year
  missing_county_years <- expand_grid(
    geoid = unique(census_county_population$geoid),
    population_year = inventory_years
  ) %>%
    anti_join(census_county_population, by = c("geoid", "population_year"))

  testthat::expect_equal(nrow(missing_county_years), 0)

  # one row per county-year, so joins to emissions don't duplicate
  testthat::expect_false(
    any(duplicated(census_county_population[c("geoid", "population_year")]))
  )

  testthat::expect_false(anyNA(census_county_population))
  testthat::expect_true(all(census_county_population$population > 0))
})

testthat::test_that("All CPRG counties are included and flagged", {
  testthat::expect_setequal(cprg_population$geoid, cprg_county$geoid)
})

testthat::test_that("County populations are plausible", {
  # Hennepin is the largest county in either state in every year
  largest <- census_county_population %>%
    filter(state_abb == "MN") %>% 
    group_by(population_year) %>%
    slice_max(population, n = 1)
  testthat::expect_equal(unique(largest$county_name), "Hennepin")

  # Pierce is the smallest CPRG county in every year
  smallest <- cprg_population %>%
    group_by(population_year) %>%
    slice_min(population, n = 1)
  testthat::expect_equal(unique(smallest$county_name), "Pierce")

  # no CPRG county changes more than 10% in a year, including where
  # data sources change (2010, 2011, 2020, 2021)
  annual_change <- cprg_population %>%
    arrange(geoid, population_year) %>%
    group_by(geoid) %>%
    mutate(pct_change = population / lag(population) - 1) %>%
    ungroup() %>%
    filter(!is.na(pct_change))
  testthat::expect_lt(max(abs(annual_change$pct_change)), 0.10)

  # every CPRG county grew over the inventory period
  growth <- cprg_population %>%
    filter(population_year %in% range(inventory_years)) %>%
    arrange(geoid, population_year) %>%
    group_by(geoid) %>%
    summarize(change = last(population) - first(population))
  testthat::expect_true(all(growth$change > 0))
})
