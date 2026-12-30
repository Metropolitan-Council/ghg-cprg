# Solid waste emissions tests
# Written to survive periodic inventory updates: no hard-coded end year,
# row counts, or emissions values. Tests check structure, internal
# consistency, and direction/magnitude rather than exact numbers.

county_sw <- readRDS(file.path(here::here(), "_waste/data/county_solid_waste_emissions.rds"))
ctu_sw <- readRDS(file.path(here::here(), "_waste/data/ctu_solid_waste_emissions.rds"))
mn_sw_gas <- readRDS(file.path(here::here(), "_waste/data/solid_waste_mn_by_gas.rds"))
source(file.path(here::here(), "R/global_warming_potential.R"))


mn_sw <- county_sw %>% filter(stringr::str_starts(geoid, "27"))
collar_counties <- c("27025", "27141") # Chisago, Sherburne

to_co2e <- function(df) {
  df %>%
    mutate(
      value_emissions = case_when(
        units_emissions == "Metric tons CH4" ~ value_emissions * gwp$ch4,
        units_emissions == "Metric tons N2O" ~ value_emissions * gwp$n2o,
        units_emissions == "Metric tons CO2" ~ value_emissions * gwp$co2
      )
    )
}

testthat::test_that("solid waste years are complete and contiguous", {
  years <- sort(unique(county_sw$emissions_year))

  testthat::expect_equal(min(years), 2005)
  testthat::expect_equal(years, seq(2005, max(years)))

  # every county, CTU output, and gas breakdown covers the same years
  county_sw %>%
    summarize(n_years = n_distinct(emissions_year), .by = geoid) %>%
    pull(n_years) %>%
    unique() %>%
    testthat::expect_equal(length(years))

  testthat::expect_setequal(unique(ctu_sw$emissions_year), years)
  testthat::expect_setequal(unique(mn_sw_gas$emissions_year), years)
})

testthat::test_that("solid waste panel has no gaps or duplicates", {
  # each county x year x source appears once
  testthat::expect_true(all(count(county_sw, geoid, emissions_year, source)$n == 1))

  # each county reports the same set of sources every year
  county_sw %>%
    summarize(n_sources = n_distinct(source), .by = c(geoid, emissions_year)) %>%
    summarize(n_values = n_distinct(n_sources), .by = geoid) %>%
    pull(n_values) %>%
    testthat::expect_equal(rep(1, n_distinct(county_sw$geoid)))

  testthat::expect_false(anyNA(county_sw$value_emissions))
  testthat::expect_false(anyNA(ctu_sw$value_emissions))
  testthat::expect_true(all(county_sw$value_emissions >= 0))
  testthat::expect_true(all(mn_sw$value_activity >= 0))
})

testthat::test_that("MN emission factors are constant within each source", {
  # emissions are activity x a fixed factor per source; a factor that
  # varies points to a units or join problem in the SCORE activity data
  mn_sw %>%
    filter(value_activity > 0) %>%
    mutate(ef = value_emissions / value_activity) %>%
    summarize(ef_range = max(ef) - min(ef), .by = source) %>%
    pull(ef_range) %>%
    max() %>%
    testthat::expect_lt(1e-8)
})

testthat::test_that("MN gas breakdown adds up to MN totals", {
  gas_total <- mn_sw_gas %>%
    to_co2e() %>%
    summarize(gas = sum(value_emissions), .by = c(geoid, emissions_year, source))

  compare <- mn_sw %>%
    inner_join(gas_total, by = c("geoid", "emissions_year", "source"))

  testthat::expect_equal(nrow(compare), nrow(mn_sw))
  testthat::expect_equal(compare$gas, compare$value_emissions, tolerance = 1e-6)
})

testthat::test_that("WI gas breakdown adds up", {
  wi_emissions <- readRDS(file.path(
    here::here(),
    "_waste/data/solid_waste_wi.rds"
  )) %>%
    group_by(
      geoid,
      emissions_year
    ) %>%
    summarize(
      value_emissions = sum(value_emissions)
    )

  wi_emissions_gas <- readRDS(file.path(
    here::here(),
    "_waste/data/solid_waste_by_gas_wi.rds"
  )) %>%
    to_co2e() %>%
    group_by(
      geoid,
      emissions_year
    ) %>%
    summarize(
      value_emissions = sum(value_emissions)
    )

  testthat::expect_equal(wi_emissions$value_emissions, wi_emissions_gas$value_emissions)
})

testthat::test_that("no implausible year-over-year jumps", {
  # SCORE tonnages are noisier than population, so thresholds are wide.
  # Collar counties are excluded at the county level (small totals,
  # e.g. Sherburne's 2024 landfill jump) but still count in the region total.
  yoy <- county_sw %>%
    summarize(value_emissions = sum(value_emissions), .by = c(geoid, emissions_year)) %>%
    arrange(geoid, emissions_year) %>%
    mutate(pct_change = value_emissions / lag(value_emissions) - 1, .by = geoid) %>%
    filter(!is.na(pct_change))

  yoy %>%
    filter(!geoid %in% collar_counties) %>%
    pull(pct_change) %>%
    abs() %>%
    max() %>%
    testthat::expect_lt(0.35)

  county_sw %>%
    summarize(value_emissions = sum(value_emissions), .by = emissions_year) %>%
    arrange(emissions_year) %>%
    mutate(pct_change = value_emissions / lag(value_emissions) - 1) %>%
    pull(pct_change) %>%
    abs() %>%
    max(na.rm = TRUE) %>%
    testthat::expect_lt(0.15)
})

testthat::test_that("Hennepin has the largest solid waste emissions every year", {
  largest <- county_sw %>%
    summarize(value_emissions = sum(value_emissions), .by = c(geoid, emissions_year)) %>%
    slice_max(value_emissions, n = 1, by = emissions_year)

  testthat::expect_true(all(largest$geoid == "27053"))
})

testthat::test_that("CTU totals add back to 7-county totals", {
  # CTUs split county totals by population share, so sums should match exactly
  county_total <- mn_sw %>%
    filter(!geoid %in% collar_counties) %>%
    summarize(county = sum(value_emissions), .by = emissions_year)

  ctu_total <- ctu_sw %>%
    summarize(ctu = sum(value_emissions), .by = c(emissions_year))

  compare <- full_join(county_total, ctu_total, by = c("emissions_year"))

  testthat::expect_false(anyNA(compare))
  testthat::expect_equal(compare$ctu, compare$county, tolerance = 1e-6)
})

testthat::test_that("compiled county emissions match the solid waste output", {
  compiled <- readRDS(file.path(here::here(), "_meta/data/cprg_county_emissions.RDS")) %>%
    filter(category == "Solid waste") %>%
    summarize(compiled = sum(value_emissions), .by = emissions_year)

  source_total <- county_sw %>%
    summarize(source = sum(value_emissions), .by = emissions_year)

  compare <- inner_join(compiled, source_total, by = "emissions_year")

  testthat::expect_setequal(compiled$emissions_year, source_total$emissions_year)
  testthat::expect_equal(compare$compiled, compare$source, tolerance = 1e-6)
})

