# Wastewater emissions tests
# Written to survive periodic inventory updates: no hard-coded end year,
# row counts, or emissions values. Tests check structure, internal
# consistency, and direction/magnitude rather than exact numbers.

county_ww <- readRDS(file.path(here::here(), "_waste/data/county_wastewater_emissions.rds"))
ctu_ww <- readRDS(file.path(here::here(), "_waste/data/ctu_wastewater_emissions.rds"))
source(file.path(here::here(), "R/global_warming_potential.R"))

testthat::test_that("wastewater years are complete and contiguous", {
  years <- sort(unique(county_ww$emissions_year))

  testthat::expect_equal(min(years), 2005)
  testthat::expect_equal(years, seq(2005, max(years)))

  # CTU and county outputs cover the same years
  testthat::expect_setequal(unique(ctu_ww$emissions_year), years)
})

testthat::test_that("wastewater panel is complete with no gaps or duplicates", {
  # every county x year x source appears exactly once
  panel <- county_ww %>% count(geoid, emissions_year, source)
  testthat::expect_true(all(panel$n == 1))
  testthat::expect_equal(
    nrow(panel),
    n_distinct(county_ww$geoid) * n_distinct(county_ww$emissions_year) * n_distinct(county_ww$source)
  )

  testthat::expect_false(anyNA(county_ww$mt_co2e))
  testthat::expect_false(anyNA(ctu_ww$mt_co2e))
  testthat::expect_true(all(county_ww$mt_co2e > 0))
  testthat::expect_true(all(ctu_ww$mt_co2e >= 0))
})

testthat::test_that("CO2e matches gas mass times GWP", {
  expected <- county_ww %>%
    mutate(gwp = if_else(units_emissions == "Metric tons CH4", gwp$ch4, gwp$n2o))

  testthat::expect_equal(county_ww$mt_co2e, expected$value_emissions * expected$gwp)
})

testthat::test_that("no implausible year-over-year jumps", {
  # emissions are per-capita, so county totals move with population;
  # a jump this large points to a population or input error
  # (e.g. the old 2010 census variable mix-up)
  yoy <- county_ww %>%
    summarize(mt_co2e = sum(mt_co2e), .by = c(geoid, emissions_year)) %>%
    arrange(geoid, emissions_year) %>%
    mutate(pct_change = mt_co2e / lag(mt_co2e) - 1, .by = geoid) %>%
    filter(!is.na(pct_change))

  testthat::expect_true(
    all(abs(yoy$pct_change) < 0.05),
    label = "all county year-over-year changes under 5%"
  )
})

testthat::test_that("Hennepin has the largest wastewater emissions every year", {
  largest <- county_ww %>%
    summarize(mt_co2e = sum(mt_co2e), .by = c(county_name, emissions_year)) %>%
    slice_max(mt_co2e, n = 1, by = emissions_year)

  testthat::expect_true(all(largest$county_name == "Hennepin"))
})

testthat::test_that("CTU totals track 7-county totals", {
  # differences come only from census vs. Met Council population estimates
  seven_county <- county_ww %>%
    filter(state == "MN", !county_name %in% c("Sherburne", "Chisago")) %>%
    summarize(county = sum(mt_co2e), .by = emissions_year)

  ctu_total <- ctu_ww %>%
    summarize(ctu = sum(mt_co2e), .by = emissions_year)

  compare <- inner_join(seven_county, ctu_total, by = "emissions_year")

  testthat::expect_true(all(abs(compare$ctu / compare$county - 1) < 0.03))
})

testthat::test_that("compiled county emissions match the wastewater output", {
  compiled <- readRDS(file.path(here::here(), "_meta/data/cprg_county_emissions.RDS")) %>%
    filter(category == "Wastewater") %>%
    summarize(compiled = sum(value_emissions), .by = emissions_year)

  source_total <- county_ww %>%
    summarize(source = sum(mt_co2e), .by = emissions_year)

  compare <- inner_join(compiled, source_total, by = "emissions_year")

  # every wastewater year makes it into the compiled table, unchanged
  testthat::expect_setequal(compiled$emissions_year, source_total$emissions_year)
  testthat::expect_equal(compare$compiled, compare$source, tolerance = 1e-6)
})
