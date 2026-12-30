# This script sources intercensal population data for ctus within the 7-county region.
# Data from 2000-2010 comes from census estimates
# Data from 2011-2020 comes from Met Council intercensal estimates based on housing data
# Data from 2021 on comes from Met Council annual estimates (met_council_population.csv)

source("R/_load_pkgs.R")
# library(tidycensus)

## 2011-2020 ----
ctu_estimates_2011 <- readxl::read_xlsx("_meta/data-raw/population/IntercensalEstimates.xlsx") %>%
  filter(EST_YEAR <= 2020) %>%
  rowwise() %>%
  mutate(
    geoid = paste0("27", COUNTY_CODE),
    population_data_source = "Met Council Intercensal Estimates 2024",
    gnis = stringr::str_sub(COCTU_ID, -8, -1)
  ) %>%
  separate_wider_delim(
    GEONAME,
    delim = ",", names = c("ctu_name", "county_name", "state")
  ) %>%
  select(
    geoid,
    ctuid = CTU_CODE,
    ctu_name,
    coctu_id_fips = COCTU_CODE,
    coctu_id_gnis = COCTU_ID,
    gnis,
    inventory_year = EST_YEAR,
    ctu_population = POPTOTAL_EST,
    population_data_source
  )


## 2000-2009 ------
# Using Intercensal year estimates from US Census

# directly download intercensal data years from census.gov
# if they don't already exist
if (!file.exists("_meta/data-raw/population/sub-est00int.csv")) {
  # download directly from census.gov
  download.file("https://www2.census.gov/programs-surveys/popest/datasets/2000-2010/intercensal/cities/sub-est00int.csv",
    destfile = "_meta/data-raw/population/sub-est00int.csv",
    mode = "wb"
  )
}

ctu_estimates_2000 <- read.csv("_meta/data-raw/population/sub-est00int.csv") %>%
  filter(STATE == 27) %>%
  mutate(
    ctuid = str_pad(COUSUB, 5, pad = "0"),
    geoid = paste0(STATE, str_pad(COUNTY, 3, pad = "0"))
  ) %>%
  filter(
    # ctuid %in% ctu_estimates_2011$ctuid,
    geoid %in% ctu_estimates_2011$geoid,
    SUMLEV == 61 # thank you Matt for knowing things!
  ) %>%
  select(
    geoid,
    ctuid,
    ctu_name = NAME,
    POPESTIMATE2000:CENSUS2010POP
  ) %>%
  pivot_longer(
    cols = !c(ctuid, geoid, ctu_name),
    names_to = "inventory_year",
    names_prefix = "POPESTIMATE",
    values_to = "ctu_population"
  ) %>%
  mutate(
    inventory_year = if_else(
      inventory_year == "CENSUS2010POP", "2010", inventory_year
    ),
    inventory_year = as.numeric(inventory_year),
    population_data_source = "Census Bureau Intercensal Estimates"
  )

hassan_population <- ctu_estimates_2000 %>%
  filter(ctu_name == "Hassan township") %>%
  select(inventory_year, hassan_pop = ctu_population)

# update Rogers city population by adding Hassan township population for each year
ctu_estimates_2000 <- ctu_estimates_2000 %>%
  left_join(hassan_population, by = "inventory_year") %>%
  mutate(
    ctu_population = case_when(
      ctu_name == "Rogers city" & !is.na(hassan_pop) ~ ctu_population + hassan_pop,
      TRUE ~ ctu_population
    )
  ) %>%
  select(-hassan_pop) %>%
  filter(ctu_name != "Hassan township")


## 2021 onward ----
# from Met Council annual estimates; names already lack the city/township
# suffix, so class and name are cleaned here
# downloaded here: https://stats.metc.state.mn.us/data_download/DD_start.aspx

ctu_estimates_2021 <- read_csv(
  "_meta/data-raw/population/met_council_population.csv",
  col_types = cols(.default = "c")
) %>%
  filter(
    POP_RECORD_TYPE_DESC == "Estimates",
    as.numeric(YEAR) >= 2021
  ) %>%
  mutate(
    geoid = paste0("27", CO_CODE),
    ctu_class = case_when(
      str_detect(CTU_NAME, "\\(Unorganized\\)") ~ "UNORGANIZED TERRITORY",
      str_detect(CTU_NAME, "\\sTownship") ~ "TOWNSHIP",
      .default = "CITY"
    ),
    ctu_name = CTU_NAME %>%
      str_remove("\\s\\((historical|Historical|historic|Unorganized|[^)]+Co\\. [Pp]art)\\)") %>%
      str_remove("\\sTownship"),
    population_data_source = "Met Council Annual Estimates"
  ) %>%
  select(
    geoid,
    ctuid = CTU_CODE,
    coctu_id_fips = CTU_CODE,
    coctu_id_gnis = COCTU_ID,
    gnis = CTU_ID,
    ctu_name,
    ctu_class,
    inventory_year = YEAR,
    ctu_population = POPULATION,
    population_data_source
  ) %>%
  mutate(
    coctu_id_fips = paste0(str_sub(geoid, 3, 5), ctuid),
    inventory_year = as.numeric(inventory_year),
    ctu_population = as.numeric(ctu_population)
  )


# create index -----

ctu_index <- ctu_estimates_2011 %>%
  select(geoid, ctuid, coctu_id_fips, gnis, coctu_id_gnis) %>%
  unique()

# join ----

ctu_pop_estimates <- ctu_estimates_2000 %>%
  left_join(ctu_index, by = c("geoid", "ctuid")) %>%
  select(
    geoid,
    ctuid,
    ctu_name,
    coctu_id_fips,
    coctu_id_gnis,
    gnis,
    inventory_year,
    ctu_population,
    population_data_source
  ) %>%
  bind_rows(
    ctu_estimates_2011,
    ctu_estimates_2021
  ) %>%
  mutate(
    ctu_class = coalesce(ctu_class, case_when(
      str_detect(ctu_name, "\\scity") ~ "CITY",
      str_detect(ctu_name, "\\stownship") ~ "TOWNSHIP",
      str_detect(ctu_name, "\\sUT") ~ "UNORGANIZED TERRITORY",
      .default = "NONE"
    )),
    ctu_name = str_remove(ctu_name, "\\scity"),
    ctu_name = str_remove(ctu_name, "\\stownship"),
    ctu_name = str_remove(ctu_name, "\\sUT"),
    ctu_name = str_replace(ctu_name, "St. ", "Saint ")
  ) %>%
  # Townships later incorporated as cities: treat as the current city in all
  # years so they join to emissions inputs and stay one continuous CTU
  left_join(
    tribble(
      ~ctu_name,      ~geoid,  ~ctuid_city, ~coctu_id_fips_city, ~gnis_city, ~coctu_id_gnis_city,
      "Empire",       "27037", "19358",     "03719358",          "02831011", "03702831011",
      "Credit River", "27139", "13708",     "13913708",          "02830139", "13902830139"
    ),
    by = c("ctu_name", "geoid")
  ) %>%
  mutate(
    ctu_class     = if_else(!is.na(gnis_city), "CITY", ctu_class),
    ctuid         = coalesce(ctuid_city, ctuid),
    coctu_id_fips = coalesce(coctu_id_fips_city, coctu_id_fips),
    gnis          = coalesce(gnis_city, gnis),
    coctu_id_gnis = coalesce(coctu_id_gnis_city, coctu_id_gnis)
  ) %>%
  select(-ctuid_city, -coctu_id_fips_city, -gnis_city, -coctu_id_gnis_city) %>%
  group_by(
    geoid, inventory_year
  ) %>%
  mutate(
    county_population = sum(ctu_population)
  ) %>%
  ungroup() %>%
  mutate(
    ctu_proportion_of_county_pop = ctu_population / county_population
  ) %>%
  select(
    geoid,
    ctuid,
    gnis,
    coctu_id_fips,
    coctu_id_gnis,
    ctu_name,
    ctu_class,
    inventory_year,
    population_data_source,
    ctu_population,
    county_population,
    ctu_proportion_of_county_pop
  ) # added this for ordering columns


stopifnot(
  "Missing CTU identifiers" = !any(is.na(c(
    ctu_pop_estimates$geoid,
    ctu_pop_estimates$ctuid,
    ctu_pop_estimates$gnis,
    ctu_pop_estimates$coctu_id_fips,
    ctu_pop_estimates$coctu_id_gnis
  ))),
  "Unclassified CTUs" = !any(ctu_pop_estimates$ctu_class == "NONE"),
  "Duplicate CTU-years" = !any(duplicated(
    ctu_pop_estimates[c("coctu_id_gnis", "inventory_year")]
  )),
  "CTU class changes across years" = ctu_pop_estimates %>%
    distinct(coctu_id_gnis, ctu_class) %>%
    count(coctu_id_gnis) %>%
    filter(n > 1) %>%
    nrow() == 0
)

# CTU pieces in the annual estimates should carry the same name/class as in
# earlier years (new pieces, e.g. township-to-city conversions, are listed)
ctu_pop_estimates %>%
  filter(inventory_year >= 2021) %>%
  distinct(coctu_id_gnis, ctu_name, ctu_class) %>%
  anti_join(
    ctu_pop_estimates %>%
      filter(inventory_year < 2021) %>%
      distinct(coctu_id_gnis, ctu_name, ctu_class),
    by = c("coctu_id_gnis", "ctu_name", "ctu_class")
  ) %>%
  print()
## test ----
# pop_summary <- ctu_pop_estimates %>%
#   group_by(inventory_year, geoid) %>%
#   summarize(pop_totals = sum(ctu_population))
#
# ggplot(pop_summary, aes(x = inventory_year, y = pop_totals, color = geoid)) +
#   geom_line()
#
# ctu_pop_estimates %>%
#   group_by(geoid, inventory_year) %>%
#   summarize(total_proportion = sum(ctu_proportion_of_county_pop)) %>%
#   filter(total_proportion != 1)

## save ----
ctu_pop_meta <- tribble(
  ~Column, ~Class, ~Description,
  "geoid", class(ctu_pop_estimates$geoid), "County GEOID. 5 digit.",
  "ctuid", class(ctu_pop_estimates$ctuid), "CTU FIPS tag. 5 digit.",
  "gnis", class(ctu_pop_estimates$gnis), "Geographic names information system (GNIS) identifier. 8 digit.",
  "coctu_id_fips", class(ctu_pop_estimates$coctu_id_fips), "County-CTU FIPS identifier. 8 digit.",
  "coctu_id_gnis", class(ctu_pop_estimates$coctu_id_gnis), "County-CTU GNIS identifier. 11 digit.",
  "ctu_name", class(ctu_pop_estimates$ctu_name), "CTU name",
  "ctu_class", class(ctu_pop_estimates$ctu_class), "CTU class (either CITY,
  TOWNSHIP, or UNORGANIZED TERRITORY",
  "inventory_year", class(ctu_pop_estimates$inventory_year), "Inventory year",
  "population_data_source", class(ctu_pop_estimates$population_data_source),
  "Source of CTU-level population data",
  "ctu_population", class(ctu_pop_estimates$ctu_population),
  "Population of CTU in given year",
  "county_population", class(ctu_pop_estimates$county_population),
  "Population of county in given year",
  "ctu_proportion_of_county_pop", class(ctu_pop_estimates$ctu_proportion_of_county_pop),
  "Percentage of county population atttributed to this CTU in the given year"
)

saveRDS(ctu_pop_estimates, file.path(here::here(), "_meta/data/ctu_population.RDS"))
saveRDS(ctu_pop_meta, file.path(here::here(), "_meta/data/ctu_population_meta.RDS"))
