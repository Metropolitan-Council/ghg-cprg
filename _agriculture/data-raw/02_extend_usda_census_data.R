source("R/_load_pkgs.R")

# census data is only released every five years. For interim years, extending
# more accurate and complete census data forward indexed on more frequent
# but incomplete survey data.

# base year is the last census; extension years are what the survey
# covers past it. Update both when the 2027 census lands (and at that point,
# swap these indexed years for interpolation between 2022 and 2027).
base_year <- 2022
extend_years <- 2023:2025

# the data_type filter makes this script safe to rerun. Without it,
# a second run would read the already-extended files back in.
usda_livestock_census <- readRDS("_agriculture/data/usda_census_data.rds") %>%
  filter(data_type %in% c("census", "interpolated"))
ctu_livestock_census <- readRDS("_agriculture/data/ctu_usda_census_data.rds") %>%
  filter(data_type %in% c("census", "interpolated"))
usda_livestock_survey <- readRDS("_agriculture/data/usda_cattle_survey.rds") %>%
  ungroup() %>%
  # Fill Anoka survey gaps in calves (by
  # linear interpolation between reported years; leading/trailing gaps stay NA
  complete(nesting(county_name, livestock_type), year = full_seq(year, 1)) %>%
  group_by(county_name, livestock_type) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(head_count = zoo::na.approx(head_count, na.rm = FALSE)) %>%
  ungroup()

# index on cattle head_count per county 
usda_survey_index <- usda_livestock_survey %>%
  mutate(head_count = if_else(is.na(head_count), 0, head_count),
         county_name = if_else(county_name == "ST CROIX", "St. Croix",
    stringr::str_to_title(county_name)
  )) %>%
  filter(year %in% c(base_year, extend_years)) %>%
  group_by(year, county_name) %>%
  summarize(head_count = sum(head_count), .groups = "drop") %>%
  # complete() over every census county so counties with no survey
  # record at all (e.g. Ramsey, or suppressed years) show up as explicit NA
  # instead of silently dropping out of the extension.
  complete(
    county_name = unique(usda_livestock_census$county_name),
    year = c(base_year, extend_years)
  ) %>%
  pivot_wider(
    names_from = year,
    values_from = head_count,
    names_prefix = "head_count_"
  ) %>%
  # 202x_ratio = 202x_head_count / 2022_head_count
  mutate(across(
    all_of(paste0("head_count_", extend_years)),
    ~ .x / .data[[paste0("head_count_", base_year)]],
    .names = "{stringr::str_replace(.col, 'head_count', 'ratio')}"
  )) %>%
  select(county_name, starts_with("ratio_")) %>%
  pivot_longer(
    starts_with("ratio_"),
    names_to = "year",
    names_prefix = "ratio_",
    names_transform = list(year = as.numeric),
    values_to = "head_count_ratio"
  )

# fallback for county-years with no usable ratio (missing either year,
# or a zero base). Regional ratio = summed cattle across counties reporting
# BOTH years, so the fallback isn't skewed by counties dropping in and out.
regional_index <- usda_livestock_survey %>%
  filter(year %in% c(base_year, extend_years)) %>%
  group_by(year, county_name) %>%
  summarize(head_count = sum(head_count), .groups = "drop") %>%
  pivot_wider(
    names_from = year,
    values_from = head_count,
    names_prefix = "head_count_"
  ) %>%
  pivot_longer(
    all_of(paste0("head_count_", extend_years)),
    names_to = "year",
    names_prefix = "head_count_",
    names_transform = list(year = as.numeric),
    values_to = "head_count"
  ) %>%
  drop_na(head_count, all_of(paste0("head_count_", base_year))) %>%
  group_by(year) %>%
  summarize(
    regional_ratio = sum(head_count) / sum(.data[[paste0("head_count_", base_year)]]),
    .groups = "drop"
  )

usda_survey_index <- usda_survey_index %>%
  left_join(regional_index, by = "year") %>%
  mutate(
    ratio_source = if_else(is.finite(head_count_ratio), "county", "regional"),
    head_count_ratio = if_else(is.finite(head_count_ratio), head_count_ratio, regional_ratio)
  ) %>%
  select(-regional_ratio)

# worth eyeballing before trusting. Look for regional fallbacks you
# didn't expect and any ratio far from 1 (a jump usually means suppression
# or a reporting change, not a real herd change).
usda_survey_index %>%
  arrange(county_name, year) %>%
  print(n = Inf)

### apply to ALL livestock types (survey is cattle only, so hogs, sheep,
### goats and poultry ride the cattle trend; flagged via data_type)

county_extended <- usda_livestock_census %>%
  filter(year == base_year) %>%
  select(-year, -data_type) %>%
  inner_join(usda_survey_index, by = "county_name", relationship = "many-to-many") %>%
  mutate(
    head_count = head_count * head_count_ratio,
    data_type = "survey_indexed"
  ) %>%
  select(names(usda_livestock_census))

livestock_extended <- bind_rows(usda_livestock_census, county_extended) %>%
  arrange(county_name, livestock_type, year) %>% 
  ungroup()

# CTU shares are held at the base year (NLCD stops at 2022 anyway), so
# each CTU simply scales with its county ratio and CTU sums still equal county.
ctu_extended <- ctu_livestock_census %>%
  filter(emissions_year == base_year) %>%
  select(-emissions_year, -data_type) %>%
  inner_join(usda_survey_index %>% rename(emissions_year = year),
    by = "county_name", relationship = "many-to-many"
  ) %>%
  mutate(
    ctu_head_count = ctu_head_count * head_count_ratio,
    data_type = "survey_indexed"
  ) %>%
  select(names(ctu_livestock_census))

ctu_livestock_extended <- bind_rows(ctu_livestock_census, ctu_extended) %>%
  arrange(county_name, ctu_name, livestock_type, emissions_year) %>% 
  ungroup()

# quick reconciliation: county and CTU should match in extension years for the
# seven counties (border counties have no CTU rows)
waldo::compare(
  livestock_extended %>%
    filter(year %in% extend_years, county_name %in% unique(ctu_livestock_extended$county_name)) %>%
    summarize(head_count = sum(head_count), .by = year) %>%
    arrange(year) %>%
    pull(head_count),
  ctu_livestock_extended %>%
    filter(emissions_year %in% extend_years) %>%
    summarize(head_count = sum(ctu_head_count), .by = emissions_year) %>%
    arrange(emissions_year) %>%
    pull(head_count)
)

# overwriting the same files so the 03_ emissions scripts pick this up
# without changing their reads. Metadata only needs the data_type description
# updated.
livestock_census_meta <- readRDS("_agriculture/data/usda_census_data_meta.rds") %>%
  mutate(Description = if_else(
    Column == "data_type",
    "Data source: census; interpolated is linear interpolation between census years; survey_indexed is the last census scaled by the county USDA cattle survey ratio",
    Description
  ))

saveRDS(livestock_extended, "./_agriculture/data/usda_census_data.rds")
saveRDS(livestock_census_meta, "./_agriculture/data/usda_census_data_meta.rds")
saveRDS(ctu_livestock_extended, "./_agriculture/data/ctu_usda_census_data.rds")
