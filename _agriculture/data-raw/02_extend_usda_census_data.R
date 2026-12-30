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
  filter(data_type != "survey_indexed") %>%
  ungroup()
usda_census_operations <- readRDS("_agriculture/data/usda_census_operations.rds")
usda_census_size_classes <- readRDS("_agriculture/data/usda_census_size_classes.rds")
ctu_ag_proportion <- readRDS("_agriculture/data/ctu_ag_proportion.rds")

census_years <- seq(2002, base_year, by = 5)

### estimate suppressed census head counts from operation counts

# Suppressed "(D)" county values are hidden but operation counts usually
# aren't. Two estimates, in order of preference:
#   1. size classes (cattle, hogs, sheep): operations by size bin x bin size,
#      calibrated to the county's disclosed census years
#   2. head per operation (goats, or when size classes are missing): the
#      county's own disclosed head / operations, following operation counts
# Poultry is skipped: one commercial farm usually dominates, so operation
# counts say little about head. Series never disclosed in a county (e.g.
# Ramsey) get no estimate and stay 0.
estimate_types <- c(
  "Beef Cows", "Dairy Cows", "Calves", "Feedlot Cattle",
  "Swine", "Sheep", "Goats"
)

## 1. size-class estimate

# only use size classes binned on the same animal (e.g. beef cow operations
# binned by beef cow inventory, not total cattle), so bin sizes are in the
# right units. Check against the domain list printed by the operations script.
size_class_domains <- tibble::tribble(
  ~livestock_type, ~domain_pattern,
  "Beef Cows", "BEEF COWS",
  "Dairy Cows", "MILK COWS",
  "Feedlot Cattle", "ON FEED",
  "Swine", "HOGS",
  "Sheep", "SHEEP"
)

size_class_bins <- usda_census_size_classes %>%
  filter(county_name %in% unique(usda_livestock_census$county_name)) %>%
  inner_join(size_class_domains, by = "livestock_type") %>%
  filter(stringr::str_detect(domain_desc, domain_pattern))

# open-ended top bin: county's own average operation size in that bin from
# years it was disclosed; otherwise its lower bound (a floor that the
# calibration below scales up)
top_bin_size <- size_class_bins %>%
  filter(is.na(size_upper), !is.na(head_count), operations > 0) %>%
  group_by(county_name, livestock_type) %>%
  summarize(top_bin_head_per_operation = sum(head_count) / sum(operations), .groups = "drop")

size_class_raw <- size_class_bins %>%
  left_join(top_bin_size, by = c("county_name", "livestock_type")) %>%
  mutate(
    bin_size = if_else(is.na(size_upper),
      coalesce(top_bin_head_per_operation, size_lower),
      (size_lower + size_upper) / 2
    ),
    # disclosed bin head where available, otherwise operations x bin size
    bin_head = coalesce(head_count, operations * bin_size)
  ) %>%
  group_by(year, county_name, livestock_type) %>%
  # NA if any bin's operations are suppressed too
  summarize(size_class_raw = sum(bin_head), .groups = "drop")

# calibrate: in disclosed years, actual head / raw size-class estimate.
# Interpolated between disclosed years and carried to the ends; 1 if the
# county never discloses that type.
size_class_estimates <- size_class_raw %>%
  left_join(
    usda_census_operations %>%
      filter(geography == "county") %>%
      select(year, county_name, livestock_type, head_count, head_count_suppressed),
    by = c("year", "county_name", "livestock_type")
  ) %>%
  mutate(calibration = if_else(
    head_count_suppressed %in% FALSE & size_class_raw > 0,
    head_count / size_class_raw,
    NA_real_
  )) %>%
  group_by(county_name, livestock_type) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(calibration = zoo::na.approx(calibration, x = year, na.rm = FALSE)) %>%
  fill(calibration, .direction = "downup") %>%
  ungroup() %>%
  mutate(
    calibration = replace_na(calibration, 1),
    size_class_estimate = size_class_raw * calibration
  ) %>%
  select(year, county_name, livestock_type, size_class_raw, calibration, size_class_estimate)

## 2. head per operation estimate
county_head_per_operation <- usda_census_operations %>%
  filter(
    geography == "county",
    county_name %in% unique(usda_livestock_census$county_name)
  ) %>%
  mutate(head_per_operation = if_else(
    !head_count_suppressed & operations > 0,
    head_count / operations,
    NA_real_
  )) %>%
  group_by(county_name, livestock_type) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(head_per_operation = zoo::na.approx(head_per_operation, x = year, na.rm = FALSE)) %>%
  fill(head_per_operation, .direction = "downup") %>%
  ungroup()

# feedlot head is subtracted from calves in 01, so do the same for estimates
# (a suppressed feedlot count is 0 here, so calves may run slightly high)
census_feedlot <- usda_livestock_census %>%
  filter(livestock_type == "Feedlot Cattle", year %in% census_years) %>%
  select(year, county_name, feedlot_head = head_count)

suppressed_estimates <- county_head_per_operation %>%
  filter(head_count_suppressed, livestock_type %in% estimate_types) %>%
  left_join(size_class_estimates, by = c("year", "county_name", "livestock_type")) %>%
  left_join(census_feedlot, by = c("year", "county_name")) %>%
  mutate(
    estimate_method = case_when(
      !is.na(size_class_estimate) ~ "size_class",
      !is.na(head_per_operation) & !is.na(operations) ~ "head_per_operation",
      TRUE ~ NA_character_
    ),
    head_estimate = coalesce(size_class_estimate, operations * head_per_operation),
    head_estimate = if_else(livestock_type == "Calves",
      pmax(head_estimate - replace_na(feedlot_head, 0), 0),
      head_estimate
    )
  ) %>%
  select(
    year, county_name, livestock_type, operations, estimate_method,
    size_class_raw, calibration, head_per_operation, head_estimate
  )

# review: every suppressed cell, its operations, and the estimate. NA
# estimates (no operation count or never disclosed in that county) stay at 0.
suppressed_estimates %>%
  arrange(county_name, livestock_type, year) %>%
  print(n = Inf)

# swap estimates into suppressed census years, then re-interpolate the years
# between censuses for the affected series
livestock_infilled <- usda_livestock_census %>%
  left_join(suppressed_estimates %>% select(year, county_name, livestock_type, head_estimate),
    by = c("year", "county_name", "livestock_type")
  ) %>%
  mutate(estimated = data_type == "census_suppressed" & !is.na(head_estimate)) %>%
  group_by(county_name, livestock_type) %>%
  mutate(affected = any(estimated)) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(
    head_count = case_when(
      !affected ~ head_count,
      estimated ~ head_estimate,
      year %in% census_years ~ head_count,
      TRUE ~ NA_real_
    ),
    head_count = zoo::na.approx(head_count, x = year, na.rm = FALSE),
    data_type = if_else(estimated, "census_operations_estimate", data_type)
  ) %>%
  ungroup()

# what changed: census-year values for series that got an estimate
affected_series <- livestock_infilled %>%
  filter(affected) %>%
  distinct(county_name, livestock_type)

waldo::compare(
  usda_livestock_census %>%
    semi_join(affected_series, by = c("county_name", "livestock_type")) %>%
    filter(year %in% census_years) %>%
    arrange(county_name, livestock_type, year) %>%
    select(year, county_name, livestock_type, head_count),
  livestock_infilled %>%
    semi_join(affected_series, by = c("county_name", "livestock_type")) %>%
    filter(year %in% census_years) %>%
    arrange(county_name, livestock_type, year) %>%
    select(year, county_name, livestock_type, head_count),
  max_diffs = Inf
)

livestock_infilled <- livestock_infilled %>%
  select(names(usda_livestock_census))

### extend past the last census with the cattle survey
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
    county_name = unique(livestock_infilled$county_name),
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

county_extended <- livestock_infilled %>%
  filter(year == base_year) %>%
  select(-year, -data_type) %>%
  inner_join(usda_survey_index, by = "county_name", relationship = "many-to-many") %>%
  mutate(
    head_count = head_count * head_count_ratio,
    data_type = "survey_indexed"
  ) %>%
  select(names(livestock_infilled))

livestock_extended <- bind_rows(livestock_infilled, county_extended) %>%
  arrange(county_name, livestock_type, year) %>% 
  ungroup()

# CTU split rebuilt here for all years (estimates change pre-2022 county
# values too). Same rural-designation logic as 01_compile_usda_census_data.R;
# shares past the last NLCD year are carried forward in ctu_ag_proportion.
rural_ag_proportion <- ctu_ag_proportion %>%
  filter(imagine_designation %in% c(
    "Diversified Rural",
    "Agricultural",
    "Rural Residential"
  )) %>%
  group_by(county_name, emissions_year) %>%
  mutate(proportion_ag_land = ctu_ag_area / sum(ctu_ag_area, na.rm = TRUE)) %>%
  ungroup()

ctu_livestock_extended <- left_join(rural_ag_proportion,
  livestock_extended,
  by = c("county_name", "emissions_year" = "year"),
  # each CTU gets every livestock type; each county has many CTUs
  relationship = "many-to-many"
) %>%
  mutate(ctu_head_count = proportion_ag_land * head_count) %>%
  filter(!is.na(ctu_head_count)) %>%
  select(
    ctu_id, ctu_name, ctu_class, county_name, state_name,
    emissions_year, livestock_type, ctu_head_count, data_type
  ) %>%
  arrange(county_name, ctu_name, livestock_type, emissions_year)

# quick reconciliation: county and CTU should match in every year for the
# seven counties (border counties have no CTU rows)
waldo::compare(
  livestock_extended %>%
    filter(county_name %in% unique(ctu_livestock_extended$county_name)) %>%
    summarize(head_count = sum(head_count), .by = year) %>%
    arrange(year) %>%
    pull(head_count),
  ctu_livestock_extended %>%
    summarize(head_count = sum(ctu_head_count), .by = emissions_year) %>%
    arrange(emissions_year) %>%
    pull(head_count),
  tolerance = 1e-6
)

# overwriting the same files so the 03_ emissions scripts pick this up
# without changing their reads. Metadata only needs the data_type description
# updated.
livestock_census_meta <- readRDS("_agriculture/data/usda_census_data_meta.rds") %>%
  mutate(Description = if_else(
    Column == "data_type",
    "Data source: census; census_operations_estimate is a suppressed census value estimated from operation counts; census_suppressed is a suppressed value with no estimate (0); interpolated is linear interpolation between census years; survey_indexed is the last census scaled by the county USDA cattle survey ratio",
    Description
  ))

saveRDS(livestock_extended, "./_agriculture/data/usda_census_data.rds")
saveRDS(livestock_census_meta, "./_agriculture/data/usda_census_data_meta.rds")
saveRDS(ctu_livestock_extended, "./_agriculture/data/ctu_usda_census_data.rds")
