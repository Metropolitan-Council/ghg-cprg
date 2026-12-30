source("R/_load_pkgs.R")
source("_agriculture/data-raw/_fetch_usda_key.R")

# Census operation counts ("OPERATIONS WITH INVENTORY") alongside head counts
# for our counties. Operation counts are usually published even when head
# counts are suppressed "(D)", so they're used in 02_extend_usda_census_data.R
# to estimate suppressed head counts from each county's own head per operation.

cprg_county <- readRDS("_meta/data/cprg_county.RDS")

### create county names matched to USDA format
counties <- toupper(cprg_county$county_name)
counties <- if_else(counties == "ST. CROIX", "ST CROIX", counties)

census_items <- tibble::tribble(
  ~item, ~livestock_type,
  "CATTLE, (EXCL COWS)", "Calves",
  "CATTLE, ON FEED", "Feedlot Cattle",
  "CATTLE, COWS, BEEF", "Beef Cows",
  "CATTLE, COWS, MILK", "Dairy Cows",
  "GOATS", "Goats",
  "HOGS", "Swine",
  "SHEEP, INCL LAMBS", "Sheep",
  # roosters are left out here: their operations overlap broiler operations
  "CHICKENS, BROILERS", "Broilers",
  "CHICKENS, LAYERS", "Layers",
  "CHICKENS, PULLETS, REPLACEMENT", "Pullets",
  "TURKEYS", "Turkeys"
)

# operation counts sit under the INVENTORY category in Quick Stats (unit is
# OPERATIONS). If they don't come back, try category = "OPERATIONS".
# domain is left open so the inventory size-class breakdowns come back too
# (domain_desc "INVENTORY OF ...", bin in domaincat_desc).
usda_census_ops_raw <- map(c("LIVESTOCK", "POULTRY"), \(group) {
  tidyUSDA::getQuickstat(
    key = usda_key,
    program = "CENSUS",
    sector = "ANIMALS & PRODUCTS",
    group = group,
    category = "INVENTORY",
    domain = NULL,
    geographic_level = "COUNTY",
    county = counties,
    state = c("MINNESOTA", "WISCONSIN"),
    year = as.character(seq(2002, 2022, by = 5))
  )
}) %>%
  bind_rows() %>%
  filter(!(county_name == "WASHINGTON" & state_name == "WISCONSIN")) %>%
  mutate(geography = "county")

usda_census_operations <- usda_census_ops_raw %>%
  filter(domain_desc == "TOTAL",
         county_name %in% counties) %>%
  separate_wider_delim(short_desc,
    delim = " - ",
    names = c("item", "measure"),
    too_many = "merge"
  ) %>%
  filter(measure %in% c("INVENTORY", "OPERATIONS WITH INVENTORY")) %>%
  inner_join(census_items, by = "item") %>%
  mutate(
    measure = if_else(measure == "INVENTORY", "head_count", "operations"),
    year = as.numeric(year),
    state_name = stringr::str_to_title(state_name),
    county_name = if_else(county_name == "ST CROIX", "St. Croix",
      stringr::str_to_title(county_name)
    )
  ) %>%
  # suppressed "(D)" values come back as NA
  group_by(geography, state_name, county_name, year, livestock_type, measure) %>%
  summarize(
    suppressed = any(is.na(Value)),
    value = sum(Value),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = measure,
    values_from = c(value, suppressed),
    names_glue = "{measure}_{.value}"
  ) %>%
  rename(
    head_count = head_count_value,
    operations = operations_value
  )

### inventory size classes: operations (and head, where disclosed) by
### operation-size bin, e.g. "INVENTORY OF TURKEYS: (1 TO 1,999 HEAD)"
usda_census_size_classes <- usda_census_ops_raw %>%
  filter(
    stringr::str_detect(domain_desc, "^INVENTORY OF"),
    county_name %in% counties
  ) %>%
  separate_wider_delim(short_desc,
    delim = " - ",
    names = c("item", "measure"),
    too_many = "merge"
  ) %>%
  filter(measure %in% c("INVENTORY", "OPERATIONS WITH INVENTORY")) %>%
  inner_join(census_items, by = "item") %>%
  mutate(
    measure = if_else(measure == "INVENTORY", "head_count", "operations"),
    year = as.numeric(year),
    state_name = stringr::str_to_title(state_name),
    county_name = if_else(county_name == "ST CROIX", "St. Croix",
      stringr::str_to_title(county_name)
    ),
    size_class = stringr::str_extract(domaincat_desc, "\\(.*\\)"),
    # bin bounds in head; open-ended top bin ("OR MORE") has no upper bound
    size_lower = readr::parse_number(stringr::str_extract(size_class, "^\\([0-9,]+")),
    size_upper = readr::parse_number(stringr::str_extract(size_class, "(?<=TO )[0-9,]+"))
  ) %>%
  group_by(
    state_name, county_name, year, livestock_type, domain_desc,
    size_class, size_lower, size_upper, measure
  ) %>%
  summarize(
    suppressed = any(is.na(Value)),
    value = sum(Value),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = measure,
    values_from = c(value, suppressed),
    names_glue = "{measure}_{.value}"
  ) %>%
  rename(any_of(c(
    head_count = "head_count_value",
    operations = "operations_value"
  ))) %>%
  arrange(county_name, livestock_type, year, size_lower)

# which size-class domains came back for each livestock type (cattle bins may
# be by total cattle rather than by cattle type)
usda_census_size_classes %>%
  distinct(livestock_type, domain_desc, size_class) %>%
  print(n = Inf)

# how many of our counties' suppressed head counts have an operation count?
usda_census_operations %>%
  filter(geography == "county", head_count_suppressed %in% TRUE) %>%
  count(has_operations = !is.na(operations))

usda_census_operations_meta <-
  tibble::tribble(
    ~"Column", ~"Class", ~"Description",
    "geography", class(usda_census_operations$geography), "Geographic level (county)",
    "state_name", class(usda_census_operations$state_name), "State name",
    "county_name", class(usda_census_operations$county_name), "County name",
    "year", class(usda_census_operations$year), "Census year",
    "livestock_type", class(usda_census_operations$livestock_type), "Livestock classification",
    "head_count", class(usda_census_operations$head_count), "Census inventory (head); NA where suppressed",
    "operations", class(usda_census_operations$operations), "Census operations with inventory; NA where suppressed",
    "head_count_suppressed", class(usda_census_operations$head_count_suppressed), "TRUE if head count was suppressed (D)",
    "operations_suppressed", class(usda_census_operations$operations_suppressed), "TRUE if operation count was suppressed (D)"
  )

usda_census_size_classes_meta <-
  tibble::tribble(
    ~"Column", ~"Class", ~"Description",
    "state_name", class(usda_census_size_classes$state_name), "State name",
    "county_name", class(usda_census_size_classes$county_name), "County name",
    "year", class(usda_census_size_classes$year), "Census year",
    "livestock_type", class(usda_census_size_classes$livestock_type), "Livestock classification",
    "domain_desc", class(usda_census_size_classes$domain_desc), "USDA size-class domain (which inventory the bins are based on)",
    "size_class", class(usda_census_size_classes$size_class), "Operation size bin label",
    "size_lower", class(usda_census_size_classes$size_lower), "Bin lower bound (head)",
    "size_upper", class(usda_census_size_classes$size_upper), "Bin upper bound (head); NA for the open-ended top bin",
    "head_count", class(usda_census_size_classes$head_count), "Head in bin; NA where suppressed",
    "operations", class(usda_census_size_classes$operations), "Operations in bin; NA where suppressed",
    "head_count_suppressed", class(usda_census_size_classes$head_count_suppressed), "TRUE if head count was suppressed (D)",
    "operations_suppressed", class(usda_census_size_classes$operations_suppressed), "TRUE if operation count was suppressed (D)"
  )

saveRDS(usda_census_operations, "./_agriculture/data/usda_census_operations.rds")
saveRDS(usda_census_operations_meta, "./_agriculture/data/usda_census_operations_meta.rds")
saveRDS(usda_census_size_classes, "./_agriculture/data/usda_census_size_classes.rds")
saveRDS(usda_census_size_classes_meta, "./_agriculture/data/usda_census_size_classes_meta.rds")
