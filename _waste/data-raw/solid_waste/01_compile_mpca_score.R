source("R/_load_pkgs.R")
source("R/download_read_table.R")
cprg_county <- readRDS("_meta/data/cprg_county.RDS")
## MPCA SCORE ----
# SCORE data, 1991-present (w-sw1-39), from
# https://www.pca.state.mn.us/waste/about-score
# Downloaded on first run; set force_download = TRUE to pull a fresh copy
# after MPCA publishes a new year.
score_summary <- download_read_table(
  url = "https://www.pca.state.mn.us/sites/default/files/w-sw1-39.xlsx",
  exdir = "_waste/data-raw/solid_waste/",
  force_download = FALSE,
  sheet = "SCORE Summary", 
  skip = 0
)

score_filtered <- score_summary %>%
  dplyr::select(-Recycling_Rate) %>%
  pivot_longer(cols = Landfill:Recycling, names_to = "Method", values_to = "Tons") %>%
  group_by(Year, Method) %>%
  mutate(state_total = sum(Tons) %>%
    units::as_units("ton") %>%
    units::set_units("metric_ton") %>%
    as.numeric()) %>%
  ungroup() %>%
  filter(
    County %in% cprg_county$county_name,
    Year %in% 2005:2024
  ) %>%
  mutate(
    value_activity = Tons %>%
      units::as_units("ton") %>%
      units::set_units("metric_ton") %>%
      as.numeric(), # convert short tons to metric tons (for consistency with IPCC values)
    units_activity = "metric tons MSW"
  ) %>%
  left_join(cprg_county %>% sf::st_drop_geometry(), by = join_by(County == county_name)) %>%
  mutate(Method = ifelse(Method == "WTE", "Waste to energy", Method)) %>%
  select(
    geoid,
    source = Method,
    emissions_year = Year,
    value_activity,
    units_activity,
    state_total
  )

saveRDS(score_filtered, paste0("_waste/data-raw/solid_waste/mpca_score_activity.rds"))
