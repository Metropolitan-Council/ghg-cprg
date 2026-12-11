# plot_generation_mix.R
# Share of in-boundary electricity generation by fuel, 2005-2025, for:
#   - Minnesota
#   - the Minneapolis-St. Paul-Bloomington MSA (15 counties, 2023 OMB delineation)
#   - the 7-county Twin Cities region
#
# This is generation from plants located inside each boundary (EIA-923 net
# generation, located with EIA-860), not the electricity consumed there.
#
# Inputs:  _energy/data-raw/eia_923/eia923_generation_fuel.rds
#          _energy/data-raw/eia_860/eia860_plants.rds
# Outputs: generation_mix (table) and p_generation_mix (ggplot object)

source("R/_load_pkgs.R")
library(ggplot2)

eia923 <- readRDS(file.path(here::here(), "_energy/data-raw/eia_923/eia923_generation_fuel.rds"))
eia860_plants <- readRDS(file.path(here::here(), "_energy/data-raw/eia_860/eia860_plants.rds"))

# ── Geographies ──────────────────────────────────────────────────────────────

seven_county <- c("Anoka", "Carver", "Dakota", "Hennepin", "Ramsey", "Scott", "Washington")

msa_15 <- tribble(
  ~state, ~county,
  "MN", "Anoka", "MN", "Carver", "MN", "Chisago", "MN", "Dakota",
  "MN", "Hennepin", "MN", "Isanti", "MN", "Le Sueur", "MN", "Mille Lacs",
  "MN", "Ramsey", "MN", "Scott", "MN", "Sherburne", "MN", "Washington",
  "MN", "Wright", "WI", "Pierce", "WI", "St Croix"
)

# Plant locations don't move; use each plant's most recent EIA-860 record
plant_county <- eia860_plants %>%
  filter(!is.na(county)) %>%
  arrange(desc(report_year)) %>%
  distinct(plant_code, .keep_all = TRUE) %>%
  select(plant_code, state, county)

# ── Fuel groups ──────────────────────────────────────────────────────────────

fuel_levels <- c("Coal", "Gas", "Nuclear", "Hydro", "Wind", "Solar", "Other")

generation <- eia923 %>%
  left_join(plant_county, by = c("plant_id" = "plant_code", "state")) %>%
  mutate(
    fuel_group = case_when(
      fuel_code %in% c("BIT", "SUB", "LIG", "RC", "WC", "ANT", "SC") ~ "Coal",
      fuel_code == "NG" ~ "Gas",
      fuel_code == "NUC" ~ "Nuclear",
      fuel_code == "WAT" ~ "Hydro",
      fuel_code == "WND" ~ "Wind",
      fuel_code == "SUN" ~ "Solar",
      TRUE ~ "Other" # oil, biomass, waste, landfill gas, other gases, storage
    )
  )

stopifnot(
  "Plants without a county from EIA-860" =
    !any(is.na(generation$county[generation$state == "MN"])),
  "County join duplicated generation rows" = nrow(generation) == nrow(eia923)
)

by_geography <- bind_rows(
  generation %>% filter(state == "MN") %>% mutate(geography = "Minnesota"),
  generation %>% semi_join(msa_15, by = c("state", "county")) %>%
    mutate(geography = "15-county MSA"),
  generation %>% filter(state == "MN", county %in% seven_county) %>%
    mutate(geography = "7-county region")
)

# Station use can make a group's net generation negative (e.g. oil backup,
# storage); a negative group is set to zero so shares stay in 0-100%.
generation_mix <- by_geography %>%
  group_by(geography, emissions_year, fuel_group) %>%
  summarise(net_gen_mwh = sum(net_gen_mwh, na.rm = TRUE), .groups = "drop") %>%
  complete(geography, emissions_year, fuel_group = fuel_levels, fill = list(net_gen_mwh = 0)) %>%
  mutate(net_gen_mwh = pmax(net_gen_mwh, 0)) %>%
  group_by(geography, emissions_year) %>%
  mutate(share = net_gen_mwh / sum(net_gen_mwh)) %>%
  ungroup() %>%
  mutate(
    geography = factor(geography, levels = c("Minnesota", "15-county MSA", "7-county region")),
    fuel_group = factor(fuel_group, levels = fuel_levels)
  )

# ── Plot ─────────────────────────────────────────────────────────────────────

# Fixed categorical slots, checked for colorblind separation in this stack order
fuel_colors <- c(
  Coal = "#6a4ce2", Gas = "#f47230", Nuclear = "#00b894", Hydro = "#257de0",
  Wind = "#ee7fac", Solar = "#f2a600", Other = "#008a17"
)

total_twh <- generation_mix %>%
  group_by(geography, emissions_year) %>%
  summarise(twh_2025 = sum(net_gen_mwh) / 1e6 ) %>%
  filter(emissions_year == 2025) %>% 
  mutate(label = sprintf("%s\n(%.f TWh in 2025)", geography, twh_2025))

p_generation_mix <- generation_mix %>%
  left_join(select(total_twh, geography, label), by = "geography") %>%
  mutate(label = factor(label, levels = total_twh$label)) %>%
  ggplot(aes(x = emissions_year, y = share, fill = fuel_group)) +
  geom_col(width = 0.9, color = "white", linewidth = 0.25) +
  facet_wrap(~label, nrow = 1) +
  scale_fill_manual(values = fuel_colors, breaks = fuel_levels, name = NULL) +
  guides(fill = guide_legend(nrow = 1)) +
  scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_x_continuous(breaks = seq(2005, 2025, 5)) +
  labs(
    title = "In-boundary electricity generation by fuel",
    subtitle = "Share of net generation from plants located in each area",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    strip.text = element_text(face = "bold", hjust = 0),
    legend.position = "top",
    legend.justification = "left",
    plot.title.position = "plot",
    plot.caption = element_text(color = "grey40", hjust = 0)
  )

p_generation_mix
