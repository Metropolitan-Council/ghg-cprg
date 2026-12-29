# Cornerstone Sustainability Data Initiative eGRID Data
source("R/_load_pkgs.R")
source("R/download_read_table.R")
# https://cornerstonedata.org/data/egrid

cornerstone_egrid <- download_read_table(
    "https://zenodo.org/records/18968658/files/egrid2024_data_metric.xlsx?download=1",
    exdir = here::here("_energy/data-raw"),
    sheet = "SRL24",
    skip = 1
) %>%
    filter(SUBRGN == "MROW")


cornerstone_labels <- download_read_table(
    "https://zenodo.org/records/18968658/files/egrid2024_data_metric.xlsx?download=1",
    exdir = here::here("_energy/data-raw"),
    sheet = "SRL24",
    skip = 0
) %>%
    slice(1) %>%
    transmute(across(everything(), as.character)) %>%
    pivot_longer(
        cols = everything(),
        names_to = "label",
        values_to = "variable"
    ) %>%
    mutate(
        short_label = stringr::str_extract(label, "coal|oil|gas|nuclear|hydro|biomass|wind|solar|geothermal|other unknown/purchased fuel|other fossil") %>%
            stringr::str_to_title(),
        unit_label = stringr::str_extract(label, "\\((.*?)\\)") %>%
            stringr::str_remove_all("\\(|\\)"),
        gas_label = stringr::str_extract(label, "CO2 equivalent|NOx|SO2|CO2|CH4|N2O|Hg"),
        per_unit = stringr::str_extract(label, "/MWh|/kWh|/GJ") %>%
            stringr::str_remove_all("/")
    )

# cornerstone resource mix
resource_mix_cols <- cornerstone_labels %>%
    filter(variable %in% c("SRCLPR", "SROLPR", "SRGSPR", "SRNCPR", "SRHYPR", "SRBMPR", "SRWIPR", "SRSOPR", "SRGTPR", "SROFPR", "SROPPR"))


cornerstone_grid_mix <- cornerstone_egrid %>%
    select(all_of(resource_mix_cols$variable)) %>%
    pivot_longer(
        cols = everything(),
        names_to = "variable",
        values_to = "percentage"
    ) %>%
    left_join(
        resource_mix_cols,
        by = "variable"
    ) %>%
    transmute(
        eGrid_Subregion = "MROW (MRO West)",
        Year = 2024,
        Source = "Cornerstone Sustainability Data Initiative eGRID 2024",
        energy_source = short_label,
        percentage = percentage
    )

# cornerstone rates
rate_cols <- cornerstone_labels %>%
    filter(variable %in% c("SRNOXRTA", "SRNOXRTO", "SRSO2RTA", "SRCO2RTA", "SRCH4RTA", "SRN2ORTA", "SRC2ERTA", "SRHGRTA"))

cornerstone_rates <- cornerstone_egrid %>%
    select(all_of(rate_cols$variable)) %>%
    mutate(across(everything(), as.numeric)) %>%
    pivot_longer(
        cols = everything(),
        names_to = "variable",
        values_to = "rate"
    ) %>%
    left_join(
        rate_cols,
        by = "variable"
    ) %>%
    transmute(
        eGrid_Subregion = "MROW (MRO West)",
        Year = 2024,
        Source = "Cornerstone Sustainability Data Initiative eGRID 2024",
        rate_type = unit_label,
        gas_label = gas_label,
        per_unit = per_unit,
        rate = rate
    ) %>%
    mutate(lb_per_unit = units::as_units(rate, "kg") %>%
        units::set_units("lb") %>%
        as.numeric())

cornerstone_rates

saveRDS(cornerstone_grid_mix, "_energy/data/cornerstone_grid_mix.rds")
saveRDS(cornerstone_rates, "_energy/data/cornerstone_rates.rds")
