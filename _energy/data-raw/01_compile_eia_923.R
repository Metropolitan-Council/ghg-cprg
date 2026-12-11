# 01_compile_eia_923.R
# Download EIA-923 (EIA-906/920 before 2008) and compile annual plant-level
# fuel consumption and net generation for Minnesota and Wisconsin.
#
# Used for:
#   - power plant natural gas use (replacement for GHGRP subpart D/C)
#   - in-boundary generation profile by fuel (join to EIA-860 for county)
#
# Source: https://www.eia.gov/electricity/data/eia923/
#   - most recent year: .../eia923/xls/f923_YYYY.zip
#   - earlier years:    .../eia923/archive/xls/f923_YYYY.zip
#   - 2005-2007:        .../eia923/archive/xls/f906920_YYYY.zip
#   The current path is tried first, then the archive, so this keeps working
#   after a year moves to the archive.
#
# Output (in _energy/data-raw/eia_923/):
#   - eia923_generation_fuel.rds  one row per plant x prime mover x fuel x year
#     (annual totals from "Page 1 Generation and Fuel Data")
#
# Notes:
#   - Only the annual total columns are kept, not the monthly ones.
#   - "State-Fuel Level Increment" rows (plant 99999) are EIA's state-level
#     adjustments for non-sampled plants. They are dropped since they have no
#     location.
#   - Natural gas quantities are in Mcf; MMBtu columns are on a common basis
#     across fuels.

source("R/_load_pkgs.R")

eia923_dir <- file.path(here::here(), "_energy/data-raw/eia_923")
dir.create(eia923_dir, showWarnings = FALSE, recursive = TRUE)

year_range <- 2005:2025
states_keep <- c("MN", "WI")

# ── Download ─────────────────────────────────────────────────────────────────

zip_is_valid <- function(path) {
  file.exists(path) &&
    !inherits(try(utils::unzip(path, list = TRUE), silent = TRUE), "try-error")
}

download_eia923 <- function(yr) {
  prefix <- if (yr <= 2007) "f906920_" else "f923_"
  zip_name <- paste0(prefix, yr, ".zip")
  dest <- file.path(eia923_dir, zip_name)

  # an existing but corrupt file (e.g. an HTML error page) is re-downloaded
  if (file.exists(dest) && !zip_is_valid(dest)) {
    message("  ", zip_name, " is not a valid zip; re-downloading")
    file.remove(dest)
  }
  if (file.exists(dest)) {
    return(dest)
  }

  base <- "https://www.eia.gov/electricity/data/eia923/"
  urls <- paste0(base, c("xls/", "archive/xls/"), zip_name)

  for (u in urls) {
    ok <- tryCatch(
      {
        download.file(u, dest, mode = "wb", quiet = TRUE)
        zip_is_valid(dest)
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
    if (ok) {
      message("  downloaded ", yr, " from ", u)
      return(dest)
    }
    if (file.exists(dest)) file.remove(dest)
  }

  warning("Could not download EIA-923 for ", yr)
  NA_character_
}

message("Downloading EIA-923 ...")
zip_paths <- set_names(map_chr(year_range, download_eia923), year_range)
zip_paths <- zip_paths[!is.na(zip_paths)]

# ── Reader ───────────────────────────────────────────────────────────────────

# Column-name variants (after janitor::clean_names) -> standard name
col_map <- list(
  plant_id = c("plant_id"),
  plant_name = c("plant_name"),
  operator_name = c("operator_name"),
  operator_id = c("operator_id"),
  state = c("state", "plant_state"),
  chp = c("combined_heat_and_power_plant", "combined_heat_power_plant"),
  nuclear_unit_id = c("nuclear_unit_id", "nuclear_unit_i_d"),
  sector_name = c("sector_name"),
  naics_code = c("naics_code"),
  prime_mover = c("reported_prime_mover"),
  fuel_code = c("reported_fuel_type_code"),
  fuel_group_code = c("mer_fuel_type_code", "aer_fuel_type_code"),
  physical_unit = c("physical_unit_label"),
  total_fuel_qty = c("total_fuel_consumption_quantity"),
  elec_fuel_qty = c("electric_fuel_consumption_quantity"),
  total_fuel_mmbtu = c("total_fuel_consumption_mm_btu", "total_fuel_consumption_mmbtus"),
  elec_fuel_mmbtu = c("elec_fuel_consumption_mm_btu", "elec_fuel_consumption_mmbtus"),
  net_gen_mwh = c("net_generation_megawatthours")
)

read_year <- function(yr, zip_path) {
  exdir <- file.path(tempdir(), paste0("eia923_", yr))
  utils::unzip(zip_path, exdir = exdir)
  on.exit(unlink(exdir, recursive = TRUE))

  files <- list.files(exdir, recursive = TRUE, full.names = TRUE)
  gen_file <- files[grepl("2_3_4_5|906920|eia923december", basename(files), ignore.case = TRUE) &
    grepl("\\.xlsx?$", files, ignore.case = TRUE)][1]
  if (is.na(gen_file)) stop("Generation and fuel file not found")

  sheets <- excel_sheets(gen_file)
  sheet <- sheets[grepl("page 1 gen", sheets, ignore.case = TRUE)][1]
  if (is.na(sheet)) sheet <- sheets[1]

  # header row is the one naming the plant id column (row 6-8 depending on year)
  peek <- read_excel(gen_file, sheet = sheet, n_max = 10, col_names = FALSE, .name_repair = "minimal")
  hdr_row <- which(apply(peek, 1, function(r) {
    any(grepl("^plant id$", trimws(r), ignore.case = TRUE))
  }))[1]
  if (is.na(hdr_row)) stop("No header row found")

  raw <- read_excel(gen_file,
    sheet = sheet, skip = hdr_row - 1, guess_max = 10000,
    .name_repair = "unique_quiet"
  ) %>%
    janitor::clean_names()

  missing <- setdiff(
    c("plant_id", "state", "fuel_code", "total_fuel_qty", "total_fuel_mmbtu", "net_gen_mwh"),
    names(col_map)[map_lgl(col_map, ~ any(.x %in% names(raw)))]
  )
  if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "))

  out <- map_dfc(col_map, function(v) {
    hit <- intersect(v, names(raw))
    if (length(hit)) raw[[hit[1]]] else rep(NA, nrow(raw))
  })

  out %>%
    mutate(
      emissions_year = as.integer(yr),
      plant_id = suppressWarnings(as.integer(plant_id)),
      across(plant_name:physical_unit, as.character),
      state = toupper(trimws(state)),
      across(c(total_fuel_qty:net_gen_mwh), ~ suppressWarnings(as.numeric(.x)))
    ) %>%
    filter(state %in% states_keep, !is.na(plant_id), plant_id != 99999)
}

# ── Compile ──────────────────────────────────────────────────────────────────

message("Reading EIA-923 ...")
results <- imap(zip_paths, function(zp, yr) {
  out <- tryCatch(read_year(yr, zp), error = function(e) e)
  if (inherits(out, "error")) {
    message("  ", yr, ": FAILED - ", conditionMessage(out))
    return(NULL)
  }
  message(sprintf("  %s: %d rows, %d plants", yr, nrow(out), n_distinct(out$plant_id)))
  out
})

failed_years <- names(results)[map_lgl(results, is.null)]
results <- compact(results)
if (!length(results)) stop("No EIA-923 years could be read")

# Nuclear units report on separate rows; sum to plant x prime mover x fuel
eia923_generation_fuel <- bind_rows(results) %>%
  group_by(
    emissions_year, plant_id, plant_name, operator_name, operator_id, state,
    chp, sector_name, naics_code, prime_mover, fuel_code, fuel_group_code,
    physical_unit
  ) %>%
  summarise(across(total_fuel_qty:net_gen_mwh, ~ sum(.x, na.rm = TRUE)), .groups = "drop")

# ── Checks ───────────────────────────────────────────────────────────────────

summary_by_year <- eia923_generation_fuel %>%
  filter(state == "MN") %>%
  group_by(emissions_year) %>%
  summarise(
    n_plants = n_distinct(plant_id),
    net_gen_twh = sum(net_gen_mwh) / 1e6,
    ng_bcf = sum(total_fuel_qty[fuel_code == "NG"]) / 1e6,
    .groups = "drop"
  )
message("\nMinnesota totals by year:")
print(summary_by_year, n = 30)

stopifnot(
  "Missing EIA-923 inventory years" = all(2005:2024 %in% summary_by_year$emissions_year),
  "Natural gas should be reported in Mcf" =
    all(eia923_generation_fuel$physical_unit[eia923_generation_fuel$fuel_code == "NG"] %in%
      c("mcf", "Mcf", "MCF", NA)),
  "MN net generation outside a plausible range (30-90 TWh)" =
    all(between(summary_by_year$net_gen_twh, 30, 90))
)

if (length(failed_years)) {
  warning(
    "EIA-923 years that did not read: ", paste(failed_years, collapse = ", "),
    ". Check their file layout."
  )
}

# ── Save ─────────────────────────────────────────────────────────────────────

saveRDS(eia923_generation_fuel, file.path(eia923_dir, "eia923_generation_fuel.rds"))

message(sprintf(
  "\nSaved %d rows (%s, %d-%d)",
  nrow(eia923_generation_fuel), paste(states_keep, collapse = "/"),
  min(eia923_generation_fuel$emissions_year), max(eia923_generation_fuel$emissions_year)
))
