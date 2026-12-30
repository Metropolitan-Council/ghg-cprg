# 01_compile_eia_860.R
# Download EIA-860 annual files and compile plant locations + generator
# inventories for Minnesota and Wisconsin.
#
# Used for:
#   - assigning EIA-923 plant generation/fuel use to counties (Plant Code join)
#   - an in-boundary generation/capacity profile by fuel/technology
#
# Source: https://www.eia.gov/electricity/data/eia860/
#   - most recent year:  .../eia860/xls/eia860YYYY.zip
#   - earlier years:     .../eia860/archive/xls/eia860YYYY.zip
#   When a new year posts, the previous one moves to the archive, so the
#   download tries the current path and falls back to the archive.
#
# Outputs (in _energy/data-raw/eia_860/):
#   - eia860_plants.rds      one row per plant per report year
#   - eia860_generators.rds  one row per operable generator per report year
#   - eia860_retired_generators.rds  retired generators, latest report year
#
# Notes:
#   - Only the Plant and Generator schedules are read. Wind/solar/storage
#     detail, owner, utility, and environmental schedules are not needed.
#   - Layouts change across years (file names, header rows, column names, and
#     some pre-2011 files are .xls). The reader finds the header row and maps
#     column-name variants; years that fail are reported, not silently dropped.

source("R/_load_pkgs.R")

eia860_dir <- file.path(here::here(), "_energy/data-raw/eia_860")
dir.create(eia860_dir, showWarnings = FALSE, recursive = TRUE)

year_range <- 2005:2025
states_keep <- c("MN", "WI")

# ── Download ─────────────────────────────────────────────────────────────────

zip_is_valid <- function(path) {
  file.exists(path) &&
    !inherits(try(utils::unzip(path, list = TRUE), silent = TRUE), "try-error")
}

download_eia860 <- function(yr) {
  dest <- file.path(eia860_dir, paste0("eia860", yr, ".zip"))

  # an existing but corrupt file (e.g. an HTML error page) is re-downloaded
  if (file.exists(dest) && !zip_is_valid(dest)) {
    message("  ", basename(dest), " is not a valid zip; re-downloading")
    file.remove(dest)
  }
  if (file.exists(dest)) {
    return(dest)
  }

  urls <- c(
    paste0("https://www.eia.gov/electricity/data/eia860/xls/eia860", yr, ".zip"),
    paste0("https://www.eia.gov/electricity/data/eia860/archive/xls/eia860", yr, ".zip")
  )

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

  warning("Could not download EIA-860 for ", yr)
  NA_character_
}

message("Downloading EIA-860 ...")
zip_paths <- set_names(map_chr(year_range, download_eia860), year_range)
zip_paths <- zip_paths[!is.na(zip_paths)]

# ── Readers ──────────────────────────────────────────────────────────────────

# Column-name variants (after janitor::clean_names) -> standard name
col_map <- list(
  utility_id = c("utility_id", "utility_code", "utilcode", "utility_number"),
  plant_code = c("plant_code", "plntcode", "plant_id", "plant_number"),
  plant_name = c("plant_name", "plntname"),
  state = c("state", "plant_state", "st", "plntstate"),
  county = c("county", "cntyname", "county_name", "plant_county"),
  latitude = c("latitude", "lat"),
  longitude = c("longitude", "lon", "long"),
  generator_id = c("generator_id", "gencode", "generator_code"),
  technology = c("technology"),
  prime_mover = c("prime_mover", "primemover", "prime_mover_code"),
  nameplate_mw = c("nameplate_capacity_mw", "nameplate", "nameplate_capacity"),
  summer_mw = c("summer_capacity_mw", "net_summer_capacity_mw", "summer_capacity"),
  status = c("status", "status_code"),
  operating_year = c("operating_year", "operating_yr", "inservice_year", "inservyr"),
  retirement_year = c("retirement_year", "retirement_yr", "retireyear"),
  planned_retirement_year = c("planned_retirement_year"),
  energy_source_1 = c("energy_source_1", "energy_source1", "energy_source_code_1", "energy_source"),
  chp = c("associated_with_combined_heat_and_power_system", "cogen", "cogenerator"),
  sector_name = c("sector_name")
)

standardize_cols <- function(df) {
  df <- janitor::clean_names(df)
  out <- tibble(.rows = nrow(df))
  for (std in names(col_map)) {
    hit <- intersect(col_map[[std]], names(df))
    out[[std]] <- if (length(hit)) df[[hit[1]]] else NA
  }
  out
}

# Find the header row (the row naming the plant code column) and read from it
read_eia_sheet <- function(path, sheet = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "dbf") {
    return(foreign::read.dbf(path, as.is = TRUE) %>% as_tibble())
  }
  peek <- read_excel(path, sheet = sheet, n_max = 6, col_names = FALSE, .name_repair = "minimal")
  hdr_row <- which(apply(peek, 1, function(r) {
    any(grepl("^(plant ?code|plntcode|plant_code|plant id)$", trimws(r), ignore.case = TRUE))
  }))[1]
  if (is.na(hdr_row)) stop("No header row found in ", basename(path))
  read_excel(path,
    sheet = sheet, skip = hdr_row - 1, guess_max = 10000,
    .name_repair = "unique_quiet"
  )
}

find_file <- function(files, pattern, exclude = NULL) {
  hit <- files[grepl(pattern, basename(files), ignore.case = TRUE) &
    grepl("\\.(xlsx?|dbf)$", files, ignore.case = TRUE)]
  if (!is.null(exclude)) hit <- hit[!grepl(exclude, basename(hit), ignore.case = TRUE)]
  hit[1]
}

pick_sheet <- function(path, pattern) {
  if (grepl("\\.dbf$", path, ignore.case = TRUE)) {
    return(NULL)
  }
  sh <- excel_sheets(path)
  hit <- sh[grepl(pattern, sh, ignore.case = TRUE)]
  if (length(hit)) hit[1] else sh[1]
}

clean_common <- function(df, yr) {
  df %>%
    mutate(
      report_year = as.integer(yr),
      plant_code = as.integer(plant_code),
      utility_id = as.integer(utility_id),
      state = toupper(trimws(as.character(state))),
      county = str_to_title(trimws(as.character(county)))
    ) %>%
    filter(state %in% states_keep)
}

read_year <- function(yr, zip_path) {
  exdir <- file.path(tempdir(), paste0("eia860_", yr))
  utils::unzip(zip_path, exdir = exdir)
  files <- list.files(exdir, recursive = TRUE, full.names = TRUE)

  plant_file <- find_file(files, "plant")
  gen_file <- find_file(files, "^(3_1_)?gen", exclude = "propos")
  if (is.na(plant_file) || is.na(gen_file)) {
    stop("Plant or generator file not found for ", yr)
  }

  plants <- read_eia_sheet(plant_file, pick_sheet(plant_file, "plant")) %>%
    standardize_cols() %>%
    clean_common(yr) %>%
    transmute(
      report_year, utility_id, plant_code, plant_name, state, county,
      latitude = suppressWarnings(as.numeric(latitude)),
      longitude = suppressWarnings(as.numeric(longitude)),
      sector_name
    )

  gens <- read_eia_sheet(gen_file, pick_sheet(gen_file, "operable|exist")) %>%
    standardize_cols() %>%
    clean_common(yr) %>%
    transmute(
      report_year, utility_id, plant_code, plant_name, state, county,
      generator_id = as.character(generator_id),
      technology, prime_mover,
      energy_source_1 = toupper(as.character(energy_source_1)),
      nameplate_mw = suppressWarnings(as.numeric(nameplate_mw)),
      summer_mw = suppressWarnings(as.numeric(summer_mw)),
      status = as.character(status),
      operating_year = suppressWarnings(as.integer(operating_year)),
      planned_retirement_year = suppressWarnings(as.integer(planned_retirement_year)),
      chp = as.character(chp)
    )

  # older generator files may not carry county; take it from the plant table
  if (all(is.na(gens$county))) {
    gens <- gens %>%
      select(-county) %>%
      left_join(distinct(plants, plant_code, county), by = "plant_code")
  }

  retired <- tryCatch(
    read_eia_sheet(gen_file, pick_sheet(gen_file, "retired")) %>%
      standardize_cols() %>%
      clean_common(yr) %>%
      transmute(
        report_year, utility_id, plant_code, plant_name, state, county,
        generator_id = as.character(generator_id),
        technology, prime_mover,
        energy_source_1 = toupper(as.character(energy_source_1)),
        nameplate_mw = suppressWarnings(as.numeric(nameplate_mw)),
        operating_year = suppressWarnings(as.integer(operating_year)),
        retirement_year = suppressWarnings(as.integer(retirement_year)),
        status = as.character(status)
      ),
    error = function(e) NULL
  )

  unlink(exdir, recursive = TRUE)
  list(plants = plants, gens = gens, retired = retired)
}

# ── Compile ──────────────────────────────────────────────────────────────────

message("Reading EIA-860 ...")
results <- imap(zip_paths, function(zp, yr) {
  out <- tryCatch(read_year(yr, zp), error = function(e) e)
  if (inherits(out, "error")) {
    message("  ", yr, ": FAILED - ", conditionMessage(out))
    return(NULL)
  }
  message(sprintf(
    "  %s: %d plants, %d generators",
    yr, nrow(out$plants), nrow(out$gens)
  ))
  out
})

failed_years <- names(results)[map_lgl(results, is.null)]
results <- compact(results)
if (!length(results)) stop("No EIA-860 years could be read")

eia860_plants <- map_dfr(results, "plants")
eia860_generators <- map_dfr(results, "gens")

# Retired generators: take the latest year's sheet (it lists all retirements)
latest_year <- max(as.integer(names(results)))
eia860_retired <- results[[as.character(latest_year)]]$retired

# ── Checks ───────────────────────────────────────────────────────────────────

coverage <- eia860_plants %>%
  group_by(report_year, state) %>%
  summarise(
    n_plants = n(),
    pct_county = mean(!is.na(county)),
    pct_latlon = mean(!is.na(latitude)),
    .groups = "drop"
  )
message("\nPlant coverage by year:")
print(coverage, n = 60)

stopifnot(
  "Duplicate plant rows within a year" =
    !any(duplicated(eia860_plants[c("report_year", "plant_code")])),
  "Plants missing county in recent years" =
    all(coverage$pct_county[coverage$report_year >= 2013] > 0.99)
)

if (length(failed_years)) {
  warning(
    "EIA-860 years that did not read: ", paste(failed_years, collapse = ", "),
    ". Check their file layout."
  )
}

# ── Save ─────────────────────────────────────────────────────────────────────

saveRDS(eia860_plants, file.path(eia860_dir, "eia860_plants.rds"))
saveRDS(eia860_generators, file.path(eia860_dir, "eia860_generators.rds"))
if (!is.null(eia860_retired)) {
  saveRDS(eia860_retired, file.path(eia860_dir, "eia860_retired_generators.rds"))
}

message(sprintf(
  "\nSaved %d plant-years and %d generator-years (%s, %d-%d)",
  nrow(eia860_plants), nrow(eia860_generators),
  paste(states_keep, collapse = "/"),
  min(eia860_plants$report_year), max(eia860_plants$report_year)
))
