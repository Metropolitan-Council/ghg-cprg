# Compare waste RDS outputs in the working tree against the last commit (HEAD)
#
# Run from anywhere inside the repo after rerunning 00_runall_waste.R.
# Files are matched by name ignoring case, so a file committed as
# foo.RDS is compared against a rerun saved as foo.rds. Windows and
# macOS treat those as the same file, but git does not, which is an easy
# way to end up comparing against (or reading) a stale copy.

source("R/_load_pkgs.R")

repo_root <- system2("git", c("rev-parse", "--show-toplevel"), stdout = TRUE)
if (length(repo_root) != 1L) {
  stop("Run this script from within the Git repository.")
}

# differences at or below this many tons are ignored
tolerance <- 1

waste_rds <- c(
  "_waste/data-raw/solid_waste/mpca_score_activity.rds",
  "_waste/data-raw/solid_waste/mpca_waste_composition.rds",
  "_waste/data/landfill_mn.rds",
  "_waste/data/organics_mn.rds",
  "_waste/data/incineration_mn.rds",
  "_waste/data/solid_waste_mn.rds",
  "_waste/data/solid_waste_mn_by_gas.rds",
  "_waste/data/solid_waste_wi.rds",
  "_waste/data/solid_waste_by_gas_wi.rds",
  "_waste/data/county_solid_waste_emissions.rds",
  "_waste/data/ctu_solid_waste_emissions.rds",
  "_waste/data/county_wastewater_emissions.rds",
  "_waste/data/ctu_wastewater_emissions.rds"
)

key_columns <- c(
  "geoid", "ctuid", "county_name", "emissions_year", "source",
  "units_emissions", "units_activity", "Material"
)
value_columns <- c("value_emissions", "value_activity", "mt_co2e", "Mean")

head_files <- system2(
  "git", c("ls-tree", "-r", "--name-only", "HEAD", "--", "_waste"),
  stdout = TRUE
)

match_ignoring_case <- function(path, candidates) {
  candidates[tolower(candidates) == tolower(path)]
}

for (path in waste_rds) {
  head_path <- match_ignoring_case(path, head_files)

  working_dir <- file.path(repo_root, dirname(path))
  working_name <- match_ignoring_case(basename(path), list.files(working_dir))
  working_path <- file.path(dirname(path), working_name)

  message("\n== ", path)

  if (length(head_path) == 0L) {
    message("ADDED    not in HEAD")
    next
  }
  if (length(working_name) == 0L) {
    message("MISSING  not in working tree (rerun didn't save it?)")
    next
  }
  if (length(head_path) > 1L || length(working_name) > 1L) {
    message(
      "WARNING  more than one capitalization found. HEAD: ",
      paste(head_path, collapse = ", "),
      " | working tree: ", paste(working_name, collapse = ", ")
    )
    head_path <- head_path[[1]]
    working_path <- working_path[[1]]
  }
  if (head_path != working_path) {
    message("NOTE     capitalization differs: HEAD ", head_path, " vs working ", working_path)
  }

  baseline_file <- tempfile(fileext = ".rds")
  git_status <- system2(
    "git", c("show", shQuote(paste0("HEAD:", head_path))),
    stdout = baseline_file, stderr = FALSE
  )
  if (!identical(git_status, 0L)) {
    unlink(baseline_file)
    message("ERROR    could not read ", head_path, " from HEAD")
    next
  }
  baseline <- readRDS(baseline_file)
  unlink(baseline_file)
  current <- readRDS(file.path(repo_root, working_path))

  # older commits used inventory_year
  if ("inventory_year" %in% names(baseline) && !"emissions_year" %in% names(baseline)) {
    baseline <- rename(baseline, emissions_year = inventory_year)
  }

  keys <- intersect(key_columns, intersect(names(baseline), names(current)))
  vals <- intersect(value_columns, intersect(names(baseline), names(current)))

  message(
    "rows     HEAD ", nrow(baseline), " | working ", nrow(current),
    if (!setequal(names(baseline), names(current))) {
      paste0(
        " | columns differ: ",
        paste(symdiff(names(baseline), names(current)), collapse = ", ")
      )
    }
  )

  if (anyDuplicated(baseline[keys]) || anyDuplicated(current[keys])) {
    message("WARNING  key columns (", paste(keys, collapse = ", "), ") are not unique; comparison may double count")
  }

  joined <- full_join(
    baseline %>% select(all_of(c(keys, vals))),
    current %>% select(all_of(c(keys, vals))),
    by = keys,
    suffix = c("_head", "_working"),
    relationship = "many-to-many"
  )

  any_differences <- FALSE
  for (val in vals) {
    diffs <- joined %>%
      transmute(
        across(all_of(keys)),
        column = val,
        head = .data[[paste0(val, "_head")]],
        working_tree = .data[[paste0(val, "_working")]],
        difference = working_tree - head
      ) %>%
      filter(
        is.na(head) != is.na(working_tree) |
          abs(difference) > tolerance
      ) %>%
      arrange(desc(abs(difference)))

    if (nrow(diffs) == 0L) next
    any_differences <- TRUE

    message("CHANGED  ", val, " (", nrow(diffs), " rows; largest first)")
    print(diffs, n = 20)

    # totals by source make zeroed-out sources (e.g. landfill) easy to spot
    if ("source" %in% keys) {
      diffs %>%
        summarize(
          head = sum(head, na.rm = TRUE),
          working_tree = sum(working_tree, na.rm = TRUE),
          rows = n(),
          .by = source
        ) %>%
        print()
    }
  }

  if (!any_differences) {
    message("UNCHANGED values (within ", tolerance, ")")
  }
}
