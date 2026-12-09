# scripts/clean_old_2000_2003.R
# Clean IRS SOI state-to-state migration data, 2000-2001 through 2003-2004.

library(tidyverse)
library(readxl)

raw_dir <- if (exists("raw_dir")) raw_dir else "data/raw/old"
out_dir <- if (exists("out_dir")) out_dir else "data/clean"

my_years  <- 2000:2003
zip_names <- c("2000to2001statemigration.zip",
               "2001to2002statemigration.zip",
               "2002to2003statemigration.zip",
               "2003to2004statemigration.zip")

# Each ZIP is unzipped into its own folder named by the first year
year_dir <- function(y) file.path(raw_dir, y)

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Get and unzip the files 
for (i in seq_along(zip_names)) {
  zip_path  <- file.path(raw_dir, zip_names[i])
  local_zip <- file.path(path.expand("~/Downloads"), zip_names[i])
  
  if (!file.exists(zip_path)) {
    if (file.exists(local_zip)) {
      file.copy(local_zip, zip_path)
    } else {
      download.file(paste0("https://www.irs.gov/pub/irs-soi/", zip_names[i]),
                    destfile = zip_path, mode = "wb")
    }
  }
  
  already <- list.files(year_dir(my_years[i]), pattern = "\\.xls$",
                        recursive = TRUE, ignore.case = TRUE)
  if (length(already) == 0) unzip(zip_path, exdir = year_dir(my_years[i]))
}

# Final column order (agreed team format; `suppressed` as in the 2005-2010 and 1995-1999 scripts)
in_cols  <- c("y2_statefips", "y1_statefips", "y1_state", "y1_state_name",
              "n1", "n2", "agi", "year", "suppressed")
out_cols <- c("y1_statefips", "y2_statefips", "y2_state", "y2_state_name",
              "n1", "n2", "agi", "year", "suppressed")

# Read one state file
read_old_file <- function(path, type, year) {
  raw <- read_excel(path, col_names = FALSE, col_types = "text",
                    .name_repair = "minimal")
  
  # Data begin at the first row whose first cell is code 96 (total US & foreign).
  start <- which(str_trim(raw[[1]]) == "96")[1]
  if (is.na(start)) stop("Cannot find the first data row (code 96) in: ", path)
  
  header <- map_chr(seq_len(start - 1),
                    ~ paste(na.omit(unlist(raw[.x, ])), collapse = " "))
  
  # Check if the file belongs to the year we think it does
  if (!str_detect(header[1], paste0(year, " - ", year + 1)))
    stop("Title does not say ", year, " - ", year + 1, " in: ", path)
  
  hit <- str_match(paste(header, collapse = " "), "\\b(TO|FROM):\\s*(\\d{2})-")
  if (is.na(hit[1, 1])) stop("Cannot find the state code in the title of: ", path)
  expected_dir <- if (type == "inflow") "TO" else "FROM"
  if (hit[1, 2] != expected_dir)
    stop("Expected a ", expected_dir, " file but got ", hit[1, 2], ": ", path)
  this_state <- hit[1, 3]
  
  body <- raw[start:nrow(raw), 1:6]
  names(body) <- c("other", "abbr", "name", "n1", "n2", "agi")
  body <- body |>
    filter(str_detect(str_trim(other), "^\\d+$")) |>
    mutate(abbr = str_trim(abbr), name = str_trim(name))
  
  if (type == "inflow") {
    body |> transmute(y2_statefips = this_state, y1_statefips = other,
                      y1_state = abbr, y1_state_name = name, n1, n2, agi)
  } else {
    body |> transmute(y1_statefips = this_state, y2_statefips = other,
                      y2_state = abbr, y2_state_name = name, n1, n2, agi)
  }
}

# Shared formatting
tidy_types <- function(df) {
  df |>
    mutate(across(c(y1_statefips, y2_statefips),
                  ~ str_pad(as.character(as.integer(.x)), 2, pad = "0")),
           suppressed = str_to_lower(str_trim(n1)) %in% c("d", "-1"),
           across(c(n1, n2, agi),
                  ~ if_else(suppressed, NA_real_,
                            suppressWarnings(as.numeric(str_remove_all(str_trim(.x), ","))))))
}

# Read one year, one direction
flow_folder <- function(year, type) {
  dirs <- list.dirs(year_dir(year), recursive = TRUE, full.names = TRUE)
  hit  <- dirs[str_detect(basename(dirs), regex(type, ignore_case = TRUE))]
  stopifnot(length(hit) == 1)
  hit
}

clean_year <- function(year, type) {
  files <- list.files(flow_folder(year, type), pattern = "\\.xls$",
                      full.names = TRUE, ignore.case = TRUE)

  stopifnot(length(files) == if (year == 2003) 51 else 52)
  
  df <- map_dfr(files, ~ read_old_file(.x, type, year))
  cols <- if (type == "inflow") in_cols else out_cols
  df |> tidy_types() |> mutate(year = as.integer(year)) |> select(all_of(cols))
}

inflow  <- map_dfr(my_years, ~ clean_year(.x, "inflow"))
outflow <- map_dfr(my_years, ~ clean_year(.x, "outflow"))

# Checks
print(count(inflow, year))
print(count(outflow, year))

expected_rows <- c("2000" = 2804, "2001" = 2804, "2002" = 2808, "2003" = 2805)
stopifnot(identical(as.numeric(count(inflow,  year)$n), unname(expected_rows)),
          identical(as.numeric(count(outflow, year)$n), unname(expected_rows)))

# Home-state files per year (51 states, +1 for the 00 file in 2000-2002)
print(inflow  |> group_by(year) |> summarise(home_states = n_distinct(y2_statefips)))
print(outflow |> group_by(year) |> summarise(home_states = n_distinct(y1_statefips)))

# No duplicated flows
stopifnot(!anyDuplicated(inflow  |> select(y2_statefips, y1_statefips, year)),
          !anyDuplicated(outflow |> select(y1_statefips, y2_statefips, year)))

# Only suppressed flows may be NA
stopifnot(identical(is.na(inflow$n1),  inflow$suppressed),
          identical(is.na(outflow$n1), outflow$suppressed))
print(count(inflow,  suppressed))
print(count(outflow, suppressed))
print(summary(inflow$n1))
print(summary(outflow$n1))

check_us <- function(df, home_col, other_col) {
  df |>
    filter(.data[[other_col]] == "97") |>
    group_by(year, is_us = .data[[home_col]] == "00") |>
    summarise(n1 = sum(n1), .groups = "drop") |>
    pivot_wider(names_from = is_us, values_from = n1, names_prefix = "us_") |>
    mutate(difference = us_TRUE - us_FALSE)
}
print(check_us(inflow,  "y2_statefips", "y1_statefips"))
print(check_us(outflow, "y1_statefips", "y2_statefips"))

# Check on one state: Florida (12) inflow should change gradually across years
print(inflow |> filter(y2_statefips == "12", y1_statefips == "96") |> select(year, n1, n2, agi))

# ---- 6. Save ----
write_csv(inflow,  file.path(out_dir, "state_inflow_2000_2003.csv"))
write_csv(outflow, file.path(out_dir, "state_outflow_2000_2003.csv"))

