# build_panel.R
# DS 5110 project - IRS state to state migration data
# (Person 5 - builds the one table everyone uses for analysis)
#
# makes data/clean/state_panel.csv: one row per state per year, 1990-2022
# and data/clean/state_flows.csv: state-to-state moves (for route maps)


# ---- step 1: make sure all the cleaned files exist ----
# runs each cleaning script only if its csv isn't there yet

library(tidyverse)

cleaning <- tribble(
  ~script,                      ~output,
  "clean_old_1990_1994.R",      "data/clean/state_inflow_1990_1994.csv",
  "clean_old_1995_1999.R",      "data/clean/state_inflow_1995_1999.csv",
  "clean_old_2000_2003.R",      "data/clean/state_inflow_2000_2003.csv",
  "clean_old_2004.R",           "data/clean/state_inflow_2004.csv",
  "clean_old_2005_2010.R",      "data/clean/state_inflow_2005_2010.csv",
  "clean_new_2011_2022.R",      "data/clean/state_inflow_2011_2022.csv"
)

# cleaning scripts live in R/ (some branches used scripts/, so check both)
find_script <- function(name) {
  path <- c(file.path("R", name), file.path("scripts", name))
  path <- path[file.exists(path)]
  if (length(path) == 0) stop("can't find ", name, " - is its pull request merged?")
  path[1]
}

for (i in seq_len(nrow(cleaning))) {
  if (!file.exists(cleaning$output[i])) {
    script <- find_script(cleaning$script[i])
    message("running ", script)
    source(script, local = new.env())
  }
}


# ---- step 2: stack all years ----

stack <- function(type) {
  # matches state_inflow_1990_1994.csv and state_inflow_2004.csv,
  # but not a combined file like state_inflow_all.csv
  list.files("data/clean", pattern = paste0("^state_", type, "_\\d{4}(_\\d{4})?\\.csv$"),
             full.names = TRUE) |>
    map_dfr(~ read_csv(.x, col_types = cols(.default = "c"))) |>
    mutate(across(c(n1, n2, agi, year), as.numeric),
           # any leftover -1 -> NA. Only counts: negative AGI is real (net losses)
           across(c(n1, n2), ~ if_else(.x < 0, NA_real_, .x)),
           across(c(y1_statefips, y2_statefips), ~ str_pad(.x, 2, pad = "0")))
}

inflow  <- stack("inflow")
outflow <- stack("outflow")

state_codes <- sprintf("%02d", c(1, 2, 4:6, 8:13, 15:42, 44:51, 53:56))  # 50 states + DC

# adds up a column, but keeps NA if every value is NA (old years have no income)
total <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)


# ---- step 3: state-to-state moves (no totals, no foreign, no stayers) ----
# adding up the state rows works the same for every year,
# even though the total rows are coded differently in old vs new files

state_flows <- inflow |>
  filter(y1_statefips %in% state_codes, y2_statefips %in% state_codes,
         y1_statefips != y2_statefips) |>
  select(year, from = y1_statefips, to = y2_statefips, n1, n2, agi, any_of("suppressed"))


# ---- step 4: one row per state per year ----

moves_in <- state_flows |>
  group_by(year, statefips = to) |>
  summarise(in_n1 = total(n1), in_n2 = total(n2), in_agi = total(agi), .groups = "drop")

moves_out <- outflow |>
  filter(y1_statefips %in% state_codes, y2_statefips %in% state_codes,
         y1_statefips != y2_statefips) |>
  group_by(year, statefips = y1_statefips) |>
  summarise(out_n1 = total(n1), out_n2 = total(n2), out_agi = total(agi), .groups = "drop")

stayers <- inflow |>
  filter(y1_statefips == y2_statefips, y2_statefips %in% state_codes) |>
  select(year, statefips = y2_statefips, stay_n1 = n1, stay_agi = agi)

panel <- moves_in |>
  left_join(moves_out, by = c("year", "statefips")) |>
  left_join(stayers,   by = c("year", "statefips")) |>
  mutate(
    net_n1      = in_n1 - out_n1,               # net households
    net_rate    = net_n1 / stay_n1 * 1000,      # per 1,000 households who stayed
    in_avg_agi  = in_agi  * 1000 / in_n1,       # avg income of movers in ($)
    out_avg_agi = out_agi * 1000 / out_n1,      # avg income of movers out ($)
    new_series  = as.integer(year >= 2011),     # IRS method change in 2011
    series_2022 = as.integer(year >= 2022),     # IRS method change in 2022-23
    post_covid  = as.integer(year >= 2020)
  ) |>
  arrange(statefips, year)


# ---- step 5: checks ----

print(count(panel, year), n = 40)                  # 51 states every year, 1990-2022
print(setdiff(1990:2022, unique(panel$year)))      # should be empty
print(summary(panel$net_rate))                     # no crazy values
print(filter(panel, is.na(stay_n1)))               # should be empty


# ---- step 6: save ----

write_csv(panel, "data/clean/state_panel.csv")
write_csv(state_flows, "data/clean/state_flows.csv")
