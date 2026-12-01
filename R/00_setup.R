# 00_setup.R
# DS 5110 project - shared setup for ALL analysis scripts
# (owned by Person 5 - nobody else edits this file)
#
# every analysis script starts with:  source("R/00_setup.R")
# that gives everyone the same data, years, focus states, colors and theme


library(tidyverse)

dir.create("figures", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)


# ---- the data: one row per state per year, 1990-2022 ----

if (!file.exists("data/clean/state_panel.csv")) source("R/build_panel.R")

state_info <- tibble(
  state_name = c(state.name, "District of Columbia"),
  state      = c(state.abb, "DC")
) |>
  mutate(statefips = recode(state,
    AL="01", AK="02", AZ="04", AR="05", CA="06", CO="08", CT="09", DE="10",
    DC="11", FL="12", GA="13", HI="15", ID="16", IL="17", IN="18", IA="19",
    KS="20", KY="21", LA="22", ME="23", MD="24", MA="25", MI="26", MN="27",
    MS="28", MO="29", MT="30", NE="31", NV="32", NH="33", NJ="34", NM="35",
    NY="36", NC="37", ND="38", OH="39", OK="40", OR="41", PA="42", RI="44",
    SC="45", SD="46", TN="47", TX="48", UT="49", VT="50", VA="51", WA="53",
    WV="54", WI="55", WY="56"))

panel <- read_csv("data/clean/state_panel.csv", col_types = cols(statefips = "c")) |>
  left_join(state_info, by = "statefips")


# ---- years (from the proposal) ----

pre_years   <- 2017:2019   # 2017-18, 2018-19, 2019-20
post_years  <- 2020:2022   # 2020-21, 2021-22, 2022-23
train_years <- 1990:2015
test_years  <- 2016:2019

period_levels <- c("Pre-COVID (2017-2019)", "Post-COVID (2020-2022)")

add_period <- function(df) {
  df |>
    mutate(period = case_when(year %in% pre_years  ~ period_levels[1],
                              year %in% post_years ~ period_levels[2]),
           period = factor(period, levels = period_levels))
}


# ---- the 10 focus states ----
# top 5 net gainers + top 5 net losers of households after covid (2020-2022)
# published IRS analyses expect: FL TX NC SC TN  and  CA NY IL MA NJ
# once the team agrees, Person 5 freezes the list by un-commenting the last lines

net_post <- panel |>
  filter(year %in% post_years) |>
  group_by(state) |>
  summarise(net = sum(net_n1), .groups = "drop")

gainers <- net_post |> slice_max(net, n = 5) |> pull(state)
losers  <- net_post |> slice_min(net, n = 5) |> pull(state)

# gainers <- c("FL", "TX", "NC", "SC", "TN")
# losers  <- c("CA", "NY", "IL", "MA", "NJ")

focus_states <- c(gainers, losers)
message("focus states - gainers: ", paste(gainers, collapse = " "),
        " | losers: ", paste(losers, collapse = " "))


# ---- one look for every figure ----

period_colors <- setNames(c("grey60", "steelblue"), period_levels)
group_colors  <- c("Gainers" = "steelblue", "Losers" = "firebrick")
caption_irs   <- "Source: IRS SOI Migration Data"

theme_set(theme_minimal(base_size = 12) +
            theme(legend.position = "bottom",
                  plot.title = element_text(face = "bold")))

# saves every figure the same way: figures/<name>.png
save_fig <- function(plot, name, width = 8, height = 5) {
  ggsave(file.path("figures", paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
}
