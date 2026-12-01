# 01_top10_states.R
# Ruchira - Figure 1
# top 10 states for people moving in and out, before and after covid
# pre covid = 2017-2019, post covid = 2020-2022

source("R/00_setup.R")


# ---- average per year for each state ----
# using the average so both periods are 3 years

by_period <- panel |>
  add_period() |>
  filter(!is.na(period)) |>
  group_by(state, state_name, period) |>
  summarise(inflow = mean(in_n1),
            outflow = mean(out_n1),
            net = mean(net_n1),
            net_rate = mean(net_rate),
            .groups = "drop")


# ---- top 10 tables ----

top_in <- by_period |>
  group_by(period) |>
  slice_max(inflow, n = 10, with_ties = FALSE) |>
  mutate(rank = row_number()) |>
  ungroup()

top_out <- by_period |>
  group_by(period) |>
  slice_max(outflow, n = 10, with_ties = FALSE) |>
  mutate(rank = row_number()) |>
  ungroup()

# show the rankings before and after next to each other
top_in |>
  mutate(period = if_else(period == period_levels[1], "pre", "post")) |>
  select(rank, period, state_name) |>
  pivot_wider(names_from = period, values_from = state_name) |>
  print()

top_out |>
  mutate(period = if_else(period == period_levels[1], "pre", "post")) |>
  select(rank, period, state_name) |>
  pivot_wider(names_from = period, values_from = state_name) |>
  print()

write_csv(top_in, "tables/table1a_top10_inflow.csv")
write_csv(top_out, "tables/table1b_top10_outflow.csv")


# ---- fig 1a: moving in ----
# keep states that were top 10 in either period

in_states <- unique(top_in$state)

fig1a <- by_period |>
  filter(state %in% in_states) |>
  ggplot(aes(x = reorder(state_name, inflow), y = inflow, fill = period)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(values = period_colors) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Top states for households moving in",
       x = NULL, y = "Average households per year (tax returns)",
       fill = NULL, caption = caption_irs)


# ---- fig 1b: moving out ----

out_states <- unique(top_out$state)

fig1b <- by_period |>
  filter(state %in% out_states) |>
  ggplot(aes(x = reorder(state_name, outflow), y = outflow, fill = period)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(values = period_colors) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Top states for households moving out",
       x = NULL, y = "Average households per year (tax returns)",
       fill = NULL, caption = caption_irs)


# ---- fig 1c: net rate for the 10 focus states ----
# rate per 1,000 is fairer since big states always have big counts

fig1c <- by_period |>
  filter(state %in% focus_states) |>
  ggplot(aes(x = reorder(state_name, net_rate), y = net_rate, fill = period)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = period_colors) +
  labs(title = "Net migration rate for the 10 focus states",
       x = NULL, y = "Net households per 1,000 who stayed",
       fill = NULL, caption = caption_irs)


# ---- show and save ----

print(fig1a)
print(fig1b)
print(fig1c)

save_fig(fig1a, "fig1a_top10_inflow")
save_fig(fig1b, "fig1b_top10_outflow")
save_fig(fig1c, "fig1c_focus_net_rate")