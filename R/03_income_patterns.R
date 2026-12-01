# 03_income_patterns.R
# Person 3 - Figure 4
# are higher income households leaving the losing states more after covid?
# note: income only exists from 1992 on, and it's not adjusted for inflation

source("R/00_setup.R")


# ---- step 1: income of movers ----
# gap > 0 means people moving in earn more than people moving out

income <- panel |>
  filter(year >= 1992) |>
  mutate(stay_avg_agi = stay_agi * 1000 / stay_n1,   # avg income of people who stayed
         gap = in_avg_agi - out_avg_agi)

gap_period <- income |>
  add_period() |>
  filter(!is.na(period), state %in% focus_states) |>
  group_by(state_name, period) |>
  summarise(in_avg = mean(in_avg_agi), out_avg = mean(out_avg_agi),
            gap = mean(gap), .groups = "drop")

print(gap_period, n = 20)
write_csv(gap_period, "tables/table4a_income_gap.csv")


# ---- step 2: income gap figure ----

fig4a <- ggplot(gap_period, aes(x = reorder(state_name, gap), y = gap, fill = period)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = period_colors) +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Income of movers in minus movers out",
       subtitle = "Positive = the state gains higher-income households",
       x = NULL, y = "Average income difference per household", fill = NULL,
       caption = caption_irs)


# ---- step 3: correlation analysis (from the proposal) ----
# across all 51 states: is net migration related to income?

state_period <- income |>
  add_period() |>
  filter(!is.na(period)) |>
  group_by(state, state_name, period) |>
  summarise(net_rate = mean(net_rate), stay_avg = mean(stay_avg_agi),
            gap = mean(gap), .groups = "drop")

cor_table <- state_period |>
  group_by(period) |>
  summarise(r_state_income = cor(net_rate, stay_avg),
            p_state_income = cor.test(net_rate, stay_avg)$p.value,
            r_mover_gap    = cor(net_rate, gap),
            p_mover_gap    = cor.test(net_rate, gap)$p.value)

print(cor_table)
write_csv(cor_table, "tables/table4b_correlations.csv")

fig4b <- ggplot(state_period, aes(stay_avg, net_rate, color = period)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  geom_text(data = filter(state_period, state %in% focus_states),
            aes(label = state), size = 3, vjust = -0.8, show.legend = FALSE) +
  scale_color_manual(values = period_colors) +
  scale_x_continuous(labels = scales::dollar) +
  labs(title = "Net migration vs. average income of residents",
       x = "Average income of households who stayed", y = "Net households per 1,000",
       color = NULL, caption = caption_irs)

print(fig4a); print(fig4b)
save_fig(fig4a, "fig4a_income_gap")
save_fig(fig4b, "fig4b_income_correlation")
