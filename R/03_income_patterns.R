# 03_income_patterns.R
# Person 3 - Figure 4

source("R/00_setup.R")


dollar_k <- scales::label_dollar(scale = 1e-3, suffix = "K",
                                 accuracy = 0.1)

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

gap_wide <- gap_period |>
  mutate(p = if_else(period == period_levels[1], "pre", "post")) |>
  select(state_name, p, gap) |>
  pivot_wider(names_from = p, values_from = gap) |>
  mutate(
    change = post - pre,
    state_name = forcats::fct_reorder(state_name, post),
    lab_x = if_else(change >= 0, pmax(pre, post), pmin(pre, post)),
    lab_hjust = if_else(change >= 0, -0.2, 1.2),
    lab = paste0(
      if_else(change >= 0, "+", "−"),
      dollar_k(abs(change))
    )
  )

gap_plot <- gap_wide |>
  pivot_longer(c(pre, post), names_to = "p", values_to = "gap") |>
  mutate(
    period = factor(
      if_else(p == "pre", period_levels[1], period_levels[2]),
      levels = period_levels
    )
  )

fig4a <- ggplot(gap_wide, aes(y = state_name)) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_segment(
    aes(x = pre, xend = post, yend = state_name),
    color = "grey75", linewidth = 1.2
  ) +
  geom_point(
    data = gap_plot,
    aes(x = gap, color = period),
    size = 3
  ) +
  geom_text(
    aes(x = lab_x, label = lab, hjust = lab_hjust),
    size = 3, color = "grey35"
  ) +
  scale_color_manual(values = period_colors) +
  scale_x_continuous(
    labels = dollar_k,
    expand = expansion(mult = c(0.20, 0.20))
  ) +
  labs(
    title = "Income of movers in minus movers out",
    subtitle = "Change in income gaps between pre- and post-COVID periods (nominal AGI)",
    x = "Average AGI difference per household",
    y = NULL,
    color = NULL,
    caption = caption_irs
  ) +
  theme(legend.position = "top")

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
  geom_text(data = filter(state_period, state %in% focus_states, period == period_levels[2]), aes(label = state), size = 3, vjust = -0.8, check_overlap = TRUE, show.legend = FALSE) +
  scale_color_manual(values = period_colors) +
  scale_x_continuous(labels = scales::dollar) +
  labs(title = "Net migration vs. average income of residents",
       x = "Average income of households who stayed", y = "Net households per 1,000",
       color = NULL, caption = caption_irs)

print(fig4a); print(fig4b)
save_fig(fig4a, "fig4a_income_gap")
save_fig(fig4b, "fig4b_income_correlation")
