# 02_net_returns_lines.R
# Line charts of net returns (inflow - outflow, households) from 1990-2022

source("R/00_setup.R")


# Line chart of top gaining states

gainers_df <- panel %>%
  filter(state %in% gainers)

fig_gainers <- ggplot(gainers_df, aes(x = year, y = net_n1, color = state_name)) +
  geom_vline(xintercept = c(2010.5, 2021.5), linetype = "dotted", color = "grey50") +
  geom_hline(yintercept = 0) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = scales::breaks_width(5)) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Net Returns Over Time for the Top 5 Gaining States",
       subtitle = "Dotted lines Show IRS method changes",
       x = "Year", y = "Net Returns", color = "State",
       caption = "Source: IRS SOI Migration Data") +
  theme_minimal()

print(fig_gainers)


# Line chart of top losing states

losers_df <- panel %>%
  filter(state %in% losers)

fig_losers <- ggplot(losers_df, aes(x = year, y = net_n1, color = state_name)) +
  geom_vline(xintercept = c(2010.5, 2021.5), linetype = "dotted", color = "grey50") +
  geom_hline(yintercept = 0) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = scales::breaks_width(5)) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Net Returns Over Time for the Top 5 Losing States",
       subtitle = "Dotted lines show IRS method changes",
       x = "Year", y = "Net Returns", color = "State",
       caption = "Source: IRS SOI Migration Data") +
  theme_minimal()

print(fig_losers)


# Save both figures to figures folder

save_fig(fig_gainers, "fig2a_net_returns_gains")
save_fig(fig_losers, "fig2b_net_returns_losses")
