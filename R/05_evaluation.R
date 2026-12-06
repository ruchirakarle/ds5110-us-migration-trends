# 05_evaluation.R
# Person 5 - Tables 6a-6b and Figure 6
# is the model better than a simple guess? and did covid push migration
# outside what the model expected?

source("R/00_setup.R")

# the model (Person 4) writes both of these files
model_files <- c("data/clean/model_test_predictions.csv", "data/clean/forecasts.csv")
if (!all(file.exists(model_files))) source("R/04_forecast_model.R")

test_pred <- read_csv(model_files[1], show_col_types = FALSE)
forecasts <- read_csv(model_files[2], show_col_types = FALSE)


# ---- step 1: accuracy on 2016-2019 (table 6a) ----
# baseline = "nothing changes": every test year equals the last training year
# using RMSE and MAE (MAPE breaks when net rates are close to 0)

baseline <- panel |>
  filter(year == max(train_years)) |>
  select(state, naive = net_rate)

accuracy <- test_pred |>
  left_join(baseline, by = "state") |>
  pivot_longer(c(pred, naive), names_to = "model", values_to = "predicted") |>
  group_by(model) |>
  summarise(RMSE = sqrt(mean((net_rate - predicted)^2)),
            MAE  = mean(abs(net_rate - predicted)))

print(accuracy)
write_csv(accuracy, "tables/table6a_model_accuracy.csv")


# ---- step 2: covid gap (table 6b) ----
# 2020-2022 two years of actual vs. forecasted net migration rates
# outside = actual value is outside the 95% prediction interval
# careful with 2022: the IRS changed its method again that year
# years_outside = sum(outside) counts how many years were outside the 95% confidence interval

gaps <- forecasts |>
  mutate(gap = actual - fit,
         outside = actual < lwr | actual > upr)

gap_summary <- gaps |>
  group_by(state, state_name) |>
  summarise(avg_actual = mean(actual), avg_fit = mean(fit), avg_gap = mean(gap),
            years_outside = sum(outside), .groups = "drop") |>
  arrange(desc(abs(avg_gap)))

print(gap_summary)
write_csv(gap_summary, "tables/table6b_covid_gap.csv")


# ---- step 3: figure 6 ----

fig6 <- ggplot(gaps, aes(x = reorder(state_name, gap), y = gap,
                         fill = factor(year), alpha = outside)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0) +
  coord_flip() +
  # breaks + labels by name, so the legend stays right even if every bar is outside
  scale_alpha_manual(values = c(`FALSE` = 0.35, `TRUE` = 1),
                     breaks = c(FALSE, TRUE),
                     labels = c(`FALSE` = "inside interval", `TRUE` = "outside interval")) +
  labs(title = "Actual minus 'no-COVID' forecast, 2020-2022",
       subtitle = "Solid bars = outside the 95% prediction interval",
       x = NULL, y = "Net households per 1,000 (actual - forecast)",
       fill = "Year", alpha = NULL, caption = caption_irs)

print(fig6)
save_fig(fig6, "fig6_covid_gap")
