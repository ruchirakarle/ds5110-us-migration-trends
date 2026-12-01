# ============================================================
# DS 5110: U.S. Domestic Migration Trends
# Person 4 - Forecasting analysis
#
# This script estimates migration rates for 2020-2022 under a
# counterfactual scenario in which pre-2020 trends continued.
# ============================================================


# 1. Load the shared project setup --------------------------------

# The setup script loads the cleaned state-level panel and defines
# the focus states and the training, testing, and forecast periods.
source("R/00_setup.R")


# 2. Prepare the analysis data ------------------------------------

# Keep the ten states selected for the project. Treat state as a
# factor so the regression estimates state-specific differences.
model_data <- panel |>
  dplyr::filter(state %in% focus_states) |>
  dplyr::mutate(state = factor(state))

# Confirm that the expected states and observations are present.
print(dim(model_data))
print(sort(unique(model_data$state)))


# 3. Create training and testing samples --------------------------

# The model is estimated on 1990-2015 and evaluated on the
# pre-pandemic holdout period, 2016-2019.
train <- model_data |>
  dplyr::filter(year %in% train_years)

test <- model_data |>
  dplyr::filter(year %in% test_years)

cat("Training observations:", nrow(train), "\n")
cat("Testing observations:", nrow(test), "\n")


# 4. Estimate the regression model -------------------------------

# State indicators allow different baseline levels, while the
# state-by-year terms allow migration trends to vary by state.
# new_series accounts for the IRS data-series indicator included
# in the shared project panel.
fit <- stats::lm(
  net_rate ~ state + state:year + new_series,
  data = train
)

print(summary(fit))


# 5. Evaluate predictions for 2016-2019 ---------------------------

# Predict the holdout years to provide out-of-sample model
# predictions for the project evaluation.
test_pred <- test |>
  dplyr::mutate(
    pred = stats::predict(fit, newdata = test)
  ) |>
  dplyr::select(state, state_name, year, net_rate, pred)

print(test_pred)

readr::write_csv(
  test_pred,
  "data/clean/model_test_predictions.csv"
)


# 6. Re-estimate the model using data through 2019 ---------------

# After evaluating the model, refit it using all pre-2020
# observations. This is the model used for the counterfactual
# forecasts for 2020-2022.
pre_covid_data <- model_data |>
  dplyr::filter(year <= max(test_years))

fit_full <- stats::lm(
  net_rate ~ state + state:year + new_series,
  data = pre_covid_data
)

print(summary(fit_full))


# 7. Generate the 2020-2022 counterfactual forecasts --------------

# These are the observed rows for the post-2019 period. The model
# predicts what their migration rates would have been if the
# estimated pre-2020 relationships had continued.
future <- model_data |>
  dplyr::filter(year %in% post_years)

fc <- stats::predict(
  fit_full,
  newdata = future,
  interval = "prediction",
  level = 0.95
)

# Keep the observed rate alongside the fitted value and prediction
# interval so that actual outcomes can be compared with forecasts.
forecasts <- future |>
  dplyr::select(state, state_name, year, actual = net_rate) |>
  dplyr::bind_cols(tibble::as_tibble(fc))

print(forecasts, n = 30)

readr::write_csv(
  forecasts,
  "data/clean/forecasts.csv"
)


# 8. Create Figure 5: actual migration and counterfactual forecast -

# The black line shows observed migration rates. The blue dashed
# line and points show the model's no-COVID forecast. The grey band
# shows the 95% prediction interval around each forecast.
#
# The vertical reference line marks the start of 2020. The figure
# is descriptive: differences between actual and predicted values
# should not be interpreted as proof that COVID alone caused them.

fig5 <- ggplot2::ggplot() +
  
  # Prediction interval for the forecast period
  ggplot2::geom_ribbon(
    data = forecasts,
    ggplot2::aes(
      x = year,
      ymin = lwr,
      ymax = upr,
      fill = "95% prediction interval"
    ),
    alpha = 0.45
  ) +
  
  # Historical and observed migration rates
  ggplot2::geom_line(
    data = dplyr::filter(model_data, year >= 2000),
    ggplot2::aes(
      x = year,
      y = net_rate,
      color = "Actual",
      linetype = "Actual"
    ),
    linewidth = 0.65
  ) +
  
  # Counterfactual predictions for 2020-2022
  ggplot2::geom_line(
    data = forecasts,
    ggplot2::aes(
      x = year,
      y = fit,
      color = "No-COVID forecast",
      linetype = "No-COVID forecast"
    ),
    linewidth = 1
  ) +
  
  # Points make the individual forecast years visible
  ggplot2::geom_point(
    data = forecasts,
    ggplot2::aes(
      x = year,
      y = fit,
      color = "No-COVID forecast"
    ),
    size = 1.8
  ) +
  
  # Separate the pre-2020 history from the forecast period
  ggplot2::geom_vline(
    xintercept = 2019.5,
    linetype = "dotted",
    color = "grey35",
    linewidth = 0.6
  ) +
  
  # Use one panel per state; free y-scales help show each state's
  # migration pattern despite differences in the rate ranges.
  ggplot2::facet_wrap(
    ~ state_name,
    ncol = 5,
    scales = "free_y"
  ) +
  
  # Match line colors and styles to the labels in the legend
  ggplot2::scale_color_manual(
    name = "Migration series",
    values = c(
      "Actual" = "black",
      "No-COVID forecast" = "steelblue"
    )
  ) +
  
  ggplot2::scale_linetype_manual(
    name = "Migration series",
    values = c(
      "Actual" = "solid",
      "No-COVID forecast" = "dashed"
    )
  ) +
  
  # Use a separate legend key for the prediction interval
  ggplot2::scale_fill_manual(
    name = NULL,
    values = c("95% prediction interval" = "grey75")
  ) +
  
  ggplot2::labs(
    title = "Actual migration vs. 'no-COVID' forecast",
    subtitle = paste(
      "The dotted line marks 2020,",
      "when the post-COVID period begins"
    ),
    x = "Year",
    y = "Net households per 1,000 households who stayed",
    caption = caption_irs
  ) +
  
  ggplot2::theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    plot.title = ggplot2::element_text(face = "bold"),
    strip.text = ggplot2::element_text(face = "bold")
  ) +
  
  # Combine the color and line-style keys into one legend.
  ggplot2::guides(
    color = ggplot2::guide_legend(order = 1),
    linetype = "none",
    fill = ggplot2::guide_legend(order = 2)
  )

print(fig5)


# 9. Save Figure 5 ------------------------------------------------

# Save a slightly larger image to improve readability in the
# project report and presentation.
save_fig(
  fig5,
  "fig5_forecast_vs_actual",
  width = 12,
  height = 6
)


# 10. Confirm the expected outputs -------------------------------

cat("\nPerson 4 forecasting analysis completed.\n")
cat("Check that these files were created:\n")
cat("- data/clean/model_test_predictions.csv\n")
cat("- data/clean/forecasts.csv\n")
cat("- figures/fig5_forecast_vs_actual.png\n")
