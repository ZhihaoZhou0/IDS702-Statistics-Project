
# IDS 702 Final Project
# Member 3 - Data Science Memo & Visualization

library(dplyr)
library(ggplot2)
library(scales)

# Figure 1: Observed delay rates by departure period

delay_rates <- model_data %>%
  group_by(departure_period) %>%
  summarise(
    total_flights = n(),
    delayed_flights = sum(delayed_15),
    delay_rate = mean(delayed_15),
    .groups = "drop"
  )

# print(delay_rates)

fig1 <- ggplot(
  delay_rates,
  aes(x = departure_period, y = delay_rate)
) +
  geom_col(fill = "#3973AC", width = 0.6) +
  geom_text(
    aes(label = percent(delay_rate, accuracy = 0.1)),
    vjust = -0.5,
    size = 4
  ) +
  scale_y_continuous(
    labels = percent_format(),
    limits = c(0, 0.6)
  ) +
  labs(
    title = "Departure Delay Rates at RDU by Time of Day",
    subtitle = "July-August 2026 | Flights delayed by 15 minutes or more",
    x = "Scheduled departure period",
    y = "Percentage of flights delayed"
  ) +
  theme_minimal(base_size = 12)

# print(fig1)








# Figure 2: Adjusted evening vs morning odds ratios by airline

library(emmeans)
library(sandwich)

# Account for flights occurring on the same date
date_vcov <- sandwich::vcovCL(
  m1,
  cluster = model_data$FlightDate,
  type = "HC1"
)

# Estimated marginal means by airline and departure period
emm <- emmeans(
  m1,
  ~ departure_period | airline,
  vcov. = date_vcov
)

# Compare evening with morning for each airline
evening_vs_morning <- contrast(
  emm,
  method = list("Evening vs Morning" = c(-1, 0, 1))
)

# Odds ratios and 95% confidence intervals
or_results <- as.data.frame(
  confint(
    evening_vs_morning,
    level = 0.95,
    type = "response"
  )
)

# print(or_results)

# Create the figure
fig2 <- ggplot(
  or_results,
  aes(
    x = reorder(airline, odds.ratio),
    y = odds.ratio
  )
) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbar(
    aes(
      ymin = asymp.LCL,
      ymax = asymp.UCL
    ),
    width = 0.2,
    color = "#3973AC"
  ) +
  geom_point(
    size = 3,
    color = "#245581"
  ) +
  coord_flip() +
  scale_y_log10() +
  labs(
    title = "Evening vs. Morning Departure Delay Odds",
    subtitle = "Adjusted odds ratios with 95% CIs",
    x = "Airline",
    y = "Adjusted odds ratio (log scale)"
  ) +
  theme_minimal(base_size = 12)

# print(fig2)



