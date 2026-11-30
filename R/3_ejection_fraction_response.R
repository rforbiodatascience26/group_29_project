## --------------------------------------------------------------------------------------------------------------
# load packages
library(tidyverse)
library(PNWColors)


## --------------------------------------------------------------------------------------------------------------
# load clean data
stressEcho <- read_tsv("../data/_raw/0_clean_data.tsv")


## --------------------------------------------------------------------------------------------------------------
# create EF change variable
stressEcho <- stressEcho |>
  mutate(
    EF_change = `DobutamineEjectionFraction(percent)` -
                `CardiacEjectionFraction(percent)`
  )


## --------------------------------------------------------------------------------------------------------------
# overall change in EF
stressEcho <- stressEcho |>
  mutate(
    EF_response = case_when(
      EF_change > 0 ~ "Increased",
      EF_change < 0 ~ "Decreased",
      EF_change == 0 ~ "Unchanged"
    )
  )

stressEcho |> 
  count(EF_response) |>
  mutate(Percentage = round(n / sum(n) * 100, 1))


## --------------------------------------------------------------------------------------------------------------
# summary statistics
stressEcho |>
  summarise(
    Number_of_patients = n(),
    Mean_change = mean(EF_change, na.rm = TRUE),
    Median_change = median(EF_change, na.rm = TRUE),
    SD_change = sd(EF_change, na.rm = TRUE),
    Minimum = min(EF_change, na.rm = TRUE),
    Maximum = max(EF_change, na.rm = TRUE)
  )


## --------------------------------------------------------------------------------------------------------------
# visual comparison of baseline vs dobutamine EF
ggplot(stressEcho, aes(
  x = `CardiacEjectionFraction(percent)`,
  y = `DobutamineEjectionFraction(percent)`,
  color = AnyEvent
)) +
  geom_point(
    size = 2,
    alpha = 0.5
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "black"
  ) +
  scale_color_manual(
    values = pnw_palette("Starfish", 2)
  ) + 
  coord_equal() +
  labs(
    title = "Baseline versus dobutamine ejection fraction",
    x = "Baseline ejection fraction (%)",
    y = "Dobutamine ejection fraction (%)",
    color = "Subsequent event"
  ) +
  theme_minimal()


## --------------------------------------------------------------------------------------------------------------
# summary statistics
stressEcho |>
  group_by(AnyEvent) |>
  summarise(
    Patients = n(),
    Mean = mean(EF_change, na.rm = TRUE),
    Median = median(EF_change, na.rm = TRUE),
    SD = sd(EF_change, na.rm = TRUE)
  )


## --------------------------------------------------------------------------------------------------------------
# visual comparison using boxplot
ggplot(stressEcho, aes(
  x = AnyEvent,
  y = EF_change,
  fill = AnyEvent
)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_manual(
    values = pnw_palette("Starfish", 2)
  ) +
  labs(
    title = "Change in EF by subsequent event status",
    x = "Subsequent event",
    y = "Change in EF (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


## --------------------------------------------------------------------------------------------------------------
# is the difference between the groups statistically significant?
summary(lm(EF_change ~ AnyEvent, data = stressEcho))


## --------------------------------------------------------------------------------------------------------------
# Summary statistics by previous MI
stressEcho |>
  group_by(MyocardialInfarctionHistory) |>
  summarise(
    Patients = n(),
    Mean = mean(EF_change, na.rm = TRUE),
    Median = median(EF_change, na.rm = TRUE),
    SD = sd(EF_change, na.rm = TRUE)
  )


## --------------------------------------------------------------------------------------------------------------
# Visual comparison by previous MI
ggplot(stressEcho, aes(
  x = MyocardialInfarctionHistory,
  y = EF_change,
  fill = MyocardialInfarctionHistory
)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_manual(
    values = pnw_palette("Starfish", 2)
  ) +
  labs(
    title = "Change in EF by previous myocardial infarction",
    x = "Previous myocardial infarction",
    y = "Change in EF (percentage points)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


## --------------------------------------------------------------------------------------------------------------
# Summary statistics by gender
stressEcho |>
  group_by(gender) |>
  summarise(
    Patients = n(),
    Mean = mean(EF_change, na.rm = TRUE),
    Median = median(EF_change, na.rm = TRUE),
    SD = sd(EF_change, na.rm = TRUE)
  )


## --------------------------------------------------------------------------------------------------------------
# Visual comparison by gender
ggplot(stressEcho, aes(
  x = gender,
  y = EF_change,
  fill = gender
)) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_manual(
    values = pnw_palette("Starfish", 2)
  ) +
  labs(
    title = "Change in EF by gender",
    x = "Gender",
    y = "Change in EF (percentage points)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


## --------------------------------------------------------------------------------------------------------------
# multiple linear regression
ef_model <- lm(
  EF_change ~ `CardiacEjectionFraction(percent)` +
    age + gender + MyocardialInfarctionHistory,
  data = stressEcho
)

summary(ef_model)


## --------------------------------------------------------------------------------------------------------------
# Extract regression coefficients and confidence intervals
results <- results |>
  mutate(
    Variable = c(
      "Baseline EF",
      "Age",
      "Male (vs female)",
      "Previous MI (yes vs no)"
    )
  )

# Forest plot
ggplot(results, aes(x = Estimate, y = Variable)) +
  geom_point(size = 2) +
  geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
  title = "Factors associated with EF change",
  x = "Estimated effect on EF change (95% CI)",
  y = NULL
) +
  theme_minimal()


## --------------------------------------------------------------------------------------------------------------
# Create data for diagnostic plots
diagnostics <- data.frame(
  Fitted = fitted(ef_model),
  Residuals = residuals(ef_model)
)

# Residuals vs fitted values
ggplot(diagnostics, aes(x = Fitted, y = Residuals)) +
  geom_point(color = pnw_palette("Starfish", 2)[1], alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(
    method = "loess",
    se = FALSE,
    color = pnw_palette("Starfish", 2)[2]
  ) +
  labs(
    title = "Residuals vs Fitted",
    x = "Fitted values",
    y = "Residuals"
  ) +
  theme_minimal()


## --------------------------------------------------------------------------------------------------------------
# normal Q-Q plot
ggplot(diagnostics, aes(sample = Residuals)) +
  stat_qq(color = pnw_palette("Starfish", 2)[1]) +
  stat_qq_line(color = pnw_palette("Starfish", 2)[2]) +
  labs(
    title = "Normal Q-Q plot",
    x = "Theoretical quantiles",
    y = "Standardised residual quantiles"
  ) +
  theme_minimal()


## --------------------------------------------------------------------------------------------------------------
# percentage of EF values that are multiples of 5
stressEcho |>
  summarise(
    Baseline = mean(`CardiacEjectionFraction(percent)` %% 5 == 0) * 100,
    Dobutamine = mean(`DobutamineEjectionFraction(percent)` %% 5 == 0) * 100
  )

