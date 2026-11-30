## ------------------------------------------------------------------------------------------------------------------------
library("here")
library("broom")
library("tidyverse")
library("PNWColors")


## ------------------------------------------------------------------------------------------------------------------------
stressEcho <- read_tsv(file = here("data/03_dat_aug.tsv"))


## ------------------------------------------------------------------------------------------------------------------------
# visual comparison of baseline vs dobutamine EF
scatter_plot <- ggplot(stressEcho, aes(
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


## ------------------------------------------------------------------------------------------------------------------------
# summary statistics
stressEcho |>
  group_by(AnyEvent) |>
  summarise(
    Patients = n(),
    Mean = mean(EF_change, na.rm = TRUE),
    Median = median(EF_change, na.rm = TRUE),
    SD = sd(EF_change, na.rm = TRUE)
  )


## ------------------------------------------------------------------------------------------------------------------------
# visual comparison using boxplot
event_boxplot <- ggplot(stressEcho, aes(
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


## ------------------------------------------------------------------------------------------------------------------------
# is the difference between the groups statistically significant?
summary(lm(EF_change ~ AnyEvent, data = stressEcho))


## ------------------------------------------------------------------------------------------------------------------------
# Summary statistics by previous MI
stressEcho |>
  group_by(MyocardialInfarctionHistory) |>
  summarise(
    Patients = n(),
    Mean = mean(EF_change, na.rm = TRUE),
    Median = median(EF_change, na.rm = TRUE),
    SD = sd(EF_change, na.rm = TRUE)
  )


## ------------------------------------------------------------------------------------------------------------------------
# Visual comparison by previous MI
mi_boxplot <- ggplot(stressEcho, aes(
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


## ------------------------------------------------------------------------------------------------------------------------
# Summary statistics by gender
stressEcho |>
  group_by(Gender) |>
  summarise(
    Patients = n(),
    Mean = mean(EF_change, na.rm = TRUE),
    Median = median(EF_change, na.rm = TRUE),
    SD = sd(EF_change, na.rm = TRUE)
  )


## ------------------------------------------------------------------------------------------------------------------------
# Visual comparison by gender
gender_boxplot <- ggplot(stressEcho, aes(
  x = Gender,
  y = EF_change,
  fill = Gender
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


## ------------------------------------------------------------------------------------------------------------------------
# multiple linear regression
ef_model <- lm(
  EF_change ~ `CardiacEjectionFraction(percent)` +
    Age + Gender + MyocardialInfarctionHistory,
  data = stressEcho
)

summary(ef_model)


## ------------------------------------------------------------------------------------------------------------------------
# Extract regression coefficients and confidence intervals
results <- ef_model |>
  tidy(conf.int = TRUE) |>
  filter(term != "(Intercept)") |>
  rename(Estimate = "estimate",
         Lower = "conf.low",
         Upper = "conf.high") |>
  mutate(
    Variable = c(
      "Baseline EF",
      "Age",
      "Male (vs female)",
      "Previous MI (yes vs no)"
    )
  )

# Forest plot
forest_plot <- ggplot(results, aes(x = Estimate, y = Variable)) +
  geom_point(size = 2) +
  geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
  title = "Factors associated with EF change",
  x = "Estimated effect on EF change (95% CI)",
  y = NULL
) +
  theme_minimal()


## ------------------------------------------------------------------------------------------------------------------------
# Create data for diagnostic plots
diagnostics <- data.frame(
  Fitted = fitted(ef_model),
  Residuals = residuals(ef_model)
)

# Residuals vs fitted values
residual_plot <- ggplot(diagnostics, aes(x = Fitted, y = Residuals)) +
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


## ------------------------------------------------------------------------------------------------------------------------
# normal Q-Q plot
qq_plot <- ggplot(diagnostics, aes(sample = Residuals)) +
  stat_qq(color = pnw_palette("Starfish", 2)[1]) +
  stat_qq_line(color = pnw_palette("Starfish", 2)[2]) +
  labs(
    title = "Normal Q-Q plot",
    x = "Theoretical quantiles",
    y = "Standardised residual quantiles"
  ) +
  theme_minimal()


## ------------------------------------------------------------------------------------------------------------------------
# percentage of EF values that are multiples of 5
stressEcho |>
  summarise(
    Baseline = mean(`CardiacEjectionFraction(percent)` %% 5 == 0) * 100,
    Dobutamine = mean(`DobutamineEjectionFraction(percent)` %% 5 == 0) * 100
  )


## ------------------------------------------------------------------------------------------------------------------------
ggsave(here("results/07_scatter_plot.png"), scatter_plot, width = 8, height = 6, dpi = 300)
ggsave(here("results/07_event_boxplot.png"), event_boxplot, width = 8, height = 6, dpi = 300)
ggsave(here("results/07_forest_plot.png"), forest_plot, width = 8, height = 6, dpi = 300)
ggsave(here("results/07_residual_plot.png"), residual_plot, width = 8, height = 6, dpi = 300)
ggsave(here("results/07_qq_plot.png"), qq_plot, width = 8, height = 6, dpi = 300)

