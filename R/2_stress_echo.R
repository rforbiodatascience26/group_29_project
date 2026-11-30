## ------------------------------------------------------------------------------------------------------------------------
#| echo: false
library(dplyr)
library(ggplot2)
library(PNWColors)


## ------------------------------------------------------------------------------------------------------------------------
new <- stressEcho |>
  select(AnyEvent, PositiveStress, ECGDiagnosis, WallMotionAbnormality, Chestpain,
         HypertensionHistory, DiabetesHistory, SmokingHistory, MyocardialInfarctionHistory,
         AngioplastyHistory,BypassSurgeryHistory) |>
  mutate(
    any_event = if_else(AnyEvent == "yes", 1, 0),
    posSE = if_else(PositiveStress == "yes", 1, 0),
    restwma = if_else(WallMotionAbnormality == "yes", 1, 0),
    chestpain_bn = if_else(Chestpain == "yes", 1, 0),
    abnormal_ecg = if_else(as.character(ECGDiagnosis) %in% c("normal", "0"), 0, 1)
  )

new

stressEcho |> count(ECGDiagnosis)



## ------------------------------------------------------------------------------------------------------------------------
stressEcho |> count(SmokingHistory)


## ------------------------------------------------------------------------------------------------------------------------
metrics_table <- new |>
  select(any_event, posSE, abnormal_ecg, restwma, chestpain_bn) |>
  pivot_longer(
    cols = c(posSE, abnormal_ecg, restwma, chestpain_bn),
    names_to = "test",
    values_to = "test_pos"
  ) |>
  count(test, test_pos, any_event) |>
  group_by(test) |>
  summarise(
    TP = sum(n[test_pos == 1 & any_event == 1]),
    FP = sum(n[test_pos == 1 & any_event == 0]),
    FN = sum(n[test_pos == 0 & any_event == 1]),
    TN = sum(n[test_pos == 0 & any_event == 0]),
    Sensitivity = TP / (TP + FN),
    Specificity = TN / (TN + FP),
    PPV         = TP / (TP + FP),
    NPV         = TN / (TN + FN),
    .groups = "drop"
  ) |>
  mutate(
    test = recode(
      test,
      posSE        = "Positive Stress Echo",
      abnormal_ecg = "Abnormal ECG",
      restwma      = "Resting WMA",
      chestpain_bn = "Chest Pain"
    )
  )

print(metrics_table)



## ------------------------------------------------------------------------------------------------------------------------
pal <- pnw_palette("Starfish", 4)

cm <- new |>
  count(posSE, any_event) |>
  mutate(
    test_result = factor(if_else(posSE == 1, "Positive", "Negative"),
                         levels = c("Positive", "Negative")),
    outcome     = factor(if_else(any_event == 1, "Event", "No event"),
                         levels = c("Event", "No event")),
    cell = case_when(
      posSE == 1 & any_event == 1 ~ "True positive",
      posSE == 1 & any_event == 0 ~ "False positive",
      posSE == 0 & any_event == 1 ~ "False negative",
      TRUE                        ~ "True negative"
    ),
    correct = posSE == any_event
  )

ggplot(cm, aes(x = outcome, y = test_result, fill = correct)) +
  geom_tile(color = "white", linewidth = 3, alpha = 0.7) +
  geom_text(aes(label = paste0(n, "\n", cell)), size = 6, lineheight = 0.9) +
  scale_fill_manual(values = c(`TRUE` = pal[4], `FALSE` = pal[1])) +
  scale_y_discrete(limits = rev) +          # puts "Positive" on top
  labs(
    title = "Stress echo vs. actual cardiac events",
    x = "Actual event",
    y = "Stress echo result"
  ) +
  theme_minimal(base_size = 16) +
  theme(legend.position = "none", panel.grid = element_blank())
ggsave(filename = here("results/02_matrix.png"))


## ------------------------------------------------------------------------------------------------------------------------
nrow(new)


## ------------------------------------------------------------------------------------------------------------------------
new |>
  count(any_event)


## ------------------------------------------------------------------------------------------------------------------------
89 / 558


## ------------------------------------------------------------------------------------------------------------------------
event_rate <- mean(new$any_event)
event_rate


## ------------------------------------------------------------------------------------------------------------------------
pse <- metrics_table |>
  filter(test == "Positive Stress Echo") |>
  pivot_longer(c(Sensitivity, Specificity, PPV, NPV),
               names_to = "metric", values_to = "value") |>
  mutate(metric = factor(metric, levels = c("Sensitivity", "Specificity", "PPV", "NPV")))


## ------------------------------------------------------------------------------------------------------------------------
ggplot(pse, aes(x = metric, y = value, fill = metric)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = scales::percent(value, accuracy = 1)),
            vjust = -0.5, size = 6) +
  scale_x_discrete(labels = c(
    Sensitivity = "Sensitivity\n(TP / (TP + FN))",
    Specificity = "Specificity\n(TN / (TN + FP))",
    PPV         = "PPV\n(TP / (TP + FP))",
    NPV         = "NPV\n(TN / (TN + FN)))"
  )) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1.1),
                     breaks = seq(0, 1, 0.25)) +
  scale_fill_manual(values = pnw_palette("Starfish", 4)) +
  labs(
    title = "How well does a stress echo predict cardiac events?",
    subtitle = paste0("Overall event rate: 16%",
                      " (n = ", nrow(new), ")"),
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 15) +
  theme(legend.position = "none",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())
ggsave(filename = here("results/02_barplot.png"))


## ------------------------------------------------------------------------------------------------------------------------
# Logistic regression
mod_logit <- glm(any_event ~ posSE, data = new, family = binomial)

exp(coef(mod_logit))      # odds ratio for posSE
exp(confint(mod_logit))   # 95% confidence interval
summary(mod_logit)$coefficients  # p-value is in the posSE row

