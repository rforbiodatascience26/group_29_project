## ------------------------------------------------------------------------------------------------------------------------
library(tidyverse)
library(here)
library(broom)
library(PNWColors)

stressEcho <- read_tsv(here("data", "0_clean_data.tsv"), na = c("N/A"))

head(stressEcho)


## ------------------------------------------------------------------------------------------------------------------------
hr_age_plot <- ggplot((data = stressEcho),
  mapping = aes(x = Age, y = `MaxHeartRate(bpm)`))+
  geom_abline(slope = -1, intercept = 220)+
  geom_point(colour = pnw_palette(name = "Starfish", n = 1))+
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(x = "Age (years)",
       y = "Maximum heart rate (bpm)",
       title = "Maximum heart rate by age",
       subtitle = "solid line = predicted maximum (220 - age)")

ggsave(filename = here("results/04_maxhr_vs_age.png"),
       plot = hr_age_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg = "white")

hr_age_plot


## ------------------------------------------------------------------------------------------------------------------------
summary_gender <- stressEcho |> 
  group_by(Gender) |> 
  summarise(n = n(),
            mean_maxhr = mean(`MaxHeartRate(bpm)`, na.rm = TRUE),
            sd_maxhr = sd(`MaxHeartRate(bpm)`, na.rm = TRUE),
            mean_pctMphr = mean(`MaxPredictedHeartRate(percent)`, na.rm = TRUE),
            sd_pctMphr = sd(`MaxPredictedHeartRate(percent)`, na.rm = TRUE))

summary_diabetes <- stressEcho |> 
  group_by(`DiabetesHistory`) |> 
  summarise(n = n(),
            mean_maxhr = mean(`MaxHeartRate(bpm)`, na.rm = TRUE),
            sd_maxhr = sd(`MaxHeartRate(bpm)`, na.rm = TRUE),
            mean_pctMphr = mean(`MaxPredictedHeartRate(percent)`, na.rm = TRUE),
            sd_pctMphr = sd(`MaxPredictedHeartRate(percent)`, na.rm = TRUE))


summary_hypertension <-stressEcho |> 
  group_by(`HypertensionHistory`) |> 
  summarise(n = n(),
            mean_maxhr = mean(`MaxHeartRate(bpm)`, na.rm = TRUE),
            sd_maxhr = sd(`MaxHeartRate(bpm)`, na.rm = TRUE),
            mean_pctMphr = mean(`MaxPredictedHeartRate(percent)`, na.rm = TRUE),
            sd_pctMphr = sd(`MaxPredictedHeartRate(percent)`, na.rm = TRUE))       

write_tsv(summary_gender, here("results", "04_summary_gender.tsv"))
write_tsv(summary_diabetes, here("results", "04_summary_diabetes.tsv"))
write_tsv(summary_hypertension, here("results", "04_summary_hypertension.tsv"))

summary_gender
summary_diabetes
summary_hypertension



## ------------------------------------------------------------------------------------------------------------------------
hr_age_sex_plot <- ggplot(data = stressEcho,
       aes(x = Age, y = `MaxHeartRate(bpm)`, colour = Gender)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  scale_colour_manual(values = pnw_palette(name = "Starfish", n = 2)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(x = "Age (years)",
       y = "Maximum heart rate (bpm)",
       colour = 'Sex',
       title = "Maximum heart rate by age, coloured by sex")

ggsave(filename = here("results/04_maxhr_vs_age_coloured_by_sex.png"),
       plot = hr_age_sex_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg = "white")

hr_age_sex_plot



## ------------------------------------------------------------------------------------------------------------------------
model_hr <- lm(`MaxHeartRate(bpm)` ~ Age + Gender + `DiabetesHistory`, data = stressEcho)
summary(model_hr)

model_hr_tidy <- broom::tidy(model_hr, conf.int = TRUE)

write_tsv(model_hr_tidy, here("results", "04_regression_coefficients.tsv"))


## ------------------------------------------------------------------------------------------------------------------------
stressEcho <- stressEcho |> 
  mutate(target_hr = case_when(`MaxPredictedHeartRate(percent)` >= 85 ~ 'Reached',
                             `MaxPredictedHeartRate(percent)` < 85 ~ 'Not reached'))

stressEcho |> 
  count(target_hr)

event_group <- stressEcho |> 
  group_by(target_hr) |> 
  summarise(n = n(),
            events = sum(AnyEvent == 'yes', na.rm = TRUE),
            event_rate = mean(AnyEvent == 'yes', na.rm = TRUE))
event_group

# Order of groups: Not reached first, Reached second
# Difference = Not reached - Reached
target_test <- prop.test(x = event_group$events,
                         n = event_group$n)

target_test_tidy <- broom::tidy(target_test)
target_test_tidy

write_tsv(event_group, here("results", "04_event_group.tsv"))
write_tsv(target_test_tidy, here("results", "04_target_test_tidy.tsv"))

