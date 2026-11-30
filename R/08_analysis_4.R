## ------------------------------------------------------------------------------------------------------------------------
library("tidyverse")
library("here")
library("broom")
library("PNWColors")


## ------------------------------------------------------------------------------------------------------------------------
stressEcho <- read_tsv(file = here("data/03_dat_aug.tsv"))


## ------------------------------------------------------------------------------------------------------------------------
hr_age_plot <- ggplot(data = stressEcho,
  mapping = aes(x = Age, y = `MaxHeartRate(bpm)`))+
  geom_abline(slope = -1, intercept = 220)+
  geom_point(colour = pnw_palette(name = "Starfish", n = 1))+
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  labs(x = "Age (years)",
       y = "Maximum heart rate (bpm)",
       title = "Maximum heart rate by age",
       subtitle = "solid line = predicted maximum (220 - age)")

ggsave(filename = here("results/08_maxhr_vs_age.png"),
       plot = hr_age_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg = "white")

hr_age_plot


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
       colour = "Sex",
       title = "Maximum heart rate by age, coloured by sex")

ggsave(filename = here("results/08_maxhr_vs_age_coloured_by_sex.png"),
       plot = hr_age_sex_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg = "white")

hr_age_sex_plot



## ------------------------------------------------------------------------------------------------------------------------
model_hr <- lm(`MaxHeartRate(bpm)` ~ Age + Gender + `DiabetesHistory`,
               data = stressEcho)

summary(model_hr)

model_hr_tidy <- broom::tidy(model_hr, conf.int = TRUE)

write_tsv(model_hr_tidy, here("results", "08_regression_coefficients.tsv"))


## ------------------------------------------------------------------------------------------------------------------------
stressEcho |> 
  count(target_hr)

event_group <- stressEcho |> 
  group_by(target_hr) |> 
  summarise(n = n(),
            events = sum(AnyEvent == "yes", na.rm = TRUE),
            event_rate = mean(AnyEvent == "yes", na.rm = TRUE))
event_group

# Order of groups: Not reached first, Reached second
# Difference = Not reached - Reached
target_test <- prop.test(x = event_group$events,
                         n = event_group$n)

target_test_tidy <- broom::tidy(target_test)
target_test_tidy

write_tsv(event_group, here("results", "08_event_group.tsv"))
write_tsv(target_test_tidy, here("results", "08_target_test_tidy.tsv"))

