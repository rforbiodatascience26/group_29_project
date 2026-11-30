## ------------------------------------------------------------------------------------------------------------------------
library("tidyverse")
library("broom") 
library("here") #to save the files in the corresponding places
library("PNWColors") #color palette used in the project


## ------------------------------------------------------------------------------------------------------------------------
stress_echo <- read_tsv(file = here("data/03_dat_aug.tsv"))
medical_history <- stress_echo |> 
  select(Age, Gender, BurdenScore, any_event, HypertensionHistory_bin,
         DiabetesHistory_bin, SmokingHistory_bin, MyocardialInfarctionHistory_bin,
         AngioplastyHistory_bin, BypassSurgeryHistory_bin)


## ------------------------------------------------------------------------------------------------------------------------
medical_history_long <- medical_history |> 
  pivot_longer(
    cols = c(HypertensionHistory_bin, DiabetesHistory_bin, AngioplastyHistory_bin,
             BypassSurgeryHistory_bin, MyocardialInfarctionHistory_bin, SmokingHistory_bin),
    names_to = "History",
    values_to = "HistoryStatus"
  ) |> 
  summarise(
    n = n(),
    events = sum(any_event),
    .by = c(History, HistoryStatus)
  ) |> 
  mutate(
    EventRate = (events/n)*100,
    HistoryStatus = case_when(
      HistoryStatus == 1 ~ "with",
      HistoryStatus == 0 ~ "without"
      
    )
  )

medical_history_long


## ------------------------------------------------------------------------------------------------------------------------
overall_rate <- medical_history |> 
  summarise(
    mean(any_event) * 100
  )

event_rates_plot <- ggplot(data=medical_history_long,
                                     aes(x = History,
                                         y = EventRate,
                                         fill = HistoryStatus)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = pull(overall_rate),
             linetype = "dashed") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 25,
                                   hjust = 1),
        plot.subtitle = element_text(hjust = 0.5),
        plot.title = element_text(hjust = 0.5)) +
  labs(x = "Medical history",
       y = "Event rate (%)", 
       title = "Event rates in patients with previous medical history",
       subtitle = "dashed line = overall rate (15.95%)",
       fill = "History Status"
       ) +
  scale_fill_manual(values = pnw_palette(name = "Starfish",
                                         n = 2))+
  scale_x_discrete(labels = c("AngioplastyHistory_bin" = "Angioplasty",
                              "BypassSurgeryHistory_bin" = "Bypass surgery",
                              "DiabetesHistory_bin" = "Diabetes",
                              "HypertensionHistory_bin" = "Hypertension", 
                              "MyocardialInfarctionHistory_bin" = "Myocardial infarction",
                              "SmokingHistory_bin" = "Smoking"))


ggsave(filename = here("results/05_event_rates_plot.png"),
       plot = event_rates_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg = "white")

event_rates_plot


## ------------------------------------------------------------------------------------------------------------------------
burden_data <- medical_history |>
  select(
    c(BurdenScore, HypertensionHistory_bin, DiabetesHistory_bin, AngioplastyHistory_bin,
      BypassSurgeryHistory_bin, MyocardialInfarctionHistory_bin, SmokingHistory_bin, any_event)
  ) |> 
  mutate(
    BurdenScore = ifelse(BurdenScore >= 4,
                           "4+",
                           as.character(BurdenScore))
  ) |> 
  summarise(
    n=n(),
    events = sum(any_event),
    .by = BurdenScore
  ) |> 
  mutate(
    EventRate = (events/n)*100,
  )

burden_data


## ------------------------------------------------------------------------------------------------------------------------
burden_plot <- ggplot(data=burden_data, aes(x = BurdenScore, y = EventRate)) +
  geom_col(fill=pnw_palette(name = "Starfish", n=1)) +
  geom_hline(yintercept = as.numeric(overall_rate), linetype = "dashed") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5)) +
  labs(x="History burden",
       y="Event rate (%)",
       title = "Event rates in patients with accumulative history",
       subtitle = "dashed line = overall rate (15.95%)")

ggsave(filename = here("results/05_burden_plot.png"),
       plot = burden_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg="white")

burden_plot


## ------------------------------------------------------------------------------------------------------------------------
model <- glm(data = medical_history, formula = any_event ~ Age + Gender + HypertensionHistory_bin + DiabetesHistory_bin + AngioplastyHistory_bin + BypassSurgeryHistory_bin + MyocardialInfarctionHistory_bin + SmokingHistory_bin,
      family = binomial)

forest_data <- model |>
  tidy(conf.int = TRUE,
       exponentiate = TRUE) |> 
  filter(term != "(Intercept)")


## ------------------------------------------------------------------------------------------------------------------------
forest_plot <- ggplot(forest_data, 
                     mapping = aes(x = estimate,
                                   y = fct_reorder(term, estimate))) +
  geom_vline(xintercept = 1, 
             linetype = "dashed") + 
  geom_errorbar(mapping = aes(xmin = conf.low,
                              xmax = conf.high),
                width = 0.2) +
  geom_point(size = 3) +
  scale_x_log10(breaks = c(0.5, 1, 2, 3, 4)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  scale_y_discrete(labels = c("AngioplastyHistory_bin" = "Angioplasty",
                              "BypassSurgeryHistory_bin" = "Bypass surgery",
                              "DiabetesHistory_bin" = "Diabetes",
                              "HypertensionHistory_bin" = "Hypertension", 
                              "MyocardialInfarctionHistory_bin" = "Myocardial infarction",
                              "SmokingHistory_bin" = "Smoking",
                              "Gendermale" = "Male (vs female)"))+
  labs(x = "Odds ratio (95% CI, log scale)",
       y=NULL, 
       title = "Adjusted odds ratios for a cardiac event within one year")

ggsave(filename = here("results/05_forest_plot.png"),
       plot = forest_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300, 
       bg = "white")

forest_plot
forest_data

