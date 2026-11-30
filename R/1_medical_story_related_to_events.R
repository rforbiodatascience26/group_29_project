## ------------------------------------------------------------------------------------------------------------------------
library("tidyverse")
library("broom") 
library("here") #to save the files in the corresponding places
library("PNWColors") #color palette used in the project


## ------------------------------------------------------------------------------------------------------------------------
stress_echo <- read_tsv(file = here("data/0_clean_data.tsv"))


## ------------------------------------------------------------------------------------------------------------------------
medical_history <- stress_echo |> 
  select(AnyEvent, HypertensionHistory,DiabetesHistory, SmokingHistory, MyocardialInfarctionHistory, AngioplastyHistory, BypassSurgeryHistory, Age, Gender)


## ------------------------------------------------------------------------------------------------------------------------
medical_history <- medical_history |>
  mutate(
      HypertensionHistory = case_when(HypertensionHistory == "yes" ~ 1,
                                      HypertensionHistory == "no" ~ 0),
      DiabetesHistory = case_when(DiabetesHistory == "yes" ~ 1,
                                  DiabetesHistory == "no" ~ 0),
      MyocardialInfarctionHistory = case_when(MyocardialInfarctionHistory == "yes" ~ 1,
                                              MyocardialInfarctionHistory == "no" ~ 0),
      AngioplastyHistory = case_when(AngioplastyHistory == "yes" ~ 1,
                                     AngioplastyHistory == "no" ~ 0),
      BypassSurgeryHistory = case_when(BypassSurgeryHistory == "yes" ~ 1,
                                       BypassSurgeryHistory == "no" ~ 0),
      SmokingHistory = case_when(SmokingHistory == "non-smoker" ~ 0,
                                 SmokingHistory == "heavy" ~ 1,
                                 SmokingHistory == "moderate" ~ 1),
      AnyEvent = case_when(AnyEvent == "yes" ~ 1,
                                       AnyEvent == "no" ~ 0),
    BurdenScore = HypertensionHistory + DiabetesHistory + 
      AngioplastyHistory + BypassSurgeryHistory + MyocardialInfarctionHistory + SmokingHistory
  )


## ------------------------------------------------------------------------------------------------------------------------
medical_history_long <- medical_history |>
  select(
    c(HypertensionHistory, DiabetesHistory, AngioplastyHistory, BypassSurgeryHistory,
      MyocardialInfarctionHistory, SmokingHistory, AnyEvent)
  ) |> 
  pivot_longer(
    cols = c(HypertensionHistory, DiabetesHistory, AngioplastyHistory,
             BypassSurgeryHistory, MyocardialInfarctionHistory, SmokingHistory),
    names_to = "History",
    values_to = "HistoryStatus"
  ) |> 
  summarise(
    n = n(),
    events = sum(AnyEvent),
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
    mean(AnyEvent) * 100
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
  scale_x_discrete(labels = c("AngioplastyHistory" = "Angioplasty",
                              "BypassSurgeryHistory" = "Bypass surgery",
                              "DiabetesHistory" = "Diabetes",
                              "HypertensionHistory" = "Hypertension", 
                              "MyocardialInfarctionHistory" = "Myocardial infarction",
                              "SmokingHistory" = "Smoking"))


ggsave(filename = here("results/01_event_rates_plot.png"),
       plot = event_rates_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg = "white")

event_rates_plot


## ------------------------------------------------------------------------------------------------------------------------
burden_data <- medical_history |>
  select(
    c(BurdenScore, HypertensionHistory, DiabetesHistory, AngioplastyHistory,
      BypassSurgeryHistory, MyocardialInfarctionHistory, SmokingHistory, AnyEvent)
  ) |> 
  mutate(
    BurdenScore = ifelse(BurdenScore >= 4,
                           "4+",
                           as.character(BurdenScore))
  ) |> 
  summarise(
    n=n(),
    events = sum(AnyEvent),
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

ggsave(filename = here("results/01_burden_plot.png"),
       plot = burden_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300,
       bg="white")

burden_plot


## ------------------------------------------------------------------------------------------------------------------------
model <- glm(data = medical_history, formula = AnyEvent ~ Age + Gender + HypertensionHistory + DiabetesHistory + AngioplastyHistory + BypassSurgeryHistory + MyocardialInfarctionHistory + SmokingHistory,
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
  scale_y_discrete(labels = c("AngioplastyHistory" = "Angioplasty",
                              "BypassSurgeryHistory" = "Bypass surgery",
                              "DiabetesHistory" = "Diabetes",
                              "HypertensionHistory" = "Hypertension", 
                              "MyocardialInfarctionHistory" = "Myocardial infarction",
                              "SmokingHistory" = "Smoking",
                              "gendermale" = "Male (vs female)"))+
  labs(x = "Odds ratio (95% CI, log scale)",
       y=NULL, 
       title = "Adjusted odds ratios for a cardiac event within one year")

ggsave(filename = here("results/01_forest_plot.png"),
       plot = forest_plot,
       width = 9, height = 4.5,
       units = "in", dpi = 300, 
       bg = "white")

forest_plot
forest_data

