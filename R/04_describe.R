## ------------------------------------------------------------------------------------------------------------------------
library("tidyverse")
library("here")


## ------------------------------------------------------------------------------------------------------------------------
new <- read_tsv(file = here("data/03_dat_aug.tsv"))
new |>
  group_by(Gender == 'male') |>
  summarize(mean(Age),
            min(Age),
            max(Age))


## ------------------------------------------------------------------------------------------------------------------------
new |>
  count(SmokingHistory)
new |>
  count(HypertensionHistory)
new |>
  count(DiabetesHistory)
new |>
  count(MyocardialInfarctionHistory)
new |>
  count(AngioplastyHistory)
new |>
  count(BypassSurgeryHistory)


## ------------------------------------------------------------------------------------------------------------------------
new |>
  count(PositiveStress)
new |>
  count(WallMotionAbnormality)
new |>
  count(Chestpain)
new |>
  count(ECGDiagnosis)


## ------------------------------------------------------------------------------------------------------------------------
new |>
  count(EF_response)


## ------------------------------------------------------------------------------------------------------------------------
nrow(new)


## ------------------------------------------------------------------------------------------------------------------------
new |>
  count(AnyEvent)


## ------------------------------------------------------------------------------------------------------------------------
event_rate <- new |> 
  pull(any_event) |> 
  mean()
event_rate


## ------------------------------------------------------------------------------------------------------------------------
# summary statistics
new |>
  summarise(
    Number_of_patients = n(),
    Mean_change = mean(EF_change, na.rm = TRUE),
    Median_change = median(EF_change, na.rm = TRUE),
    SD_change = sd(EF_change, na.rm = TRUE),
    Minimum = min(EF_change, na.rm = TRUE),
    Maximum = max(EF_change, na.rm = TRUE)
  )


## ------------------------------------------------------------------------------------------------------------------------
summary_gender <- new |> 
  group_by(Gender) |> 
  summarise(n = n(),
            mean_maxhr = mean(`MaxHeartRate(bpm)`, na.rm = TRUE),
            sd_maxhr = sd(`MaxHeartRate(bpm)`, na.rm = TRUE),
            mean_pctMphr = mean(`MaxPredictedHeartRate(percent)`, na.rm = TRUE),
            sd_pctMphr = sd(`MaxPredictedHeartRate(percent)`, na.rm = TRUE))

summary_diabetes <- new |> 
  group_by(`DiabetesHistory`) |> 
  summarise(n = n(),
            mean_maxhr = mean(`MaxHeartRate(bpm)`, na.rm = TRUE),
            sd_maxhr = sd(`MaxHeartRate(bpm)`, na.rm = TRUE),
            mean_pctMphr = mean(`MaxPredictedHeartRate(percent)`, na.rm = TRUE),
            sd_pctMphr = sd(`MaxPredictedHeartRate(percent)`, na.rm = TRUE))


summary_hypertension <-new |> 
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


