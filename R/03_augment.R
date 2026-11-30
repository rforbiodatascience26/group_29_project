## ------------------------------------------------------------------------------------------------------------------------
library("tidyverse")
library("here")


## ------------------------------------------------------------------------------------------------------------------------
stressEcho <- read_tsv(file = here("data/02_dat_clean.tsv"))


## ------------------------------------------------------------------------------------------------------------------------
stressEcho <- stressEcho |>
  mutate(
    HypertensionHistory_bin = case_when(HypertensionHistory == "yes" ~ 1,
                                    HypertensionHistory == "no" ~ 0),
    DiabetesHistory_bin = case_when(DiabetesHistory == "yes" ~ 1,
                                DiabetesHistory == "no" ~ 0),
    MyocardialInfarctionHistory_bin = case_when(MyocardialInfarctionHistory == "yes" ~ 1,
                                            MyocardialInfarctionHistory == "no" ~ 0),
    AngioplastyHistory_bin = case_when(AngioplastyHistory == "yes" ~ 1,
                                   AngioplastyHistory == "no" ~ 0),
    BypassSurgeryHistory_bin = case_when(BypassSurgeryHistory == "yes" ~ 1,
                                     BypassSurgeryHistory == "no" ~ 0),
    SmokingHistory_bin = case_when(SmokingHistory == "non-smoker" ~ 0,
                               SmokingHistory == "heavy" ~ 1,
                               SmokingHistory == "moderate" ~ 1),
    any_event = case_when(AnyEvent == "yes" ~ 1,
                         AnyEvent == "no" ~ 0),
    posSE = case_when(PositiveStress == "yes" ~ 1,
                               PositiveStress == "no" ~ 0),
    restwma = case_when(WallMotionAbnormality == "yes" ~ 1,
                                      WallMotionAbnormality == "no" ~ 0),
    chestpain_bn = case_when(Chestpain == "yes" ~ 1,
                          Chestpain == "no" ~ 0),
    abnormal_ecg = if_else(as.character(ECGDiagnosis) %in% c("normal", "0"), 0, 1),
    target_hr = case_when(`MaxPredictedHeartRate(percent)` >= 85 ~ "Reached",
                          `MaxPredictedHeartRate(percent)` < 85 ~ "Not reached"),
    BurdenScore = HypertensionHistory_bin + DiabetesHistory_bin + 
      AngioplastyHistory_bin + BypassSurgeryHistory_bin + MyocardialInfarctionHistory_bin + SmokingHistory_bin,
    EF_change = `DobutamineEjectionFraction(percent)` - `CardiacEjectionFraction(percent)`,
    EF_response = case_when(
      EF_change > 0 ~ "Increased",
      EF_change < 0 ~ "Decreased",
      EF_change == 0 ~ "Unchanged")
  )


## ------------------------------------------------------------------------------------------------------------------------
write_tsv(x=stressEcho,
          file = here("data/03_dat_aug.tsv"))

