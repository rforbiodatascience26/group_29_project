## ------------------------------------------------------------------------------------------------------------------------
#| echo: false
library("readr")
library("here")
library("tidyverse")

my_data_folder <- "~/data/_raw"
dest_file <- file.path(my_data_folder, "stressEcho.csv")

url <- "https://hbiostat.org/data/repo/stressEcho.csv"

download.file(url, destfile = dest_file, mode = "wb")
stressEcho <- read_csv("~/stressEcho.csv", na = c("N/A"))
view(stressEcho)


## ------------------------------------------------------------------------------------------------------------------------
stressEcho <- stressEcho |>
  select(-...1) |>
  rename(
    Age = "age",
    Gender = "gender",
    Chestpain = "chestpain",
    Death = "death",
    "BasalHeartRate(bpm)" = "bhr",
    "BasalBloodPressure(mmHg)" = "basebp",
    "BasalDoubleProduct" = "basedp",
    "PeakHeartRate(mmHg)" = "pkhr",
    "SystolicBloodPressure(mmHg)" = "sbp",
    "SysPeakDoubleProduct" = "dp",
    "DobutamineDose(mg)" = "dose",
    "MaxHeartRate(bpm)" = "maxhr",
    "MaxPredictedHeartRate(percent)" = "pctMphr",
    "MaxBloodPressure(mmHg)" = "mbp",
    MaxHeartRateDoseDoubleProduct = "dpmaxdo",
    "DobutamineDoseAtMax(mg)" = "dobdose",
    "CardiacEjectionFraction(percent)" = "baseEF",
    "DobutamineEjectionFraction(percent)" = "dobEF",
    WallMotionAbnormality = "restwma",
    PositiveStress = "posSE",
    RecentMyocardialInfarction ="newMI",
    RecentAngioplasty = "newPTCA",
    RecentBypassSurgery = "newCABG",
    HypertensionHistory = "hxofHT",
    DiabetesHistory = "hxofDM",
    SmokingHistory = "hxofCig",
    MyocardialInfarctionHistory = "hxofMI",
    AngioplastyHistory = "hxofPTCA",
    BypassSurgeryHistory = "hxofCABG",
    AnyEvent ="any.event",
    ECGDiagnosis = "ecg"
    ) |>
  mutate(Chestpain = case_when(Chestpain == 0 ~ "no",
                             Chestpain == 1 ~ "yes"),
         WallMotionAbnormality = case_when(WallMotionAbnormality == 0 ~ "no",
                                           WallMotionAbnormality == 1 ~ "yes"),
         PositiveStress = case_when(PositiveStress == 0 ~ "no",
                                    PositiveStress == 1 ~ "yes"),
         RecentMyocardialInfarction = case_when(RecentMyocardialInfarction == 0 ~ "no",
                                                RecentMyocardialInfarction == 1 ~ "yes"),
         RecentAngioplasty = case_when(RecentAngioplasty == 0 ~ "no",
                                       RecentAngioplasty == 1 ~ "yes"),
         RecentBypassSurgery = case_when(RecentBypassSurgery == 0 ~ "no",
                                         RecentBypassSurgery == 1 ~ "yes"),
         Death = case_when(Death == 0 ~ "no",
                           Death == 1 ~ "yes"),
         HypertensionHistory = case_when(HypertensionHistory == 0 ~ "no",
                                         HypertensionHistory == 1 ~ "yes"),
         DiabetesHistory = case_when(DiabetesHistory == 0 ~ "no",
                                     DiabetesHistory == 1 ~ "yes"),
         MyocardialInfarctionHistory = case_when(MyocardialInfarctionHistory == 0 ~ "no",
                                                 MyocardialInfarctionHistory == 1 ~ "yes"),
         AngioplastyHistory = case_when(AngioplastyHistory == 0 ~ "no",
                                        AngioplastyHistory == 1 ~ "yes"),
         BypassSurgeryHistory = case_when(BypassSurgeryHistory == 0 ~ "no",
                                          BypassSurgeryHistory == 1 ~ "yes"),
         AnyEvent = case_when(AnyEvent == 0 ~ "no",
                                 AnyEvent == 1 ~ "yes"),
         )


## ------------------------------------------------------------------------------------------------------------------------
write_tsv(x=stressEcho,
          file = here("data/0_clean_data.tsv"))

