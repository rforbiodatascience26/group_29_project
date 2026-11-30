## ------------------------------------------------------------------------------------------------------------------------
library("here")
library("tidyverse")


## ------------------------------------------------------------------------------------------------------------------------
#| echo: false
dest_file <- here("data/_raw/stressEcho.csv")

url <- "https://hbiostat.org/data/repo/stressEcho.csv"

download.file(url, destfile = dest_file, mode = "wb")
stressEcho <- read_csv(dest_file, na = c("N/A"))
write_tsv(x=stressEcho,
          file = here("data/01_dat_load.tsv"))

