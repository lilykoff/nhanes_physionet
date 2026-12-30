## update MIMS 1440 
library(tidyverse)
library(lubridate)
library(dplyr)
library(readr)
library(future)
library(furrr)

## run in nhanes_80hz hpc file 
mims_file = read_csv(here::here("data/lily/data/data_1440", "v2", "nhanes_1440_PAXMTSM.csv.xz"))

mims_edit = mims_file |> 
  mutate(across(starts_with("min"), ~if_else(.x < 0, NA_real_, .x)))

## check
mims_mat = mims_file[, 4:1443] |> as.matrix()
sum(mims_mat < 0, na.rm = TRUE)

mims_mat = mims_edit[, 4:1443] |> as.matrix()
sum(mims_mat < 0, na.rm = TRUE)

write_csv(mims_edit, here::here("data/lily/data/data_1440", "v5", "nhanes_1440_PAXMTSM.csv.xz"))
haven::write_xpt(mims_edit, here::here("data/lily/data/data_1440", "v5", "nhanes_1440_PAXMTSM.xpt"))
