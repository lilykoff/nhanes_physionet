# aggregate ALLL PA data to minute level
library(dplyr)
library(tidyverse)
# Sys.setenv("SSQ_PARALLEL" = 0)
source(here::here("code/R/utils.R"))
source(here::here("code/R/helper_functions.R"))
library(readr)
library(future)
library(purrr)
library(data.table)
`%notin%` = Negate(`%in%`)
options(digits.secs = 3)
options(mc.cores = availableCores())

fold = NULL
rm(list = c("fold"))

df = readRDS(here::here("data", "raw", "all_filenames.rds"))
df = df %>%
  filter(version != "pax_y")
xdf = df
ids = unique(df$id)

force = FALSE

get_data_long = function(ID, remove_flags_nonwear = TRUE){
  idf = df %>% filter(id == ID)
  min_file = file.path(here::here("data", "summary_min", idf$version, paste0(idf$id, ".csv.gz")))
  if(file.exists(min_file)){
    x = readr::read_csv(min_file,
                        col_types = cols(PAXFLGSM = col_character(),
                                         SEQN = col_character(),
                                         PAXDAYM = col_integer(),
                                         PAXDAYWM = col_integer(),
                                         PAXPREDM = col_integer())) %>%
      select(any_of(c("SEQN", "PAXDAYM", "PAXDAYWM", "PAXPREDM", "PAXFLGSM", "time",
                      "PAXMTSM", "AC", "acti_steps", "vs_steps_15", "vs_revised_steps_15",
                      "oak_steps_80", "scssl_steps", "scrf_steps", "adept_steps"))) %>%
      rename("oak_steps" = all_of("oak_steps_80"),
             "vs_steps" = all_of("vs_steps_15"),
             "vsrev_steps" = all_of("vs_revised_steps_15")) %>%
      mutate(min = as.numeric(difftime(hms::as_hms(time), hms::as_hms("00:00:00"), units = "mins")) + 1,
             min = sprintf("%04d", min),
             log10AC = if_else(!is.na(AC), log10(1+AC), NA_real_),
             log10PAXMTSM = if_else(!is.na(PAXMTSM), log10(1+PAXMTSM), NA_real_),
             AC = round(AC, 4),
             log10PAXMTSM = round(log10PAXMTSM, 4),
             log10AC = round(log10AC, 4),
             PAXFLGSM = !is.na(PAXFLGSM)) %>%
      select(-time)
    
    if(remove_flags_nonwear){
      x = x %>% mutate(across(c(PAXMTSM, AC, log10AC, log10PAXMTSM,
                                acti_steps,
                                vs_steps,
                                vsrev_steps,
                                oak_steps,
                                scssl_steps,
                                contains("scrf"),
                                contains("adept")), ~if_else(PAXPREDM != 3 & !PAXFLGSM, .x, NA_real_)))
    }
    
    x
  }
}

if(!file.exists(here::here("data", "lily", "data", "data_1440", "v2", "nhanes_1440_PAXMTSM.csv.xz")) | force){
  plan(cluster)
  data_all = furrr::future_map_dfr(.f = get_data_long, .x = ids, remove_flags_nonwear = FALSE)
  vars = data_all %>% select(-c(SEQN, contains("PAXDAY"), min)) %>% colnames()
  for(var in vars){
    data_subset = data_all %>%
      select(SEQN, contains("PAXDAY"), min, all_of(var)) %>%
      pivot_wider(id_cols = c(SEQN, PAXDAYM, PAXDAYWM), names_from = min, values_from = all_of(var),
                  names_prefix = "min_",
                  names_sort = TRUE)
    varname = sub("_", "", var)
    readr::write_csv(data_subset, here::here("data", "lily", "data", "data_1440", "v2", paste0("nhanes_1440_", varname, ".csv.xz")))
    rm(data_subset)
  }
  rm(data_all)
  
}
