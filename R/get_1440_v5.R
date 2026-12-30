
library(tidyverse)
library(lubridate)
library(dplyr)
library(readr)
library(future)
library(furrr)

options(digits.secs = 3)
source(here::here("code/R/utils.R"))
source(here::here("code/R/helper_functions.R"))
options(mc.cores = availableCores())
fold = NULL
force = FALSE
rm(list = c("fold"))
dir.create(here::here("data/lily/data/data_1440/v5"), showWarnings = FALSE)
get_wide = function(df, cn) {
  df %>% 
    select(SEQN, PAXDAYM, PAXDAYWM, minute, value = all_of(cn)) %>%
    mutate(min = as.numeric(difftime(
      hms::as_hms(minute), hms::as_hms("00:00:00"), units = "mins"
    )) + 1,
    min = sprintf("%04d", min)) %>%
    select(-minute) %>%
    arrange(SEQN, PAXDAYM) %>%
    pivot_wider(names_from = min,
                values_from = value,
                names_prefix = "min_",
                names_sort = TRUE) %>%
    mutate(across(c(SEQN, PAXDAYM, PAXDAYWM), ~as.integer(.x)))
}


df = readRDS(here::here("data", "raw", "all_filenames.rds"))
vars = tibble(v = c("choiwear", "troianowear", "kripkesleep", "sadehsleep", "actinet")) %>% 
  mutate(path_csv = here::here("data", "lily", "data", "data_1440", "v5", glue::glue("nhanes_1440_{v}.csv.xz")),
         path_xpt = here::here("data", "lily", "data", "data_1440", "v5", glue::glue("nhanes_1440_{v}.xpt")))
# ifold = 1
ifold = get_fold()

var_temp = vars$v[ifold]
out_csv = vars$path_csv[ifold]
out_xpt = vars$path_xpt[ifold]


ids = unique(df$id)


# subj = ids[1]
# var = var_temp
get_subj_data = function(subj, var){
  try({
    idf = df %>%
      filter(id == subj)
    
    min_file = read_csv(here::here("data", "summary_min", idf$version, paste0(idf$id, ".csv.gz")),
                        col_types = cols(SEQN = col_character(),
                                         PAXDAYM = col_integer(),
                                         PAXDAYWM = col_integer())) %>%
      select(SEQN, PAXDAYM, PAXDAYWM, minute)
    
    if (grepl("wear", var)) {
      wt = read_csv(here::here("data", "nonwear_ac60", idf$version, paste0(idf$id, ".csv.gz"))) %>%
        mutate(minute = floor_date(HEADER_TIMESTAMP, unit = "mins")) %>%
        select(-HEADER_TIMESTAMP)
      wt_min = min_file %>%
        left_join(wt, by = join_by(minute))
      if (var == "choiwear") {
        wide = get_wide(wt_min, "choi_wear")
      } else if (var == "troianowear") {
        wide = get_wide(wt_min, "troiano_wear")
      } 
      rm(wt, wt_min)
    } else if (grepl("sleep", var)) {
      sleep = read_csv(here::here("data", "sleep_ac60", idf$version, paste0(idf$id, ".csv.gz"))) %>%
        mutate(minute = floor_date(HEADER_TIMESTAMP, unit = "mins")) %>%
        select(-HEADER_TIMESTAMP)
      sleep_min =
        min_file %>%
        left_join(sleep, by = join_by(minute)) %>%
        mutate(across(contains("sleep"),
                      ~case_when(.x == "S" ~ TRUE,
                                 .x == "W" ~ FALSE,
                                 .default = NA)))
      if (var == "kripkesleep") {
        wide = get_wide(sleep_min, "cole_kripke_sleep")
      } else if (var == "sadehsleep") {
        wide = get_wide(sleep_min, "sadeh_sleep")
      }
      rm(sleep, sleep_min)
    } else if (var == "actinet") {
      actinet = read_csv(here::here("data", "actinet", idf$version, paste0(idf$id, ".csv.gz"))) %>% 
        janitor::clean_names() %>% 
        mutate(actinet_pred = case_when(
          light == 1 ~ "light",
          sedentary == 1 ~ "sed",
          moderate_vigorous == 1 ~ "mv",
          sleep == 1 ~ "sleep"
        ))
      
      # summarize at the minute level 
      actinet = 
        actinet %>%
        mutate(minute = lubridate::floor_date(time, unit = "minutes")) %>%
        group_by(minute) %>%
        summarise(
          n_valid     = sum(!is.na(actinet_pred)),
          n_labels    = n_distinct(actinet_pred, na.rm = TRUE),
          disagree    = n_labels > 1,
          actinet_min = first(na.omit(actinet_pred)),  # first window wins on a tie
          .groups = "drop"
        ) %>% 
        select(minute, actinet_min)
      
      actinet_min =
        min_file %>%
        left_join(actinet, by = join_by(minute))
      wide = get_wide(actinet_min, "actinet_min")
    }
    rm(min_file)
    wide
  })
}

if (!file.exists(out_csv) || force) {
  plan(multisession, workers = parallelly::availableCores() - 1)
  data_all = furrr::future_map(.f = get_subj_data, .x = ids, var = var_temp)
  n_fail = sum(map_lgl(data_all, ~inherits(.x, "try-error")))
  message(var_temp, ": ", n_fail, " of ", length(ids), " subjects failed")
  
  data_all = keep(data_all, ~!inherits(.x, "try-error")) %>% bind_rows()
  readr::write_csv(data_all, out_csv)
  haven::write_xpt(data_all, out_xpt)
  plan(sequential)
}