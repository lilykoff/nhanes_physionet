library(tidyverse)

options(timeout = 3600)  # the PhysioNet files are big
dir.create(here::here("data"), showWarnings = FALSE)

# ---- settings ----------------------------------------------------------------
# which people? sample 
# set.seed(1)
# ids = read_rds(here::here("data", "manuscript", "subj_df_include_mod.rds")) |>
#   distinct(SEQN) |>
#   pull(SEQN) |>
#   as.character() |>
#   sample(5)
# ids

ids = c("64450", "82149", "74639", "83249", "71342")

# directory with the 1440 files you made yourself (choiwear, kripkesleep, ...)
local_dir = here::here("data")

# ---- where each metric lives, and what type it is -----------------------------
base_url = "https://physionet.org/files/minute-level-step-count-nhanes/1.0.3/csv/"

# the 14 PhysioNet files; type: d = double, i = integer, l = logical, c = character
physionet_metrics = tribble(
  ~metric,        ~type,
  "AC",           "d",
  "log10AC",      "d",
  "PAXMTSM",      "d",
  "log10PAXMTSM", "d",
  "PAXPREDM",     "i",
  "PAXFLGSM",     "l",
  "troianowear",  "l",
  "actisteps",    "d",
  "adeptsteps",   "d",
  "oaksteps",     "d",
  "scrfsteps",    "d",
  "scsslsteps",   "d",
  "vsrevsteps",   "d",
  "vssteps",      "d"
)

# copies you already have under a different name
renamed = c(AC = "nhanes_AC.csv.xz",
            PAXMTSM = "nhanes_PAXMTSM.csv.xz",
            PAXPREDM = "nhanes_PAXPREDM.csv.xz",
            PAXFLGSM = "nhanes_flags.csv.xz",
            scsslsteps = "nhanes_steps.csv.xz")

get_physionet_path = function(m) {
  if (m %in% names(renamed) && file.exists(here::here("data", renamed[[m]]))) {
    return(here::here("data", renamed[[m]]))
  }
  f = here::here("data", paste0("nhanes_1440_", m, ".csv.xz"))
  if (!file.exists(f)) {
    download.file(paste0(base_url, "nhanes_1440_", m, ".csv.xz?download"), f, mode = "wb")
  }
  f
}

sources = bind_rows(
  physionet_metrics |> mutate(path = map_chr(metric, get_physionet_path)),
  # files you made yourself; any that don't exist are skipped with a warning
  tibble(metric = c("actinet", "choiwear", "kripkesleep", "sadehsleep"),
         type   = c("c", "l", "l", "l"),
         path   = file.path(local_dir, paste0("nhanes_1440_", metric, ".csv.xz")))
)

missing = sources |> filter(!file.exists(path))
if (nrow(missing) > 0) {
  warning("skipping (file not found): ", paste(missing$metric, collapse = ", "))
}
sources = sources |> filter(file.exists(path))

# ---- read one metric for our people, in long format ---------------------------
collector = function(type) {
  switch(type,
         d = col_double(),
         i = col_integer(),
         l = col_logical(),
         c = col_character())
}

read_metric = function(metric, type, path) {
  message("reading ", metric)
  wide = read_csv_chunked(
    path,
    callback = DataFrameCallback$new(function(x, pos) filter(x, SEQN %in% ids)),
    chunk_size = 5000,
    col_types = cols(SEQN = col_character(),
                     PAXDAYM = col_integer(),
                     PAXDAYWM = col_integer(),
                     .default = collector(type)),
    progress = FALSE
  )
  wide |>
    pivot_longer(starts_with("min_"),
                 names_to = "minute",
                 names_prefix = "min_",
                 names_transform = as.integer,
                 values_to = metric)
}

long_list = pmap(sources, \(metric, type, path) read_metric(metric, type, path))

# ---- one column per measure, one row per person / day / minute -----------------
all_long =
  reduce(long_list, full_join, by = c("SEQN", "PAXDAYM", "PAXDAYWM", "minute")) |>
  arrange(SEQN, PAXDAYM, minute)

# ---- checks ------------------------------------------------------------------
stopifnot(!anyDuplicated(all_long[c("SEQN", "PAXDAYM", "minute")]))
# every person-day should have all 1440 minutes
all_long |> count(SEQN, PAXDAYM) |> summarize(all_1440 = all(n == 1440))
all_long |> count(SEQN)                       # all 5 people present?
map_chr(all_long, \(x) class(x)[1])           # column types: numeric, integer, logical, character

write_csv(all_long, here::here("data", "nhanes_1440_all_metrics_5ids_long.csv"))