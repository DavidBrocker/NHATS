library(dplyr)

# Builds `panel_c`: `panel` (load_rounds.R) plus loneliness and social
# isolation constructs, lagged exposures, and within/between decompositions.
# Missing is propagated (NA), NOT treated as "no" -- datapeak.R coded missing
# as 0, which biases the composite toward "not isolated".
source("load_rounds.R")

pa_items <- c("pa_visit", "pa_relig", "pa_club", "pa_out")

panel_c <- panel |>
  mutate(
    # ---- Loneliness (WB1e): 1 = every day ... 5 = never ----------------
    lonely_bin  = if_else(lonely <= 2, 1L, 0L),                 # He et al.; NA stays NA
    lonely_freq = 6L - lonely,                                  # 1 never ... 5 every day

    # ---- Isolation domains --------------------------------------------
    lives_alone  = if_else(hhsize == 1, 1L, 0L),
    no_confidant = if_else(numconfidant == 0, 1L, 0L),
    n_np  = rowSums(across(all_of(pa_items), ~ .x == 2), na.rm = TRUE),
    n_obs = rowSums(!is.na(across(all_of(pa_items)))),
    # >= 2 of 4 not performed; NA if missing items leave it undetermined
    restricted = case_when(
      n_np >= 2                 ~ 1L,
      n_np + (4 - n_obs) >= 2   ~ NA_integer_,
      TRUE                      ~ 0L
    ),
    # He et al. as coded: three domains, range 0-3 (see index.qmd TODO)
    iso_score = lives_alone + no_confidant + restricted,
    iso_flag  = if_else(iso_score >= 2, 1L, 0L)
  ) |>
  select(-n_np, -n_obs)

# ---- Lagged exposures (t-1) and within/between terms -------------------
# Lag only counts if the person was interviewed in the immediately
# preceding round (no skipping across gaps).
exposures <- c("iso_score", "iso_flag", "lonely_bin", "lonely_freq")

lagged <- panel_c |>
  select(spid, round, all_of(exposures)) |>
  mutate(round = round + 1L) |>
  rename_with(~ paste0(.x, "_lag"), all_of(exposures))

panel_c <- panel_c |>
  left_join(lagged, by = c("spid", "round")) |>
  group_by(spid) |>
  mutate(across(
    all_of(exposures),
    list(between = ~ mean(.x, na.rm = TRUE)),    # person mean over observed rounds
    .names = "{.col}_between"
  )) |>
  ungroup() |>
  mutate(across(
    all_of(exposures),
    ~ get(paste0(cur_column(), "_lag")) - get(paste0(cur_column(), "_between")),
    .names = "{.col}_within_lag"
  )) |>
  mutate(across(ends_with("_between"), ~ if_else(is.nan(.x), NA_real_, .x)))
