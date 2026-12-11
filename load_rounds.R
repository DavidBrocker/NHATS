library(haven)
library(dplyr)
library(purrr)

# Load SP files for Rounds 11-15 from "NHATS Rounds/" and build a long
# person-round panel of the loneliness / isolation / cognition variables.
# Round 15 is a BETA release -- flag it before using in final analyses.

rounds_dir <- "NHATS Rounds"

sp_files <- c(
  `11` = "NHATS_R11_Final_Release_SAS_V3/NHATS_Round_11_SP_File_V2.sas7bdat",
  `12` = "NHATS_R12_Final_Release_SAS_V4/NHATS_Round_12_SP_File_V3.sas7bdat",
  `13` = "NHATS_R13_Final_Release_SAS_V3/NHATS_Round_13_SP_File_V3.sas7bdat",
  `14` = "NHATS_R14_Final_Release_SAS_V2/NHATS_Round_14_SP_File_V2.sas7bdat",
  `15` = "NHATS_R15_Beta_Release_SAS/NHATS_Round_15B_SP_File.sas7bdat"
)

# Variable stems: the two-digit round number is inserted after the prefix.
stems <- c(
  lonely       = "wb%soffelche5",
  hhsize       = "hh%sdhshldnum",
  numconfidant = "sn%sdnumsn",
  pa_visit     = "pa%svistfrfam",
  pa_relig     = "pa%sattrelser",
  pa_club      = "pa%sclbmtgrac",
  pa_out       = "pa%soutfrenjy",
  noonetalk    = "fl%snoonetalk",
  wordimm      = "cg%sdwrdimmrc",
  worddly      = "cg%sdwrddlyrc",
  wgt          = "w%sanfinwgt0"
)

read_round <- function(r) {
  d <- read_sas(file.path(rounds_dir, sp_files[[r]]))
  vars <- setNames(sprintf(stems, r), names(stems))
  d |>
    select(spid, resid = all_of(paste0("r", r, "dresid")), all_of(vars)) |>
    mutate(round = as.integer(r), .after = spid)
}

panel_raw <- map(names(sp_files), read_round) |>
  list_rbind() |>
  mutate(across(-c(spid, round), zap_labels))

# Check (before filtering): interviewed counts should be
# 11=3085, 12=5512, 13=7519, 14=6488, 15=5782
panel_raw |> count(round, resid) |> filter(resid == 1)

# Analysis-ready panel: one row per interviewed person-round, R11-15.
#  - resid == 1 keeps interviewed SPs only (others are -1 inapplicable)
#  - NHATS missing codes (-1/-2/-3/-7/-8/-9) -> NA. -2/-3 on recall = proxy,
#    -7 = refused. All substantive values on these variables are >= 0.
#  - noonetalk is a flag: 1 = yes, -1 = not flagged, so -1 -> 0 (not NA)
#  - time = rounds since R11 (intercept = R11)
#  - R15 is BETA: filter with round <= 14 for the primary analysis
panel <- panel_raw |>
  filter(resid == 1) |>
  mutate(
    across(c(lonely, hhsize, numconfidant, starts_with("pa_"),
             wordimm, worddly),
           ~ if_else(.x < 0, NA, .x)),
    noonetalk = if_else(noonetalk == 1, 1, 0, missing = 0),
    time = round - 11L
  )
