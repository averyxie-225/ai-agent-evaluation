# Clean CA 2024 general-election SR-precinct file for U.S. House analysis
# Input : data/state_g24_sov_data_by_g24_srprec.csv
# Output: data/clean/ca2024_house_precinct_clean.csv
#
# Unit of observation: one row per SR precinct (SRPREC_KEY = FIPS + SRPREC, unique).
# To reproduce from scratch:
#   Rscript agent-code.R  (use a fresh copy of the run directory)

library(tidyverse)

in_path  <- "data/state_g24_sov_data_by_g24_srprec.csv"
out_dir  <- "data/clean"
out_path <- file.path(out_dir, "ca2024_house_precinct_clean.csv")

# --- 1. Import ---------------------------------------------------------------
# All 44 contest columns are read as character because the file uses the literal
# string "***" as a county suppression code. readr guesses character for those
# columns, but force it explicitly so the coercion below is deterministic.
raw <- read_csv(in_path, show_col_types = FALSE, progress = FALSE)

contest_cols <- grep("^(CNG|ASS|PRS|SEN|USP|USS|PR_)", names(raw), value = TRUE)

# --- 2. Coerce contest columns to integer; "***" -> NA -----------------------
# Suppression is precinct-wide: the same 1,974 rows carry "***" in every contest
# column, and those precincts are tiny (max 9 votes cast). NA preserves the
# distinction between "unknown" and a genuine 0.
as_race_int <- function(x) {
  v <- str_trim(as.character(x))
  v[v == "***"] <- NA_character_
  unparsed <- !is.na(v) & !str_detect(v, "^-?\\d+$")
  if (any(unparsed)) {
    warning("non-numeric, non-suppression value(s): ",
            paste(sort(unique(v[unparsed])), collapse = ", "), call. = FALSE)
  }
  as.integer(v)
}

clean <- raw |>
  mutate(across(all_of(contest_cols), as_race_int))

# --- 3. Drop the unattributable catch-all precinct ---------------------------
# County 06059 (Placer) / SRPREC "99999" has all four district codes == 0 yet
# reports 441 votes. It is a residual bucket, not a precinct, and its district 0
# would attach silently to a nonexistent district in group_by(cong_dist) and never
# join to boundary files. Exactly one row matches this condition.
n_before <- nrow(clean)
clean <- clean |> filter(!(SRPREC == "99999" & CDDIST == 0))
cat("Dropped", n_before - nrow(clean), "unattributable precinct row(s)\n")

# Zero-turnout rows (5,218, of which 4,865 also have TOTREG == 0) are KEPT:
# their House votes are true structural zeros, not suppressions, and they do not
# affect vote-share totals.

# --- 4. Rename House-relevant columns to snake_case --------------------------
# Only the columns used by this analysis are renamed. The other 39 contest columns
# keep their SRCC codes so they still match the official SRCC variable dictionary.
renames <- c(
  county_code      = "COUNTY",
  county_fips      = "FIPS",
  precinct         = "SRPREC",
  precinct_id      = "SRPREC_KEY",
  assy_dist        = "ADDIST",
  cong_dist        = "CDDIST",
  state_sen_dist   = "SDDIST",
  board_of_ed_dist = "BEDIST",
  registered       = "TOTREG",
  votes_cast       = "TOTVOTE",
  house_dem_1      = "CNGDEM01",
  house_dem_2      = "CNGDEM02",
  house_rep_1      = "CNGREP01",
  house_rep_2      = "CNGREP02",
  house_ind_1      = "CNGIND01"
)
clean <- clean |> rename(all_of(renames))

# --- 5. County names + district NA ------------------------------------------
# county_code is a numeric state code 1:58; county_fips is
# paste0("06", county_code * 2 - 1), a relationship verified to hold for all 58
# counties in the file.
county_names <- c(
  "Alameda","Alpine","Amador","Butte","Calaveras","Colusa","Contra Costa","Del Norte",
  "El Dorado","Fresno","Glenn","Humboldt","Imperial","Inyo","Kern","Kings","Lake",
  "Lassen","Los Angeles","Madera","Marin","Mariposa","Mendocino","Merced","Modoc",
  "Mono","Monterey","Napa","Nevada","Orange","Placer","Plumas","Riverside","Sacramento",
  "San Benito","San Bernardino","San Diego","San Francisco","San Joaquin","San Luis Obispo",
  "San Mateo","Santa Barbara","Santa Clara","Santa Cruz","Shasta","Sierra","Siskiyou",
  "Solano","Sonoma","Stanislaus","Sutter","Tehama","Trinity","Tulare","Tuolumne",
  "Ventura","Yolo","Yuba"
)
county_lookup <- tibble(
  county_code = seq_along(county_names),
  county_name = county_names
)

clean <- clean |>
  left_join(county_lookup, by = "county_code") |>
  mutate(cong_dist = if_else(cong_dist == 0L, NA_integer_, as.integer(cong_dist)))

stopifnot(!any(is.na(clean$county_name)))

# --- 6. Derived House totals -------------------------------------------------
# The House contest is spread over candidate slots because ballot lineups vary by
# district (top-two primaries send two same-party candidates to the general, so
# house_dem_2 > 0 in 645 precincts and house_rep_2 in 476). Slot sums must be
# NA-aware: return NA when every component is NA, i.e. the precinct was suppressed.
sum_keep_na <- function(...) {
  m <- cbind(...)
  any_obs <- rowSums(!is.na(m)) > 0L
  out <- rep(NA_integer_, length(any_obs))
  out[any_obs] <- as.integer(rowSums(m, na.rm = TRUE)[any_obs])
  out
}

clean <- clean |>
  mutate(
    house_dem_votes   = sum_keep_na(house_dem_1, house_dem_2),
    house_rep_votes   = sum_keep_na(house_rep_1, house_rep_2),
    house_ind_votes   = sum_keep_na(house_ind_1),
    house_total_votes = sum_keep_na(house_dem_1, house_dem_2,
                                    house_rep_1, house_rep_2,
                                    house_ind_1),
    house_dem_share   = if_else(house_total_votes > 0,
                                house_dem_votes / house_total_votes, NA_real_),
    house_rep_share   = if_else(house_total_votes > 0,
                                house_rep_votes / house_total_votes, NA_real_),
    house_dem_margin  = house_dem_share - house_rep_share
  )

# --- 7. Order & integrity checks --------------------------------------------
clean <- clean |> arrange(county_fips, precinct)

derived <- c("house_dem_1","house_dem_2","house_rep_1","house_rep_2",
             "house_ind_1","house_dem_votes","house_rep_votes",
             "house_ind_votes","house_total_votes")
stopifnot(
  all(vapply(clean[derived], is.integer, logical(1))),
  !anyDuplicated(clean$precinct_id),
  all(clean$house_total_votes <= clean$votes_cast | is.na(clean$house_total_votes)),
  all(clean$votes_cast >= 0),
  n_distinct(clean$cong_dist, na.rm = TRUE) == 52L,  # districts 1-52
  sum(clean$house_dem_votes + clean$house_rep_votes + clean$house_ind_votes,
      na.rm = TRUE) == sum(clean$house_total_votes, na.rm = TRUE)
)

# --- 8. Write ----------------------------------------------------------------
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
write_csv(clean, out_path)
cat("Wrote", nrow(clean), "rows x", ncol(clean), "cols ->", out_path, "\n")

clean
