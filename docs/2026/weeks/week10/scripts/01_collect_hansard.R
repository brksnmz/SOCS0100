# =============================================================================
# SOCS0100 Week 10 -- Step 1: Collect parliamentary speeches from Hansard
# -----------------------------------------------------------------------------
# Research question: How do British MPs frame the housing crisis?
#
# This script reuses what you learned in Week 9 (APIs) with the modern httr2
# package:
#   1. search the Hansard API for spoken House of Commons contributions that
#      mention "housing" (9 July 2024 - 30 November 2026);
#   2. keep contributions made in debates ABOUT housing (debate titles);
#   3. look up each MP's party ON THE DATE OF THE SPEECH (Members API);
#   4. draw a party-stratified random sample for annotation.
#
# Offline? Every API response is stored in data/api_cache/, so this script
# runs without internet access when options(w10.mode = "cache").
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(httr2, jsonlite, tidyverse, openssl)

source(if (file.exists("scripts/functions.R")) "scripts/functions.R" else
  "2026/weeks/week10/scripts/functions.R")

start_date <- "2024-07-09" # first sitting day of the 2024 Parliament
end_date <- "2026-11-30"

# ---- 1. Search Hansard ------------------------------------------------------
# Why not search for the phrase "housing crisis"? Because the phrase itself is
# a frame: governing-party MPs use it far more than opposition MPs (see the
# check at the end of this script). Sampling on the outcome would bias the
# party comparison. We therefore search more broadly and filter by debate.
raw <- get_hansard_contributions(
  term = "housing",
  start_date = start_date,
  end_date = end_date,
  house = "Commons",
  max_results = 10000
)

# ---- 2. Keep contributions made in housing debates --------------------------
housing_debate <- regex(
  "\\bhousing\\b|\\bhomes?\\b|homeless|house ?building|\\bplanning\\b|\\brent(ers|ing|al)?\\b|tenan|landlord|leasehold|new towns|green belt|grey belt",
  ignore_case = TRUE
)

in_debates <- raw |>
  filter(str_detect(debate_title, housing_debate)) |>
  mutate(n_words = str_count(text, "\\S+"))

# ---- 3. Party at the time of the speech -------------------------------------
# AttributedTo sometimes contains the party, e.g. "John Milne (Horsham) (LD)",
# but not for ministers. The Members API gives full party histories, so we can
# use the party an MP belonged to on the day they spoke (MPs do switch!).
member_ids <- in_debates |>
  filter(!is.na(member_id), member_id > 0) |>
  distinct(member_id) |>
  pull(member_id)

affiliations <- map(member_ids, get_member_affiliations,
                    .progress = "Members API") |>
  list_rbind()

corpus <- in_debates |>
  mutate(
    party_full = map2_chr(member_id, sitting_date,
                          \(id, d) party_on_date(affiliations, id, d)),
    party = collapse_party(party_full),
    says_housing_crisis = str_detect(str_to_lower(text), "housing crisis")
  ) |>
  filter(!is.na(party), !str_detect(party_full, "Speaker"))

# ---- 4. Sampling decisions (write them down!) --------------------------------
# * Drop contributions that contain other speakers' words (e.g. witnesses in
#   committee evidence sessions): they are not the MP's own framing.
# * Drop very short interventions (< 40 words): they rarely express a frame.
# * Drop very long speeches (> 600 words) so that the prompt fits comfortably
#   into a small model's context window (a real limitation of local models).
# * Stratify by party: at most 50 speeches per party group, so that small
#   parties are not swamped by the governing party.
eligible <- corpus |>
  filter(!other_speakers, between(n_words, 40, 600))

set.seed(10)
speeches <- eligible |>
  group_by(party) |>
  slice_sample(n = 50) |>
  ungroup() |>
  arrange(sitting_date, contribution_id) |>
  mutate(id = sprintf("HC%03d", row_number())) |>
  select(id, contribution_id, sitting_date, member_id, member_name,
         party, party_full, debate_title, n_words, says_housing_crisis, text)

# ---- 5. Save -------------------------------------------------------------------
write_csv(speeches, w10_path("data", "speeches.csv"))
write_csv(affiliations, w10_path("data", "member_affiliations.csv"))

# Descriptive counts for the whole sampling frame (used in the lecture)
corpus_counts <- corpus |>
  group_by(party) |>
  summarise(
    contributions = n(),
    eligible = sum(!other_speakers & between(n_words, 40, 600)),
    say_housing_crisis = sum(says_housing_crisis),
    share_housing_crisis = mean(says_housing_crisis),
    .groups = "drop"
  ) |>
  mutate(sampled = map_int(party, \(p) sum(speeches$party == p))) |>
  arrange(desc(contributions))
write_csv(corpus_counts, w10_path("data", "corpus_counts.csv"))

print(corpus_counts)
message("Retrieved ", nrow(raw), " contributions; ", nrow(corpus),
        " in housing debates; sampled ", nrow(speeches), " for annotation.")
