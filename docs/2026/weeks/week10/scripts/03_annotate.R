# =============================================================================
# SOCS0100 Week 10 -- Step 3: Automate annotation across many speeches (purrr)
# -----------------------------------------------------------------------------
# We apply the SAME validated classifier to every sampled speech. One function
# + purrr::map = a reproducible annotation pipeline (Week 4 all over again).
#
# Live run time: roughly 5-20 seconds per speech on a laptop CPU with a 3B
# model. options(w10.mode = "cache") replays the stored answers instantly.
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(httr2, jsonlite, tidyverse, openssl)

source(if (file.exists("scripts/functions.R")) "scripts/functions.R" else
  "2026/weeks/week10/scripts/functions.R")

speeches <- read_csv(w10_path("data", "speeches.csv"), show_col_types = FALSE)
codebook <- read_codebook()
examples <- read_csv(w10_path("data", "fewshot_examples.csv"), show_col_types = FALSE)

# ---- 1. Annotation settings: record them, they are part of your method --------
settings <- list(
  model = w10_model(),   # open-weight model served by Ollama
  temperature = 0,       # least random setting
  seed = 42              # fixed seed
)

# ---- 2. Run the pipeline for two prompt designs --------------------------------
# zero-shot with codebook: the obvious first attempt
# few-shot with codebook:  codebook + annotated examples (see step 5)
annotate <- function(condition) {
  classify_speeches(
    speeches, codebook,
    condition = condition,
    examples = examples,
    model = settings$model,
    temperature = settings$temperature,
    seed = settings$seed
  )
}

annotations <- map(c("zs_codebook", "fs_codebook"), annotate) |>
  list_rbind() |>
  left_join(speeches |> select(id, party, member_name, sitting_date), by = "id")

# ---- 3. Quality checks before any analysis ---------------------------------------
quality <- annotations |>
  group_by(condition) |>
  summarise(
    n = n(),
    valid_json = mean(valid_json),
    valid_label = mean(valid_label),
    verbatim_evidence = mean(evidence_verbatim),
    median_seconds = median(seconds, na.rm = TRUE)
  )
quality

write_csv(annotations, w10_path("data", "annotations.csv"))
write_md_table(
  quality |>
    mutate(condition = recode(condition, zs_codebook = "Zero-shot + codebook",
                              fs_codebook = "Few-shot + codebook"),
           across(c(valid_json, valid_label, verbatim_evidence),
                  \(x) scales::percent(x, accuracy = 1))) |>
    rename(Prompt = condition, Speeches = n, `Valid JSON` = valid_json,
           `Valid label` = valid_label, `Verbatim evidence` = verbatim_evidence,
           `Median seconds` = median_seconds),
  w10_path("outputs", "tab_quality.md"), digits = 1)
