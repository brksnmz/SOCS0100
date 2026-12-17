# =============================================================================
# SOCS0100 Week 10 -- Step 6: Is the LLM a valid measurement instrument?
# -----------------------------------------------------------------------------
# We compare LLM labels with human reference labels on a small benchmark
# (data/benchmark.csv) under different designs:
#   A. zero-shot, labels only (no codebook)
#   B. zero-shot with the codebook
#   C. few-shot: codebook + annotated examples (data/fewshot_examples.csv)
#   D. different open-weight models (same prompt as B)
#   E. repeated runs (does the same model give the same answer twice?)
#
# All metrics are computed in R from cached model outputs, so this script runs
# offline. If you change the reference labels, simply re-run it.
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(httr2, jsonlite, tidyverse, openssl, knitr)

source(if (file.exists("scripts/functions.R")) "scripts/functions.R" else
  "2026/weeks/week10/scripts/functions.R")

codebook <- read_codebook()
labels <- codebook$label
speeches <- read_csv(w10_path("data", "speeches.csv"), show_col_types = FALSE)
examples <- read_csv(w10_path("data", "fewshot_examples.csv"), show_col_types = FALSE)
benchmark <- read_csv(w10_path("data", "benchmark.csv"), show_col_types = FALSE) |>
  left_join(speeches |> select(id, party, text), by = "id")

# Few-shot examples must never be part of the test set (no "leakage")
stopifnot(!any(examples$id %in% benchmark$id))

# ---- 1. The experiments ----------------------------------------------------------
experiments <- tribble(
  ~design, ~model, ~condition, ~temperature, ~seed,
  "A. Zero-shot, labels only", "qwen2.5:3b", "zs_labels", 0, 42,
  "B. Zero-shot + codebook", "qwen2.5:3b", "zs_codebook", 0, 42,
  "C. Few-shot + codebook", "qwen2.5:3b", "fs_codebook", 0, 42,
  "D. Zero-shot + codebook", "qwen2.5:1.5b", "zs_codebook", 0, 42,
  "D. Zero-shot + codebook", "gemma3:4b", "zs_codebook", 0, 42
)

run_experiment <- function(design, model, condition, temperature, seed) {
  classify_speeches(benchmark, codebook, condition = condition, examples = examples,
                    model = model, temperature = temperature, seed = seed) |>
    mutate(design = design)
}

predictions <- pmap(experiments, run_experiment) |>
  list_rbind() |>
  left_join(benchmark |> select(id, gold_frame, party), by = "id")

# ---- 2. Accuracy, precision, recall and F1 ----------------------------------------
metrics <- predictions |>
  group_by(design, model, condition) |>
  group_modify(\(d, k) {
    m <- classification_metrics(d$gold_frame, d$frame, labels)$summary
    m |> mutate(verbatim_evidence = mean(d$evidence_verbatim))
  }) |>
  ungroup() |>
  arrange(desc(macro_f1))
metrics

write_md_table(
  metrics |>
    transmute(Design = design, Model = model, Accuracy = accuracy,
              `Macro precision` = macro_precision, `Macro recall` = macro_recall,
              `Macro F1` = macro_f1, `Invalid` = invalid,
              `Verbatim evidence` = scales::percent(verbatim_evidence, 1)),
  w10_path("outputs", "tab_metrics.md"))

p_metrics <- metrics |>
  mutate(setup = paste0(design, "\n", model)) |>
  pivot_longer(c(accuracy, macro_f1), names_to = "metric") |>
  mutate(metric = recode(metric, accuracy = "Accuracy", macro_f1 = "Macro F1"),
         setup = fct_reorder(setup, value, .fun = max)) |>
  ggplot(aes(value, setup, colour = metric)) +
  geom_point(size = 3) +
  scale_x_continuous(limits = c(0, 1)) +
  scale_colour_manual(values = c("#20794D", "#B63072")) +
  labs(title = "Agreement with human reference labels",
       subtitle = paste0("Benchmark of ", nrow(benchmark), " House of Commons speeches"),
       x = NULL, y = NULL, colour = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
ggsave(w10_path("outputs", "fig_metrics.png"), p_metrics, width = 9, height = 4.8, dpi = 150)

# Per-class results for the instrument we actually use for the party comparison
# (03_annotate.R / 04_compare_parties.R): qwen2.5:3b, zero-shot with the codebook.
# Validate the instrument behind your substantive results, not only the design
# with the highest F1.
used <- metrics |> filter(model == "qwen2.5:3b", str_starts(design, "B"))
used_pred <- predictions |> filter(design == used$design, model == used$model)
per_class <- classification_metrics(used_pred$gold_frame, used_pred$frame, labels)$per_class
write_md_table(per_class |> rename(Label = label, Support = support,
                                   Precision = precision, Recall = recall, F1 = f1),
               w10_path("outputs", "tab_per_class.md"))

# ---- 3. Confusion matrices --------------------------------------------------------
confusion_long <- function(d, title) {
  as.data.frame(confusion_table(d$gold_frame, d$frame, labels)) |>
    mutate(panel = title)
}
# Same model, without and with the codebook: what does the codebook change?
labels_only <- metrics |> filter(model == "qwen2.5:3b", str_starts(design, "A"))
cm <- bind_rows(
  confusion_long(predictions |> filter(design == labels_only$design, model == labels_only$model),
                 paste0(labels_only$design, " (", labels_only$model, ")")),
  confusion_long(used_pred, paste0(used$design, " (", used$model, ")"))
)

p_cm <- ggplot(cm, aes(predicted, fct_rev(gold), fill = Freq)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(Freq > 0, Freq, "")), size = 3.6) +
  facet_wrap(~panel) +
  scale_fill_gradient(low = "#f1f6f4", high = "#20794D") +
  labs(title = "Confusion matrices: rows = human label, columns = LLM label",
       x = "LLM label", y = "Human reference label") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 40, hjust = 1), legend.position = "none")
ggsave(w10_path("outputs", "fig_confusion.png"), p_cm, width = 11, height = 5.6, dpi = 150)

# ---- 4. Repeated runs: reliability of the instrument --------------------------------
runs <- tribble(
  ~setting, ~temperature, ~seed, ~run,
  "temperature = 0", 0, 42, 1,
  "temperature = 0", 0, 1, 2,
  "temperature = 0", 0, 2, 3,
  "temperature = 0.8", 0.8, 1, 1,
  "temperature = 0.8", 0.8, 2, 2,
  "temperature = 0.8", 0.8, 3, 3
)
repeated <- pmap(runs, \(setting, temperature, seed, run) {
  classify_speeches(benchmark, codebook, condition = "zs_codebook",
                    model = "qwen2.5:3b", temperature = temperature,
                    seed = seed, run = run) |>
    mutate(setting = setting)
}) |>
  list_rbind()

agreement <- repeated |>
  select(setting, run, id, frame) |>
  pivot_wider(names_from = run, values_from = frame, names_prefix = "run_") |>
  group_by(setting) |>
  summarise(
    `All runs agree` = mean(run_1 == run_2 & run_2 == run_3, na.rm = TRUE),
    `Kappa (run 1 vs 2)` = cohen_kappa(run_1, run_2),
    `Fleiss' kappa (3 runs)` = fleiss_kappa(cbind(run_1, run_2, run_3)),
    .groups = "drop"
  ) |>
  rename(Setting = setting)
agreement
write_md_table(agreement, w10_path("outputs", "tab_repeated_runs.md"))

# Agreement BETWEEN models (same prompt, same speeches)
model_wide <- predictions |>
  filter(condition == "zs_codebook") |>
  select(model, id, frame) |>
  pivot_wider(names_from = model, values_from = frame)
model_pairs <- combn(setdiff(names(model_wide), "id"), 2, simplify = FALSE)
between_models <- map(model_pairs, \(p) tibble(
  `Model A` = p[1], `Model B` = p[2],
  `Same label` = mean(model_wide[[p[1]]] == model_wide[[p[2]]], na.rm = TRUE),
  `Cohen's kappa` = cohen_kappa(model_wide[[p[1]]], model_wide[[p[2]]])
)) |>
  list_rbind()
between_models
write_md_table(between_models, w10_path("outputs", "tab_between_models.md"))

# ---- 5. From classification to measurement --------------------------------------------
# (a) Do errors differ by party? (differential measurement error)
by_party <- used_pred |>
  group_by(party) |>
  summarise(n = n(), accuracy = mean(frame == gold_frame, na.rm = TRUE)) |>
  arrange(desc(n))
by_party
write_md_table(by_party |> rename(Party = party, n = n, Accuracy = accuracy),
               w10_path("outputs", "tab_accuracy_by_party.md"))

# (b) Does the LLM reproduce the DISTRIBUTION of frames? (aggregate bias)
distribution <- used_pred |>
  pivot_longer(c(gold_frame, frame), names_to = "source", values_to = "label") |>
  filter(!is.na(label)) |>
  count(source, label) |>
  group_by(source) |>
  mutate(share = n / sum(n)) |>
  ungroup() |>
  mutate(source = recode(source, gold_frame = "Human", frame = "LLM")) |>
  select(-n) |>
  pivot_wider(names_from = source, values_from = share, values_fill = 0) |>
  mutate(Difference = LLM - Human) |>
  rename(Frame = label) |>
  arrange(desc(Human))
distribution
write_md_table(distribution |> mutate(across(c(Human, LLM, Difference),
                                             \(x) scales::percent(x, accuracy = 1))),
               w10_path("outputs", "tab_distribution.md"))

write_csv(bind_rows(predictions, repeated), w10_path("data", "benchmark_predictions.csv"))
