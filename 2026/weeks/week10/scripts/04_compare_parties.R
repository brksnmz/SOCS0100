# =============================================================================
# SOCS0100 Week 10 -- Step 4: Compare framing across parties (tidyverse/ggplot2)
# -----------------------------------------------------------------------------
# The LLM produced the labels; everything from here on is ordinary,
# deterministic R. Statistics are computed by R, never by the language model.
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, knitr)

source(if (file.exists("scripts/functions.R")) "scripts/functions.R" else
  "2026/weeks/week10/scripts/functions.R")

codebook <- read_codebook()
annotations <- read_csv(w10_path("data", "annotations.csv"), show_col_types = FALSE)
corpus_counts <- read_csv(w10_path("data", "corpus_counts.csv"), show_col_types = FALSE)

party_levels <- c("Labour", "Conservative", "Liberal Democrat", "Reform UK",
                  "Green", "SNP", "Other")
party_colours <- c("Labour" = "#C8102E", "Conservative" = "#0087DC",
                   "Liberal Democrat" = "#FAA61A", "Reform UK" = "#12B6CF",
                   "Green" = "#02A95B", "SNP" = "#C4A000", "Other" = "grey50")

# ---- 1. Who says "housing crisis"? (the search-term problem) -------------------
p_phrase <- corpus_counts |>
  mutate(party = factor(party, rev(party_levels))) |>
  ggplot(aes(share_housing_crisis, party, fill = party)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0(say_housing_crisis, " / ", contributions)),
            hjust = -0.1, size = 3.5) +
  scale_fill_manual(values = party_colours) +
  scale_x_continuous(labels = scales::percent, expand = expansion(c(0, 0.25))) +
  labs(
    title = "Share of contributions in housing debates that say \"housing crisis\"",
    subtitle = "House of Commons, July 2024 - November 2026 (Hansard API)",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 13)
ggsave(w10_path("outputs", "fig_phrase_by_party.png"), p_phrase,
       width = 9, height = 4.2, dpi = 150)

# ---- 2. Frame shares by party ---------------------------------------------------
frame_shares <- function(df) {
  df |>
    filter(!is.na(frame)) |>
    count(party, frame) |>
    complete(party, frame = codebook$label, fill = list(n = 0)) |>
    group_by(party) |>
    mutate(total = sum(n), share = n / total) |>
    ungroup() |>
    mutate(
      # 95% Wilson confidence interval, computed in R
      ci = map2(n, total, \(x, n) prop.test(x, n, correct = FALSE)$conf.int),
      low = map_dbl(ci, 1),
      high = map_dbl(ci, 2)
    ) |>
    select(-ci)
}

main <- annotations |> filter(condition == "zs_codebook")
shares <- frame_shares(main) |>
  mutate(party = factor(party, party_levels),
         frame = factor(frame, codebook$label))

p_frames <- ggplot(shares, aes(share, fct_rev(party), colour = party)) +
  geom_pointrange(aes(xmin = low, xmax = high), show.legend = FALSE) +
  facet_wrap(~frame, nrow = 2) +
  scale_colour_manual(values = party_colours) +
  scale_x_continuous(labels = scales::percent) +
  labs(
    title = "How do MPs frame housing? LLM-annotated frames by party",
    subtitle = paste0("Share of each party's sampled speeches (95% CI); ",
                      w10_model(), ", zero-shot with codebook; n = ",
                      sum(!is.na(main$frame)), " speeches"),
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.spacing.x = unit(1.2, "lines"))
ggsave(w10_path("outputs", "fig_frames_by_party.png"), p_frames,
       width = 11, height = 5.5, dpi = 150)

# ---- 3. Does the substantive conclusion depend on the prompt? ------------------
compare_conditions <- annotations |>
  group_by(condition) |>
  group_modify(\(d, k) frame_shares(d)) |>
  ungroup() |>
  mutate(party = factor(party, party_levels),
         frame = factor(frame, codebook$label),
         condition = recode(condition,
                            zs_codebook = "Zero-shot + codebook",
                            fs_codebook = "Few-shot + codebook"))

p_cond <- ggplot(compare_conditions,
                 aes(share, fct_rev(party), colour = condition)) +
  geom_point(position = position_dodge(width = 0.6), size = 2) +
  facet_wrap(~frame, nrow = 2) +
  scale_x_continuous(labels = scales::percent) +
  scale_colour_manual(values = c("#20794D", "#B63072")) +
  labs(title = "Same speeches, same model, different prompt",
       subtitle = "Frame shares by party under two prompt designs",
       x = NULL, y = NULL, colour = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")
ggsave(w10_path("outputs", "fig_frames_by_condition.png"), p_cond,
       width = 11, height = 5.8, dpi = 150)

# ---- 4. A simple test of association (deterministic, in R) ---------------------
tab <- table(main$party, main$frame)
set.seed(10)
chisq <- chisq.test(tab, simulate.p.value = TRUE, B = 5000)
chisq

# Tables for the teaching pages
write_md_table(
  shares |>
    select(party, frame, n, total, share) |>
    mutate(share = scales::percent(share, accuracy = 1)) |>
    pivot_wider(id_cols = party, names_from = frame, values_from = share) |>
    arrange(party),
  w10_path("outputs", "tab_frames_by_party.md"))

write_md_output(capture.output(print(chisq)) |> discard(\(x) x == ""),
                w10_path("outputs", "out_chisq.md"))
