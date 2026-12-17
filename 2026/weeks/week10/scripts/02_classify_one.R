# =============================================================================
# SOCS0100 Week 10 -- Step 2: Talk to an open-weight LLM and classify ONE speech
# -----------------------------------------------------------------------------
# Before you run this live:
#   1. Install Ollama from https://ollama.com and start it.
#   2. In the terminal: ollama pull qwen2.5:3b   (about 2 GB)
#   3. In R: options(w10.mode = "auto")
# Without Ollama, options(w10.mode = "cache") replays the stored responses.
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(httr2, jsonlite, tidyverse, openssl, knitr)

source(if (file.exists("scripts/functions.R")) "scripts/functions.R" else
  "2026/weeks/week10/scripts/functions.R")

speeches <- read_csv(w10_path("data", "speeches.csv"), show_col_types = FALSE)
codebook <- read_codebook()
labels <- codebook$label

# ---- 1. What does a language model compute? -----------------------------------
# A probability distribution over the next token. We ask for the top 10.
next_tok <- ollama_next_tokens("The housing crisis in Britain is caused by too many")
next_tok

# Temperature reshapes that distribution (computed here in R, not by the model)
temperature_demo <- map(c(0.2, 1, 2), \(t) {
  next_tok |>
    mutate(temperature = paste("temperature =", t),
           prob_t = apply_temperature(prob, t))
}) |>
  list_rbind() |>
  mutate(token = fct_reorder(str_replace_all(token, " ", "\u00b7"), prob))

p_temp <- ggplot(temperature_demo, aes(prob_t, token)) +
  geom_col(fill = "#20794D") +
  facet_wrap(~temperature) +
  labs(
    title = "Next-token probabilities after: \"The housing crisis in Britain is caused by too many\"",
    subtitle = paste0(w10_model(), " (top 10 candidates, re-normalised; \u00b7 marks a leading space)"),
    x = "Probability", y = NULL
  ) +
  theme_minimal(base_size = 13)
ggsave(w10_path("outputs", "fig_next_token.png"), p_temp, width = 10, height = 4.5, dpi = 150)

# ---- 2. A first request with httr2 (same pattern as Week 9) -------------------
first <- request("http://localhost:11434") |>
  req_url_path_append("api", "chat") |>
  req_body_json(list(
    model = w10_model(),
    messages = list(list(role = "user",
                         content = "In one sentence: what is a frame in political communication?")),
    stream = FALSE,
    options = list(temperature = 0, seed = 42)
  ))
# Uncomment to send it live (needs Ollama running):
# first |> req_perform() |> resp_body_json() |> pluck("message", "content")

# Our wrapper does the same, plus caching:
answer <- ollama_chat(list(list(
  role = "user",
  content = "In one sentence: what is a frame in political communication?"
)))
answer$message$content

# ---- 3. Classify one speech with structured (JSON) output ---------------------
example <- speeches |> filter(id == "HC223")
cat(str_wrap(example$text, 80))

messages <- list(
  list(role = "system", content = as.character(system_prompt_codebook(codebook))),
  list(role = "user", content = as.character(user_prompt(example$text)))
)

rec <- ollama_chat(messages, format = frame_schema(labels))

# The raw answer is a JSON string ...
rec$message$content
# ... which we parse and validate in R
classify_speech(example$text, example$id, codebook, condition = "zs_codebook")

# ---- 4. Save snippets used on the lecture slides -------------------------------
write_md_output(str_wrap(answer$message$content, 70),
                w10_path("outputs", "out_first_answer.md"))
json_lines <- jsonlite::prettify(rec$message$content, indent = 2) |> str_split_1("\n")
json_lines <- map(json_lines, \(l) {          # wrap long lines, keep the indentation
  paste0(str_extract(l, "^\\s*"), str_split_1(str_wrap(str_trim(l), 36, exdent = 2), "\n"))
}) |> unlist()
write_md_output(json_lines[nzchar(str_trim(json_lines))],
                w10_path("outputs", "out_raw_json.md"), lang = "json")
write_md_output(
  c(paste0("Speech ", example$id, " (", example$member_name, ", ", example$party,
           ", ", format(example$sitting_date, "%d %B %Y"), ")"),
    paste0("Debate: ", example$debate_title), "",
    str_wrap(example$text, 54)),
  w10_path("outputs", "out_example_speech.md"))
write_md_table(
  classify_speech(example$text, example$id, codebook, condition = "zs_codebook") |>
    select(id, frame, evidence, valid_json, valid_label, evidence_verbatim),
  w10_path("outputs", "tab_one_classification.md"))
write_md_table(codebook |> select(Label = label, Frame = name, Definition = definition),
               w10_path("outputs", "tab_codebook.md"))
write_md_table(next_tok |> transmute(Token = paste0("`", str_replace_all(token, " ", "\u00b7"), "`"),
                                     `Log-probability` = logprob, Probability = prob),
               w10_path("outputs", "tab_next_token.md"), digits = 3)

# ---- 5. The same task with ellmer (higher-level interface) --------------------
# ellmer (https://ellmer.tidyverse.org) wraps all of the above. It is not
# cached by our functions, so it only runs when Ollama is available.
if (requireNamespace("ellmer", quietly = TRUE) && w10_mode() != "cache") {
  library(ellmer)
  chat <- chat_ollama(
    model = w10_model(),
    system_prompt = as.character(system_prompt_codebook(codebook)),
    params = params(temperature = 0, seed = 42)
  )
  frame_type <- type_object(
    frame = type_enum(labels, "The primary housing frame of the speech"),
    evidence = type_string("A short verbatim quotation from the speech")
  )
  result <- chat$chat_structured(as.character(user_prompt(example$text)),
                                 type = frame_type)
  str(result)
}

# ---- 6. Record exactly which model versions were used (reproducibility) -------
# A model name such as "qwen2.5:3b" can point to a different file in future;
# the digest identifies the exact weights.
if (w10_mode() != "cache") {
  tags <- request(ollama_url()) |>
    req_url_path_append("api", "tags") |>
    req_perform() |>
    resp_body_json()
  versions <- map(tags$models, \(m) tibble(
    model = m$name,
    digest = m$digest,
    parameters = m$details$parameter_size,
    quantization = m$details$quantization_level,
    recorded = Sys.Date()
  )) |>
    list_rbind() |>
    filter(model %in% c(w10_model(), "qwen2.5:1.5b", "gemma3:4b"))  # only the models used here
  write_csv(versions, w10_path("data", "model_versions.csv"))
}
