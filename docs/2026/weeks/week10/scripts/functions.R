# =============================================================================
# SOCS0100 Computational Social Science -- Week 10
# Generative AI and AI Agents
# Helper functions used by all Week 10 scripts
# -----------------------------------------------------------------------------
# Running example: How do British MPs frame the housing crisis?
#
# Every function that talks to the outside world (Hansard API, Members API,
# Ollama) goes through a small on-disk cache. This means that the whole
# pipeline can be replayed OFFLINE, without a running LLM or internet access.
#
# Choose a mode before sourcing the scripts:
#   options(w10.mode = "cache")  # never call an API; error if not cached
#   options(w10.mode = "auto")   # use the cache if possible, otherwise call (default)
#   options(w10.mode = "live")   # always call the API and refresh the cache
#
# No API key is needed for anything in this file. If you use a hosted provider
# store the key in your .Renviron file (usethis::edit_r_environ()) and read it
# with Sys.getenv(): NEVER write a key into a script or commit it to GitHub.
# =============================================================================

# Packages used here: httr2, jsonlite, dplyr, purrr, tibble, stringr, tidyr,
# openssl (installed together with httr2). Scripts load them with pacman.

# -----------------------------------------------------------------------------
# 0. Paths, modes and settings
# -----------------------------------------------------------------------------

# Find the week10 folder whether you run a script from the repository root,
# from the week10 folder or from week10/scripts.
w10_dir <- function() {
  candidates <- c(getOption("w10.dir"), ".", "2026/weeks/week10", "..")
  for (d in candidates) {
    if (!is.null(d) && file.exists(file.path(d, "scripts", "functions.R"))) {
      return(normalizePath(d))
    }
  }
  stop("Cannot find the week10 folder. Set your working directory to the ",
       "folder that contains 'scripts/' and 'data/'.", call. = FALSE)
}

w10_path <- function(...) file.path(w10_dir(), ...)

w10_mode <- function() {
  mode <- getOption("w10.mode", Sys.getenv("W10_MODE", "auto"))
  match.arg(mode, c("auto", "cache", "live"))
}

# Default open-weight model served locally by Ollama (https://ollama.com).
# Pull it once in the terminal with:  ollama pull qwen2.5:3b
w10_model <- function() getOption("w10.model", "qwen2.5:3b")

ollama_url <- function() Sys.getenv("OLLAMA_BASE_URL", "http://localhost:11434")

# Hardware-specific Ollama options (e.g. list(num_gpu = 0) to force CPU on a
# laptop whose GPU runs out of memory). They are sent to Ollama but NOT used
# in the cache key, because they should not change what we are measuring.
ollama_hardware_options <- function() getOption("w10.ollama_hw", list())

# -----------------------------------------------------------------------------
# 1. Hansard API (UK Parliament) -- builds directly on Week 9
#    Documentation: https://hansard-api.parliament.uk/swagger/ui/index
# -----------------------------------------------------------------------------

hansard_base_url <- "https://hansard-api.parliament.uk"

# Build (but do not send) a request for spoken contributions
hansard_contributions_request <- function(term,
                                          start_date,
                                          end_date,
                                          house = "Commons",
                                          take = 100,
                                          skip = 0) {
  request(hansard_base_url) |>
    req_url_path_append("search", "contributions", "Spoken.json") |>
    req_url_query(
      "queryParameters.searchTerm" = term,
      "queryParameters.house" = house,
      "queryParameters.startDate" = start_date,
      "queryParameters.endDate" = end_date,
      "queryParameters.orderBy" = "SittingDateAsc",
      "queryParameters.take" = take,
      "queryParameters.skip" = skip
    ) |>
    req_user_agent("R httr2 teaching example (computational social science)") |>
    req_retry(max_tries = 3) |>
    req_throttle(capacity = 30, fill_time_s = 60) # at most 30 requests a minute
}

# Send a GET request, or read the stored response if we already have it.
# The raw JSON is kept on disk (gzip-compressed) so that every analysis can be
# re-run offline. The file name is a hash of the full request URL.
cached_get_json <- function(req, cache_dir = w10_path("data", "api_cache")) {
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  url <- req_get_url(req)
  key <- substr(as.character(openssl::sha256(url)), 1, 20)
  path <- file.path(cache_dir, paste0(key, ".json.gz"))
  mode <- w10_mode()

  if (file.exists(path) && mode != "live") {
    con <- gzfile(path, encoding = "UTF-8")
    on.exit(close(con))
    return(jsonlite::fromJSON(readLines(con, warn = FALSE), simplifyVector = FALSE))
  }
  if (mode == "cache") {
    stop("No cached response for:\n  ", url,
         "\nSet options(w10.mode = \"auto\") and check your internet connection.",
         call. = FALSE)
  }
  resp <- req_perform(req)
  txt <- resp_body_string(resp)
  con <- gzfile(path, "w", encoding = "UTF-8")
  writeLines(txt, con, useBytes = TRUE)
  close(con)
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

# Hansard text contains HTML (e.g. <span class="column-number">, <em>) that
# is not part of what the MP said: remove it before any analysis.
clean_hansard_text <- function(x) {
  x |>
    str_replace_all("<[^>]+>", " ") |>
    str_replace_all("&nbsp;", " ") |>
    str_replace_all("&amp;", "&") |>
    str_replace_all("&quot;", "\"") |>
    str_replace_all("&#39;|&rsquo;|&lsquo;", "'") |>
    str_squish()
}

# Convert one page of results into a tidy tibble (one row per contribution)
parse_contributions <- function(page) {
  if (length(page$Results) == 0) {
    return(tibble())
  }
  map(page$Results, \(x) {
    raw_text <- x$ContributionTextFull %||% NA_character_
    tibble(
      contribution_id = x$ContributionExtId,
      member_id = x$MemberId %||% NA_integer_,
      member_name = x$MemberName %||% NA_character_,
      attributed_to = x$AttributedTo %||% NA_character_,
      sitting_date = as.Date(substr(x$SittingDate, 1, 10)),
      debate_title = str_squish(x$DebateSection %||% NA_character_),
      debate_id = x$DebateSectionExtId %||% NA_character_,
      section = x$Section %||% NA_character_,
      # Committee transcripts sometimes embed other speakers (e.g. witnesses
      # answering an MP's question), marked as "<strong>Name:</strong>"
      other_speakers = str_detect(raw_text, "<strong>[^<]{2,80}:\\s*</strong>"),
      text = clean_hansard_text(raw_text)
    )
  }) |>
    list_rbind()
}

# Retrieve ALL contributions that match a search term, page by page.
# max_results protects you (and the API) from accidentally huge downloads.
get_hansard_contributions <- function(term,
                                      start_date,
                                      end_date,
                                      house = "Commons",
                                      page_size = 100,
                                      max_results = 1000) {
  first <- hansard_contributions_request(term, start_date, end_date,
                                         house, take = page_size, skip = 0) |>
    cached_get_json()
  total <- min(first$TotalResultCount, max_results)
  message("Hansard: ", first$TotalResultCount, " matching contributions; retrieving ", total)

  skips <- seq(0, max(total - 1, 0), by = page_size)
  pages <- map(skips, \(s) {
    if (s == 0) {
      return(first)
    }
    hansard_contributions_request(term, start_date, end_date,
                                  house, take = page_size, skip = s) |>
      cached_get_json()
  })

  map(pages, parse_contributions) |>
    list_rbind() |>
    distinct(contribution_id, .keep_all = TRUE) |>
    slice_head(n = total)
}

# -----------------------------------------------------------------------------
# 2. Members API -- party affiliation at the time of the speech
#    Documentation: https://members-api.parliament.uk/index.html
# -----------------------------------------------------------------------------

get_member_affiliations <- function(member_id) {
  if (is.na(member_id)) {  # e.g. some Speaker interventions have no member id
    return(tibble(member_id = member_id, party = NA_character_,
                  start = as.Date(NA), end = as.Date(NA)))
  }
  bio <- request("https://members-api.parliament.uk") |>
    req_url_path_append("api", "Members", member_id, "Biography") |>
    req_user_agent("R httr2 teaching example (computational social science)") |>
    req_retry(max_tries = 3) |>
    req_throttle(capacity = 60, fill_time_s = 60) |>
    cached_get_json()

  affiliations <- bio$value$partyAffiliations
  if (length(affiliations) == 0) {
    return(tibble(member_id = member_id, party = NA_character_,
                  start = as.Date(NA), end = as.Date(NA)))
  }
  map(affiliations, \(a) tibble(
    member_id = member_id,
    party = a$name,
    start = as.Date(substr(a$startDate, 1, 10)),
    end = as.Date(substr(a$endDate %||% NA_character_, 1, 10))
  )) |>
    list_rbind()
}

# Party at a given date (NA end date = still a member of that party)
party_on_date <- function(affiliations, id, date) {
  hit <- affiliations |>
    filter(member_id == id, start <= date, is.na(end) | end >= date)
  if (nrow(hit) == 0) NA_character_ else hit$party[nrow(hit)]
}

# Collapse detailed party names into the groups used in the analysis
collapse_party <- function(party) {
  case_when(
    str_detect(party, "^Labour") ~ "Labour",
    party == "Conservative" ~ "Conservative",
    party == "Liberal Democrat" ~ "Liberal Democrat",
    party == "Reform UK" ~ "Reform UK",
    str_detect(party, "^Green") ~ "Green",
    party == "Scottish National Party" ~ "SNP",
    is.na(party) ~ NA_character_,
    TRUE ~ "Other"
  )
}

# -----------------------------------------------------------------------------
# 3. Talking to an open-weight LLM through the Ollama REST API (httr2)
#    Documentation: https://docs.ollama.com/api
# -----------------------------------------------------------------------------

llm_cache_file <- function() w10_path("data", "llm_cache.jsonl")

# The cache is an environment: key -> stored record
.w10_llm_cache <- new.env(parent = emptyenv())

llm_cache_load <- function(force = FALSE) {
  if (!force && isTRUE(.w10_llm_cache$.loaded)) {
    return(invisible(TRUE))
  }
  rm(list = ls(.w10_llm_cache, all.names = TRUE), envir = .w10_llm_cache)
  path <- llm_cache_file()
  if (file.exists(path)) {
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    for (ln in lines[nzchar(lines)]) {
      rec <- jsonlite::fromJSON(ln, simplifyVector = FALSE)
      assign(rec$key, rec, envir = .w10_llm_cache)
    }
  }
  assign(".loaded", TRUE, envir = .w10_llm_cache)
  invisible(TRUE)
}

# A request is identified by everything that can change the answer:
# endpoint, model, messages/prompt, output format, tools and options.
llm_cache_key <- function(endpoint, body) {
  json <- jsonlite::toJSON(list(endpoint = endpoint, body = body),
                           auto_unbox = TRUE, digits = NA, null = "null")
  substr(as.character(openssl::sha256(as.character(json))), 1, 24)
}

# Low-level call to any Ollama endpoint, with caching.
ollama_request <- function(endpoint, body, meta = list()) {
  llm_cache_load()
  key <- llm_cache_key(endpoint, body)
  mode <- w10_mode()

  if (mode != "live" && exists(key, envir = .w10_llm_cache, inherits = FALSE)) {
    return(get(key, envir = .w10_llm_cache))
  }
  if (mode == "cache") {
    stop("This LLM request is not in the cache (data/llm_cache.jsonl).\n",
         "Start Ollama, then set options(w10.mode = \"auto\") to run it live.",
         call. = FALSE)
  }

  live_body <- body
  live_body$options <- utils::modifyList(body$options %||% list(),
                                         ollama_hardware_options())
  resp <- request(ollama_url()) |>
    req_url_path_append("api", endpoint) |>
    req_body_json(live_body) |>
    req_timeout(900) |>
    req_retry(max_tries = 2) |>
    req_perform() |>
    resp_body_json()

  record <- list(
    key = key,
    endpoint = endpoint,
    model = body$model,
    created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    meta = meta,
    options = body$options,
    message = resp$message,
    response = resp$response,
    logprobs = resp$logprobs,
    prompt_eval_count = resp$prompt_eval_count,
    eval_count = resp$eval_count,
    total_duration_s = round((resp$total_duration %||% NA) / 1e9, 2)
  )
  record <- purrr::compact(record)
  line <- jsonlite::toJSON(record, auto_unbox = TRUE, digits = NA, null = "null")
  cat(line, "\n", file = llm_cache_file(), append = TRUE, sep = "")
  # Read the record back from JSON so that a live run and an offline replay
  # return exactly the same R object (important for multi-step agents).
  record <- jsonlite::fromJSON(line, simplifyVector = FALSE)
  assign(key, record, envir = .w10_llm_cache)
  record
}

# Chat endpoint. temperature = 0 and a fixed seed make answers (nearly)
# deterministic on the same machine -- but not across machines or versions.
ollama_chat <- function(messages,
                        model = w10_model(),
                        format = NULL,
                        tools = NULL,
                        temperature = 0,
                        seed = 42,
                        num_ctx = 8192,
                        meta = list()) {
  body <- list(
    model = model,
    messages = messages,
    stream = FALSE,
    options = list(temperature = temperature, seed = seed, num_ctx = num_ctx)
  )
  body$format <- format
  body$tools <- tools
  ollama_request("chat", body, meta = meta)
}

# What does the model actually compute? A probability for every possible next
# token. Ollama can return the top candidates (log-probabilities).
ollama_next_tokens <- function(prompt, model = w10_model(), top = 10) {
  body <- list(
    model = model,
    prompt = prompt,
    raw = TRUE, # no chat template: plain text continuation
    stream = FALSE,
    logprobs = TRUE,
    top_logprobs = top,
    options = list(temperature = 0, seed = 42, num_predict = 1, num_ctx = 2048)
  )
  rec <- ollama_request("generate", body, meta = list(purpose = "next_token"))
  tops <- rec$logprobs[[1]]$top_logprobs
  tibble(
    token = map_chr(tops, "token"),
    logprob = map_dbl(tops, "logprob")
  ) |>
    mutate(prob = exp(logprob))
}

# Temperature rescales the distribution: p_i(T) is proportional to p_i^(1/T).
# (Here re-normalised over the top candidates only.)
apply_temperature <- function(prob, temperature) {
  w <- prob^(1 / temperature)
  w / sum(w)
}

# -----------------------------------------------------------------------------
# 4. Codebook, prompts and structured output
# -----------------------------------------------------------------------------

read_codebook <- function(path = w10_path("data", "codebook.csv")) {
  readr::read_csv(path, show_col_types = FALSE)
}

# Halterman & Keith (2026) style: label, definition, clarification,
# negative clarification, positive example, negative example.
format_codebook <- function(codebook) {
  codebook |>
    mutate(block = str_glue(
      "Label: {label}\n",
      "Definition: {definition}\n",
      "Clarification: {clarification}\n",
      "Negative clarification: {negative_clarification}\n",
      "Positive example: \"{positive_example}\"\n",
      "Negative example: \"{negative_example}\""
    )) |>
    pull(block) |>
    paste(collapse = "\n\n")
}

# Two system prompts: one that only lists the labels, one with the codebook
system_prompt_labels_only <- function(labels) {
  str_glue(
    "You are an expert political scientist. You will read a contribution made ",
    "by a Member of Parliament in a UK House of Commons debate. Decide which ",
    "frame best describes how the speaker frames the housing crisis.\n\n",
    "Use exactly one of these labels: {paste(labels, collapse = ', ')}.\n\n",
    "Respond in JSON with two fields: \"frame\" (one label) and \"evidence\" ",
    "(a short quotation, copied word for word from the speech, that supports your choice)."
  )
}

system_prompt_codebook <- function(codebook) {
  str_glue(
    "You are an expert political scientist coding UK House of Commons speeches ",
    "about housing. Carefully read the codebook below, then read the speech and ",
    "return the Label that best matches the speaker's PRIMARY frame: the problem ",
    "definition or solution that the speaker emphasises most. Use only the labels ",
    "provided. Follow the clarifications and negative clarifications strictly.\n\n",
    "CODEBOOK\n\n{format_codebook(codebook)}\n\n",
    "Respond in JSON with two fields: \"frame\" (one label) and \"evidence\" ",
    "(a short quotation of at most 25 words, copied word for word from the speech, ",
    "that supports your choice)."
  )
}

# The speech is the only thing the model sees: we deliberately do NOT give it
# the MP's name or party, because party is the variable we later compare.
user_prompt <- function(text) {
  str_glue("Speech:\n\"\"\"\n{text}\n\"\"\"")
}

# JSON schema for structured output (Ollama 'format' argument).
# as.list() makes sure that vectors are always sent as JSON arrays.
frame_schema <- function(labels) {
  list(
    type = "object",
    properties = list(
      frame = list(type = "string", enum = as.list(labels)),
      evidence = list(type = "string")
    ),
    required = list("frame", "evidence")
  )
}

# Few-shot examples become earlier turns of the conversation
fewshot_messages <- function(examples) {
  if (is.null(examples) || nrow(examples) == 0) {
    return(list())
  }
  pmap(examples, \(text, frame, evidence, ...) list(
    list(role = "user", content = user_prompt(text)),
    list(role = "assistant",
         content = as.character(jsonlite::toJSON(
           list(frame = frame, evidence = evidence), auto_unbox = TRUE)))
  )) |>
    list_flatten()
}

# Normalise text before checking whether the "evidence" is a real quotation
normalise_text <- function(x) {
  x |>
    str_replace_all("[\u2018\u2019\u201B`]", "'") |>
    str_replace_all("[\u201C\u201D\u201F]", "\"") |>
    str_replace_all("[\u2013\u2014]", "-") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9' ]", " ") |>
    str_squish()
}

# Is the evidence a word-for-word quotation from the speech? Quotation marks
# around the evidence are ignored, and "..." may join several verbatim parts.
evidence_is_verbatim <- function(evidence, text) {
  if (length(evidence) != 1 || is.na(evidence)) return(FALSE)
  parts <- str_split_1(evidence, "\\.\\.\\.|\u2026") |>
    normalise_text() |>
    str_remove_all("^'+|'+$") |>
    str_squish()
  parts <- parts[nzchar(parts)]
  length(parts) > 0 && all(str_detect(normalise_text(text), fixed(parts)))
}

# -----------------------------------------------------------------------------
# 5. Classify one speech -> one row of structured, validated output
# -----------------------------------------------------------------------------
# condition: "zs_labels"   zero-shot, labels only (no codebook)
#            "zs_codebook" zero-shot with the codebook
#            "fs_codebook" few-shot: codebook + annotated examples

classify_speech <- function(text,
                            id = NA_character_,
                            codebook,
                            condition = c("zs_codebook", "zs_labels", "fs_codebook"),
                            examples = NULL,
                            model = w10_model(),
                            temperature = 0,
                            seed = 42,
                            run = 1) {
  condition <- match.arg(condition)
  labels <- codebook$label

  system <- switch(condition,
    zs_labels = system_prompt_labels_only(labels),
    zs_codebook = system_prompt_codebook(codebook),
    fs_codebook = system_prompt_codebook(codebook)
  )
  shots <- if (condition == "fs_codebook") fewshot_messages(examples) else list()

  messages <- c(
    list(list(role = "system", content = as.character(system))),
    shots,
    list(list(role = "user", content = as.character(user_prompt(text))))
  )

  rec <- tryCatch(
    ollama_chat(messages,
                model = model,
                format = frame_schema(labels),
                temperature = temperature,
                seed = seed,
                meta = list(id = id, condition = condition, run = run)),
    error = function(e) list(error = conditionMessage(e))
  )

  # ---- Validate the output in R: never trust it blindly ----
  raw <- rec$message$content %||% NA_character_
  parsed <- tryCatch(jsonlite::fromJSON(raw), error = function(e) NULL)
  frame <- parsed$frame %||% NA_character_
  evidence <- if (is.character(parsed$evidence) && length(parsed$evidence) == 1) parsed$evidence else NA_character_

  tibble(
    id = id,
    model = model,
    condition = condition,
    temperature = temperature,
    seed = seed,
    run = run,
    frame = if (frame %in% labels) frame else NA_character_,
    evidence = evidence,
    valid_json = !is.null(parsed),
    valid_label = frame %in% labels,
    evidence_verbatim = evidence_is_verbatim(evidence, text),
    error = rec$error %||% NA_character_,
    seconds = rec$total_duration_s %||% NA_real_
  )
}

# Classify many speeches with purrr (one call per speech)
classify_speeches <- function(speeches, codebook, condition = "zs_codebook",
                              examples = NULL, model = w10_model(),
                              temperature = 0, seed = 42, run = 1) {
  map2(speeches$text, speeches$id,
       \(txt, id) classify_speech(txt, id, codebook,
                                  condition = condition,
                                  examples = examples,
                                  model = model,
                                  temperature = temperature,
                                  seed = seed,
                                  run = run),
       .progress = list(name = paste(model, condition)))  |>
    list_rbind()
}

# -----------------------------------------------------------------------------
# 6. Evaluation against human reference labels
# -----------------------------------------------------------------------------

confusion_table <- function(truth, estimate, labels) {
  table(gold = factor(truth, levels = labels),
        predicted = factor(estimate, levels = labels))
}

# Per-class precision, recall and F1, plus accuracy and macro averages.
# Missing / invalid predictions count as errors.
classification_metrics <- function(truth, estimate, labels) {
  estimate <- if_else(is.na(estimate), "(invalid)", estimate)
  per_class <- map(labels, \(l) {
    tp <- sum(estimate == l & truth == l)
    fp <- sum(estimate == l & truth != l)
    fn <- sum(estimate != l & truth == l)
    precision <- if ((tp + fp) == 0) NA_real_ else tp / (tp + fp)
    recall <- if ((tp + fn) == 0) NA_real_ else tp / (tp + fn)
    f1 <- if (is.na(precision) || is.na(recall) || (precision + recall) == 0) {
      0
    } else {
      2 * precision * recall / (precision + recall)
    }
    tibble(label = l, support = tp + fn, precision = precision,
           recall = recall, f1 = f1)
  }) |>
    list_rbind()

  present <- per_class |> filter(support > 0)
  list(
    per_class = per_class,
    summary = tibble(
      n = length(truth),
      accuracy = mean(estimate == truth),
      macro_precision = mean(present$precision, na.rm = TRUE),
      macro_recall = mean(present$recall, na.rm = TRUE),
      macro_f1 = mean(present$f1),
      weighted_f1 = sum(present$f1 * present$support) / sum(present$support),
      invalid = sum(estimate == "(invalid)")
    )
  )
}

# Cohen's kappa for two sets of labels (chance-corrected agreement)
cohen_kappa <- function(a, b) {
  ok <- !is.na(a) & !is.na(b)
  a <- a[ok]
  b <- b[ok]
  lv <- union(a, b)
  tab <- table(factor(a, lv), factor(b, lv))
  po <- sum(diag(tab)) / sum(tab)
  pe <- sum(rowSums(tab) * colSums(tab)) / sum(tab)^2
  if (pe == 1) 1 else (po - pe) / (1 - pe)
}

# Fleiss' kappa for k >= 2 runs (rows = items, columns = runs)
fleiss_kappa <- function(ratings) {
  ratings <- as.matrix(ratings)
  ratings <- ratings[stats::complete.cases(ratings), , drop = FALSE]
  k <- ncol(ratings)
  cats <- sort(unique(as.vector(ratings)))
  counts <- t(apply(ratings, 1, \(r) table(factor(r, levels = cats))))
  p_j <- colSums(counts) / (nrow(ratings) * k)
  p_i <- (rowSums(counts^2) - k) / (k * (k - 1))
  p_bar <- mean(p_i)
  pe <- sum(p_j^2)
  if (pe == 1) 1 else (p_bar - pe) / (1 - pe)
}

# -----------------------------------------------------------------------------
# 7. Small utilities
# -----------------------------------------------------------------------------

# Write a data frame as a Markdown table (used to build the teaching pages)
write_md_table <- function(df, path, digits = 2, ...) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  tab <- knitr::kable(df, format = "pipe", digits = digits, ...)
  writeLines(c(tab, ""), path, useBytes = TRUE)
  invisible(path)
}

# Write a short code-output snippet as a fenced Markdown block
write_md_output <- function(lines, path, lang = "") {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  writeLines(c(paste0("```", lang), lines, "```", ""), path, useBytes = TRUE)
  invisible(path)
}

# Figures and tables are saved in outputs/: create the folder when this file
# is sourced (ggsave() does not create folders).
if (!is.null(tryCatch(w10_dir(), error = function(e) NULL))) {
  dir.create(w10_path("outputs"), showWarnings = FALSE)
}
