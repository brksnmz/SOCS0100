# =============================================================================
# SOCS0100 Week 10 -- Step 7: A small, auditable AI agent with restricted tools
# -----------------------------------------------------------------------------
# An "agent" is a loop: the LLM chooses an action (a tool call), R checks and
# executes it, the result goes back to the LLM, and so on until it answers.
#
# Safety rails built into this agent:
#   * a whitelist of four predefined R functions (no code execution, no files)
#   * every argument is validated in R BEFORE anything runs
#   * a hard limit on the number of steps
#   * an audit log of every request, decision and result
#   * all statistics are computed in R; the LLM only orchestrates and reports
# =============================================================================

if (!require("pacman")) install.packages("pacman")
pacman::p_load(httr2, jsonlite, tidyverse, openssl, knitr)

source(if (file.exists("scripts/functions.R")) "scripts/functions.R" else
  "2026/weeks/week10/scripts/functions.R")

codebook <- read_codebook()
affiliations <- read_csv(w10_path("data", "member_affiliations.csv"),
                         show_col_types = FALSE)

# The agent's workspace: data created by tools lives HERE, in R.
# The LLM only ever sees short JSON summaries.
ws <- new.env()

# -----------------------------------------------------------------------------
# 1. The tools: ordinary R functions
# -----------------------------------------------------------------------------

search_hansard <- function(phrase, start_date, end_date, max_results = 20) {
  found <- get_hansard_contributions(
    term = paste0("\"", phrase, "\""),
    start_date = start_date, end_date = end_date,
    house = "Commons", page_size = max_results, max_results = max_results
  )
  new_ids <- setdiff(na.omit(unique(found$member_id)), affiliations$member_id)
  if (length(new_ids) > 0) {
    affiliations <<- bind_rows(affiliations,
                               map(new_ids, get_member_affiliations) |> list_rbind())
  }
  ws$speeches <- found |>
    mutate(
      party = collapse_party(map2_chr(member_id, sitting_date,
                                      \(id, d) party_on_date(affiliations, id, d))),
      n_words = str_count(text, "\\S+"),
      id = contribution_id
    ) |>
    filter(!is.na(party), !other_speakers, between(n_words, 40, 600))
  ws$annotations <- NULL

  jsonlite::toJSON(list(
    speeches_retrieved = nrow(found),
    speeches_kept = nrow(ws$speeches),
    by_party = as.list(table(ws$speeches$party)),
    first_date = as.character(min(ws$speeches$sitting_date)),
    last_date = as.character(max(ws$speeches$sitting_date))
  ), auto_unbox = TRUE)
}

classify_frames <- function(max_speeches = 20) {
  if (is.null(ws$speeches) || nrow(ws$speeches) == 0) {
    stop("No speeches in the workspace. Call search_hansard first.")
  }
  todo <- ws$speeches |> slice_head(n = max_speeches)
  ws$annotations <- classify_speeches(todo, codebook, condition = "zs_codebook") |>
    left_join(todo |> select(id, party), by = "id")

  jsonlite::toJSON(list(
    speeches_classified = nrow(ws$annotations),
    invalid_outputs = sum(is.na(ws$annotations$frame)),
    frames = as.list(table(ws$annotations$frame))
  ), auto_unbox = TRUE)
}

summarise_frames <- function(by = "party") {
  if (is.null(ws$annotations)) stop("Nothing classified yet. Call classify_frames first.")
  d <- ws$annotations |> filter(!is.na(frame))
  if (by == "overall") d$party <- "All parties"
  out <- d |>
    count(party, frame) |>
    group_by(party) |>
    mutate(share = round(n / sum(n), 2)) |>
    ungroup()
  jsonlite::toJSON(out, dataframe = "rows")
}

compare_frame_by_party <- function(frame, party_a, party_b) {
  if (is.null(ws$annotations)) stop("Nothing classified yet. Call classify_frames first.")
  target <- frame
  d <- ws$annotations |> filter(!is.na(frame), party %in% c(party_a, party_b))
  x <- c(sum(d$party == party_a & d$frame == target),
         sum(d$party == party_b & d$frame == target))
  n <- c(sum(d$party == party_a), sum(d$party == party_b))
  if (any(n == 0)) stop("One of the parties has no classified speeches.")
  test <- fisher.test(matrix(c(x, n - x), nrow = 2))
  jsonlite::toJSON(list(
    frame = frame,
    party_a = party_a, n_a = n[1], uses_frame_a = x[1], share_a = round(x[1] / n[1], 2),
    party_b = party_b, n_b = n[2], uses_frame_b = x[2], share_b = round(x[2] / n[2], 2),
    test = "Fisher's exact test", p_value = signif(test$p.value, 2)
  ), auto_unbox = TRUE)
}

# -----------------------------------------------------------------------------
# 2. Tool specifications (what the LLM sees) and validators (what R enforces)
# -----------------------------------------------------------------------------

allowed_parties <- c("Labour", "Conservative", "Liberal Democrat", "Reform UK",
                     "Green", "SNP", "Other")

is_date <- function(x) {
  is.character(x) && length(x) == 1 && str_detect(x, "^\\d{4}-\\d{2}-\\d{2}$") &&
    !is.na(as.Date(x, optional = TRUE))
}

agent_tools <- list(
  search_hansard = list(
    fun = search_hansard,
    description = paste(
      "Search UK House of Commons speeches (Hansard) for an exact phrase between",
      "two dates and store the matching speeches in the workspace. Returns counts only."),
    parameters = list(
      phrase = list(type = "string", description = "Phrase to search for, e.g. housing crisis"),
      start_date = list(type = "string", description = "First date, YYYY-MM-DD"),
      end_date = list(type = "string", description = "Last date, YYYY-MM-DD"),
      max_results = list(type = "integer", description = "Number of speeches, 1 to 30")
    ),
    required = c("phrase", "start_date", "end_date"),
    validate = function(a) {
      c(
        if (!is.character(a$phrase) || !str_detect(a$phrase, "^[A-Za-z' -]{3,40}$"))
          "phrase must be 3-40 letters or spaces",
        if (!is_date(a$start_date)) "start_date must be a valid YYYY-MM-DD date",
        if (!is_date(a$end_date)) "end_date must be a valid YYYY-MM-DD date",
        if (is_date(a$start_date) && is_date(a$end_date) &&
            (as.Date(a$start_date) < as.Date("2024-07-09") ||
             as.Date(a$end_date) > as.Date("2026-11-30") ||
             as.Date(a$start_date) > as.Date(a$end_date)))
          "dates must be ordered and lie between 2024-07-09 and 2026-11-30",
        if (!is.null(a$max_results) &&
            (!is.numeric(a$max_results) || a$max_results < 1 || a$max_results > 30))
          "max_results must be a number from 1 to 30"
      )
    }
  ),
  classify_frames = list(
    fun = classify_frames,
    description = paste(
      "Classify the housing frame of the speeches in the workspace with the",
      "validated codebook classifier. Returns the number of speeches per frame."),
    parameters = list(
      max_speeches = list(type = "integer", description = "Number of speeches to classify, 1 to 30")
    ),
    required = character(0),
    validate = function(a) {
      if (!is.null(a$max_speeches) &&
          (!is.numeric(a$max_speeches) || a$max_speeches < 1 || a$max_speeches > 30))
        "max_speeches must be a number from 1 to 30"
    }
  ),
  summarise_frames = list(
    fun = summarise_frames,
    description = paste(
      "Count classified speeches by frame, either by party or overall.",
      "Returns counts and shares computed in R."),
    parameters = list(
      by = list(type = "string", enum = list("party", "overall"),
                description = "Grouping: party or overall")
    ),
    required = c("by"),
    validate = function(a) {
      if (!isTRUE(a$by %in% c("party", "overall"))) "by must be 'party' or 'overall'"
    }
  ),
  compare_frame_by_party = list(
    fun = compare_frame_by_party,
    description = paste(
      "Compare how often two parties use one frame, with Fisher's exact test.",
      "Returns counts, shares and a p-value computed in R."),
    parameters = list(
      frame = list(type = "string", enum = as.list(codebook$label),
                   description = "Frame label from the codebook"),
      party_a = list(type = "string", enum = as.list(allowed_parties),
                     description = "First party"),
      party_b = list(type = "string", enum = as.list(allowed_parties),
                     description = "Second party")
    ),
    required = c("frame", "party_a", "party_b"),
    validate = function(a) {
      c(
        if (!isTRUE(a$frame %in% codebook$label)) "frame must be a codebook label",
        if (!isTRUE(a$party_a %in% allowed_parties)) "party_a is not an allowed party",
        if (!isTRUE(a$party_b %in% allowed_parties)) "party_b is not an allowed party",
        if (isTRUE(a$party_a == a$party_b)) "party_a and party_b must differ"
      )
    }
  )
)

# Convert our specifications into the JSON schema format that Ollama expects
tool_schemas <- function(tools) {
  imap(tools, \(t, name) list(
    type = "function",
    `function` = list(
      name = name,
      description = t$description,
      parameters = list(
        type = "object",
        properties = t$parameters,
        required = as.list(t$required)
      )
    )
  )) |>
    unname()
}

# Generic checks for every tool call, then the tool's own validator
validate_call <- function(name, args, tools) {
  if (!name %in% names(tools)) {
    return(paste0("unknown tool '", name, "'. Allowed tools: ",
                  paste(names(tools), collapse = ", ")))
  }
  spec <- tools[[name]]
  unexpected <- setdiff(names(args), names(spec$parameters))
  missing <- setdiff(spec$required, names(args))
  c(
    if (length(unexpected) > 0)
      paste0("unexpected argument(s): ", paste(unexpected, collapse = ", ")),
    if (length(missing) > 0)
      paste0("missing argument(s): ", paste(missing, collapse = ", ")),
    if (length(unexpected) == 0 && length(missing) == 0) spec$validate(args)
  )
}

# -----------------------------------------------------------------------------
# 3. The agent loop
# -----------------------------------------------------------------------------

agent_system_prompt <- paste(
  "You are a research assistant helping a social scientist study how British MPs",
  "frame the housing crisis in House of Commons debates.",
  "You can only act by calling the tools provided, one tool at a time.",
  "Rules: (1) call search_hansard before classify_frames;",
  "(2) call classify_frames before summarising or comparing;",
  "(3) never calculate numbers yourself: report the numbers returned by the tools exactly;",
  "(4) when you have the information you need, stop calling tools and write a short",
  "answer (at most 120 words) that reports the numbers and one limitation."
)

run_agent <- function(task, tools = agent_tools, model = w10_model(), max_steps = 8) {
  messages <- list(
    list(role = "system", content = agent_system_prompt),
    list(role = "user", content = task)
  )
  log <- list()
  add_log <- function(...) log[[length(log) + 1]] <<- tibble(...)
  answer <- NA_character_

  for (step in seq_len(max_steps)) {
    rec <- ollama_chat(messages, model = model, tools = tool_schemas(tools),
                       meta = list(purpose = "agent", step = step))
    msg <- rec$message
    calls <- msg$tool_calls %||% list()
    messages <- c(messages, list(compact(list(
      role = "assistant", content = msg$content %||% "",
      tool_calls = if (length(calls) > 0) calls
    ))))

    if (length(calls) == 0) { # no tool call = the agent's final answer
      answer <- msg$content
      add_log(step = step, action = "final answer", tool = NA, arguments = NA,
              status = "done", result = str_trunc(answer, 300))
      break
    }

    for (call in calls) {
      name <- call$`function`$name
      args <- call$`function`$arguments %||% list()
      args_json <- as.character(jsonlite::toJSON(args, auto_unbox = TRUE))
      problems <- validate_call(name, args, tools)

      if (length(problems) > 0) {
        result <- paste("ERROR: call rejected:", paste(problems, collapse = "; "))
        status <- "rejected"
      } else {
        result <- tryCatch(
          as.character(do.call(tools[[name]]$fun, args)),
          error = function(e) paste("ERROR:", conditionMessage(e))
        )
        status <- if (str_starts(result, "ERROR")) "failed" else "ok"
      }
      add_log(step = step, action = "tool call", tool = name, arguments = args_json,
              status = status, result = str_trunc(result, 300))
      messages <- c(messages, list(list(role = "tool", tool_name = name, content = result)))
    }
    if (step == max_steps) {
      add_log(step = step, action = "stopped", tool = NA, arguments = NA,
              status = "max_steps", result = "Step limit reached without a final answer")
    }
  }
  list(answer = answer, log = list_rbind(log), messages = messages)
}

# -----------------------------------------------------------------------------
# 4. Run the agent
# -----------------------------------------------------------------------------

task <- paste(
  "Collect up to 30 House of Commons speeches that mention 'housing crisis' between",
  "2025-01-01 and 2025-06-30, classify how they frame housing, and tell me whether",
  "Labour MPs use the supply_planning frame more often than Liberal Democrat MPs."
)

result <- run_agent(task)

result$log            # the audit trail: every step, argument and decision
cat(result$answer, "\n")    # the agent's answer: check every number against the log!

# Save the audit trail and the complete transcript
write_csv(result$log, w10_path("data", "agent_log.csv"))
jsonlite::write_json(result$messages, w10_path("data", "agent_transcript.json"),
                     auto_unbox = TRUE, pretty = TRUE)

# Snippets for the teaching pages
# For display in Markdown tables: keep straight quotes (no "smart" quotes) and
# add spaces to JSON so that long values can wrap.
md_display <- function(x) {
  x |>
    str_replace_all(',"', ', "') |>
    str_replace_all('":', '": ') |>
    str_replace_all('"', '\\\\"')
}
write_md_table(result$log |>
                 mutate(result = str_trunc(str_squish(result), 120),
                        across(c(arguments, result), md_display)),
               w10_path("outputs", "tab_agent_log.md"))
write_md_output(str_wrap(result$answer %||% "(no answer)", 80),
                w10_path("outputs", "out_agent_answer.md"))

# ---- 5. Guard-rail demonstration: what happens with a bad tool call? ------------
# The model asked for an argument that does not exist (this happened during
# testing with qwen2.5:3b). Validation catches it before any code runs:
validate_call("summarise_frames", list(by = "party", frame = "economic"), agent_tools)
validate_call("search_hansard",
              list(phrase = "housing; rm -rf /", start_date = "2020-01-01",
                   end_date = "2025-13-01"), agent_tools)
validate_call("delete_files", list(path = "~"), agent_tools)

guardrail_demo <- tibble(
  call = c('summarise_frames(by = "party", frame = "economic")',
           'search_hansard(phrase = "housing; rm -rf /", start_date = "2020-01-01", end_date = "2025-13-01")',
           'delete_files(path = "~")'),
  validation = c(
    paste(validate_call("summarise_frames", list(by = "party", frame = "economic"), agent_tools), collapse = "; "),
    paste(validate_call("search_hansard", list(phrase = "housing; rm -rf /", start_date = "2020-01-01", end_date = "2025-13-01"), agent_tools), collapse = "; "),
    paste(validate_call("delete_files", list(path = "~"), agent_tools), collapse = "; ")
  )
)
write_md_table(guardrail_demo |> mutate(across(everything(), md_display)),
               w10_path("outputs", "tab_guardrails.md"))

# ---- 6. The same agent with ellmer (optional, needs Ollama running) -------------
# ellmer runs the loop for you. You keep control with on_tool_request():
# validate, log or reject every call before it runs.
if (requireNamespace("ellmer", quietly = TRUE) && w10_mode() != "cache") {
  library(ellmer)
  chat <- chat_ollama(model = w10_model(), system_prompt = agent_system_prompt,
                      params = params(temperature = 0, seed = 42))
  chat$register_tools(list(
    tool(search_hansard, name = "search_hansard",
         description = agent_tools$search_hansard$description,
         arguments = list(
           phrase = type_string("Phrase to search for"),
           start_date = type_string("First date, YYYY-MM-DD"),
           end_date = type_string("Last date, YYYY-MM-DD"),
           max_results = type_integer("Number of speeches, 1 to 30", required = FALSE)
         )),
    tool(classify_frames, name = "classify_frames",
         description = agent_tools$classify_frames$description,
         arguments = list(max_speeches = type_integer("1 to 30", required = FALSE))),
    tool(summarise_frames, name = "summarise_frames",
         description = agent_tools$summarise_frames$description,
         arguments = list(by = type_enum(c("party", "overall"), "Grouping")))
  ))
  n_calls <- 0
  ellmer_log <- list()
  chat$on_tool_request(function(request) {
    n_calls <<- n_calls + 1
    problems <- validate_call(request@name, request@arguments, agent_tools)
    ellmer_log[[n_calls]] <<- tibble(call = n_calls, tool = request@name,
                                     arguments = as.character(jsonlite::toJSON(request@arguments, auto_unbox = TRUE)),
                                     problems = paste(problems, collapse = "; "))
    if (n_calls > 8) tool_reject("Step limit reached.")
    if (length(problems) > 0) tool_reject(paste(problems, collapse = "; "))
  })
  chat$chat(task)
  list_rbind(ellmer_log)
}
