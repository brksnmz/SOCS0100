# Week 10 data

Running example: *How do British MPs frame the housing crisis in parliamentary debates?*

All files were produced by the scripts in `../scripts/`. Every external response
(Hansard API, Members API, Ollama) is cached here so that the whole pipeline,
and the website, can be reproduced **offline**, without API keys or a running LLM.

| File | Created by | Content |
|------|-----------|---------|
| `api_cache/*.json.gz` | `01_collect_hansard.R` (and `06_agent.R`) | Raw, gzip-compressed JSON responses from the Hansard API (`hansard-api.parliament.uk`) and the Members API (`members-api.parliament.uk`). File name = hash of the request URL. |
| `api_cache/lab_files.txt` | written when the materials were prepared | The 21 cached responses that the lab's Part 1 examples and `06_agent.R` need. The download code in the lab fetches only these, so students can work offline without the whole 10 MB cache. Regenerate it if you change those examples. |
| `speeches.csv` | `01_collect_hansard.R` | 263 House of Commons contributions (9 July 2024 to 30 November 2026) made in debates about housing, 40-600 words, party at the date of the speech, stratified sample of up to 50 per party. HTML removed. |
| `member_affiliations.csv` | `01_collect_hansard.R` | Party affiliation histories of the MPs in the sampling frame (Members API). |
| `corpus_counts.csv` | `01_collect_hansard.R` | Size of the sampling frame by party and use of the phrase "housing crisis". |
| `codebook.csv` | written by hand | Eight housing-policy frames in the semi-structured format of Halterman and Keith (2026): label, definition, clarification, negative clarification, positive and negative example. |
| `fewshot_examples.csv` | hand-coded | Eight short contributions (one per frame), drawn from the sampling frame but **outside** the 263 sampled speeches, used for few-shot prompts. |
| `benchmark.csv` | hand-coded | Reference labels for 40 of the sampled speeches (stratified by party), with the coder's confidence and a note. |
| `llm_cache.jsonl` | `02`-`06` scripts | One JSON record per LLM request: cache key, model, settings, time, raw message returned by the model, token counts. |
| `annotations.csv` | `03_annotate.R` | LLM labels for the 263 speeches under two prompt designs, with validation flags. |
| `benchmark_predictions.csv` | `05_evaluate.R` | LLM labels for the 40 benchmark speeches under every evaluated design and repeated runs. |
| `agent_log.csv`, `agent_transcript.json` | `06_agent.R` | Audit trail and complete message history of the agent run. |
| `model_versions.csv` | `02_classify_one.R` (live runs only) | Exact model files used (Ollama digest, size, quantisation), so the annotation can be reproduced with the same weights. |

## Status of the reference labels (please read)

The reference labels in `benchmark.csv` and `fewshot_examples.csv` are a
**draft** coding prepared by the module team with AI assistance, following
`codebook.csv` (`coder = "draft_reference"`, `verified = FALSE`). They must be
checked by a human coder before they are treated as a human-annotated gold
standard. After checking, set `coder` to the coder's initials and `verified`
to `TRUE`, then re-run `scripts/05_evaluate.R` (offline, seconds) to update all
metrics, figures and tables used on the website.

Ideally, a second person codes the same 40 speeches independently, and the
inter-coder agreement (Cohen's kappa, `cohen_kappa()` in `functions.R`) is
reported alongside the LLM results.

## Licences and terms

* Hansard and Members data: Contains Parliamentary information licensed under the
  Open Parliament Licence v3.0 (see [parliament.uk copyright](https://www.parliament.uk/site-information/copyright/)).
* Model outputs were produced with open-weight models served locally by Ollama:
  `qwen2.5:3b` (Qwen Research Licence), `qwen2.5:1.5b` (Apache 2.0) and `gemma3:4b`
  (Gemma Terms of Use).
* The replication data of Halterman and Keith (2026) are **not** included here: they
  are distributed in encrypted form on Harvard Dataverse
  ([doi:10.7910/DVN/NUWHQP](https://doi.org/10.7910/DVN/NUWHQP)) to avoid
  contaminating LLM training data.
