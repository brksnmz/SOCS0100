# Week 10 scripts: LLMs as measurement instruments and a first AI agent

Run the scripts **in order** from the `week10` folder (or from the repository
root). Each script loads its packages with `pacman` and sources `functions.R`.

| Script | Step | Needs |
|--------|------|-------|
| `functions.R` | Helper functions: Hansard/Members API (`httr2`), Ollama API with caching, codebook prompts, structured output, validation, metrics | - |
| `01_collect_hansard.R` | Collect House of Commons speeches about housing; party at the date of the speech; stratified sample | internet (or the cache in `data/api_cache/`) |
| `02_classify_one.R` | Next-token probabilities; first request; classify one speech with a JSON schema; `ellmer` version | Ollama (or the cache) |
| `03_annotate.R` | Annotate all sampled speeches with `purrr` (zero-shot and few-shot) | Ollama (or the cache) |
| `04_compare_parties.R` | Frame shares by party, confidence intervals and a chi-squared test (all in R) | - |
| `05_evaluate.R` | Evaluation against human reference labels: accuracy, precision, recall, F1, confusion matrices, repeated-run and between-model agreement | Ollama (or the cache) |
| `06_agent.R` | A tool-calling agent with restricted tools, validated arguments, a step limit and an audit log; `ellmer` version | Ollama (or the cache) |

## Modes

```r
options(w10.mode = "cache")  # offline: replay stored responses only
options(w10.mode = "auto")   # default: use the cache, call the API for anything new
options(w10.mode = "live")   # always call the API (refreshes the cache)
```

Other options:

```r
options(w10.model = "qwen2.5:1.5b")           # a different Ollama model
options(w10.ollama_hw = list(num_gpu = 0))    # run on CPU if the GPU runs out of memory
Sys.setenv(OLLAMA_BASE_URL = "http://localhost:11434")
```

## Regenerating the teaching materials

The website does not run any of this code. The figures and tables it shows are
written to `../outputs/` by the scripts. To update them, for example after
editing `data/benchmark.csv`, run (offline, in seconds):

```r
options(w10.mode = "cache")
for (s in c("02_classify_one", "03_annotate", "04_compare_parties",
            "05_evaluate", "06_agent")) {
  source(file.path("scripts", paste0(s, ".R")))
}
```

and then render the website as usual.

Notes:

* The validity checks in `05_evaluate.R` (per-class metrics, confusion
  matrices, accuracy by party, frame distribution) are computed for design B
  (`qwen2.5:3b`, zero-shot + codebook), the instrument used for the party
  comparison in `03`/`04`, not for the design with the highest F1.
* `evidence_verbatim` counts a quotation as verbatim if, after normalising
  case, punctuation and quotation marks, it appears in the speech; "..." may
  join several verbatim parts.
* The `ellmer` blocks in `02` and `06` are skipped in cache mode (ellmer calls
  are not cached by `functions.R`).

## Software used to produce the cached outputs

R 4.5.3, httr2 1.3.0, purrr 1.2.2, dplyr 1.2.1, ggplot2 4.0.5, ellmer 0.5.2,
Ollama 0.17.7 (CPU inference on an Apple M2 laptop), models `qwen2.5:3b`,
`qwen2.5:1.5b` and `gemma3:4b` (Q4_K_M quantisation, from the Ollama library;
exact digests in `data/model_versions.csv`), December 2026. All model outputs
were generated with temperature 0 and seed 42 unless stated otherwise. GPU
(Metal) inference crashed on the 8 GB test machine, so `num_gpu = 0` was used;
this setting is not part of the cache key.
