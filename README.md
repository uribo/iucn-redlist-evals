IUCN Red List Evals (Source for arXiv preprint)
======

Evaluating Large Language Models for IUCN Red List Species Information — source code, data prep, tasks, and analysis used in the preprint:

Uryu, S. (2025). Evaluating Large Language Models for IUCN Red List Species Information. arXiv:2510.02830. https://doi.org/10.48550/ARXIV.2510.02830


## Overview

- Purpose: Build reproducible evaluation tasks and analyses to assess LLMs on species information central to the IUCN Red List: taxonomy, Red List category, geographic distribution, and threats.
- Data sources: IUCN Red List API for assessments (2022–2024) and GBIF Backbone Taxonomy for distractor generation in taxonomy tasks.
- Tasks (Inspect AI):
  - Taxonomy (phylogenetic distractors) and Taxonomy (random distractors)
  - Red List category (IUCN category code)
  - Geographic distribution (country lists)
  - Threat identification (IUCN threat categories)
- Analysis (R targets): Parse Inspect AI logs, compute task-specific metrics, partial scoring for adjacent Red List categories, summary tables, GLMM-based statistics, and figures.


## Repository Structure

- `redlist-eval/taxon.py`: Inspect AI taxonomy tasks with custom solver and partial scorer.
- `redlist-eval/rl_category.py`: Red List category task using `match()` scorer.
- `redlist-eval/locations.py`: Geographic distribution task with custom scorer and approved country list.
- `redlist-eval/rl_threats.py`: Threat identification task and scorer variants.
- `_targets.R`: Main R targets pipeline assembling datasets, parsing logs, computing metrics, and producing outputs.
- `R/`: R helpers for metrics, data prep, partial scoring, GLMM, etc. Examples: `R/metrics.R`, `R/task2_partial_scoring.R`, `R/gbif.R`.
- `data-raw/evals/`: Evaluation datasets consumed by Inspect AI (CSV/JSONL).
- `data-raw/backbone-current.zip` and `data-raw/backbone-current/Taxon.tsv`: GBIF Backbone snapshot and extracted Taxon table.
- `.env.sample` and `.Renviron.sample`: Example environment variable files for Python/Inspect and R/API keys.
- `pyproject.toml`: Python project metadata and dependencies (Inspect AI, OpenAI, Anthropic, Google GenAI, Jupyter, pyprojroot).
- `renv/`, `renv.lock`, `.Rprofile`: R environment management via renv.
- `_targets/` and `logs/`: Targets cache/objects and Inspect AI logs (created during runs).


### Tasks and Scoring Summary

- Taxonomy (Task 1a, 1b)
  - Inputs: species name, multiple-choice taxonomy options.
  - Distractors: nearest phylogenetic neighbors (1a) or random (1b) from GBIF.
  - Scoring: custom scorer with partial credit when higher ranks match.
  - Files: `redlist-eval/taxon.py`, `data-raw/evals/taxon.jsonl`, `data-raw/evals/taxon_random.jsonl`.
- Red List Category (Task 2)
  - Output: IUCN code (EX, EW, CR, EN, VU, NT, LC, DD; NE handled as not evaluated).
  - Primary scoring via `match()`; partial scoring added in R for adjacent threat levels (±1 step) post-hoc.
  - Files: `redlist-eval/rl_category.py`, `R/task2_partial_scoring.R`, `data-raw/evals/category.csv`.
- Geographic Distribution (Task 3)
  - Output: semicolon-separated countries using an approved list. Custom scorer computes precision/recall/Jaccard and flags “NOT IN APPROVED LIST”.
  - Files: `redlist-eval/locations.py`, `data-raw/evals/country.csv`, `data-raw/countries.txt`.
- Threat Identification (Task 4)
  - Output: semicolon-separated IUCN threat categories.
  - Scoring: exact and flexible variants; repo uses the category-presenting task and exact scorer.
  - Files: `redlist-eval/rl_threats.py`, `data-raw/evals/threats.csv`.


## Dependencies

- Python (3.13+)
  - Core: `inspect-ai>=0.3.116`, `openai`, `anthropic`, `google-genai`, `jupyter`, `pyprojroot` (see `pyproject.toml:1`).
  - Manager: the repo includes `uv.lock`; you can use uv or pip.
- R (tested with 4.5; renv-managed)
  - Targets, dplyr/tidyverse, pointblank, ggplot2, lme4, emmeans, rgbif, iucnredlist, etc. captured in `renv.lock` and loaded via `_targets.R`.
- External services/models
  - IUCN API key for data assembly.
  - Model providers: OpenAI, Anthropic, xAI, and local Ollama models are referenced in the pipelines.


## Setup

- Environment variables
  - Copy `.Renviron.sample` to `.Renviron` and set keys (IUCN, model APIs): `.Renviron.sample`.
  - Copy `.env.sample` to `.env` to configure Inspect AI defaults (log dir and model list): `.env.sample`.
- R environment
  - Open R in the project root. renv auto-activates via `.Rprofile`.
  - Restore packages: `renv::restore()`.
- Python environment
  - With uv: `uv sync`


### Data Preparation (R targets)

- Goal: download/validate GBIF snapshot, query IUCN assessments for 2022–2024, and build evaluation datasets.
- Entry: `_targets.R` (run inside R)
  - Make everything: `targets::tar_make()`
  - Produces/uses:
    - GBIF backbone extraction into `data-raw/backbone-current/` for taxonomy distractors.
    - Evaluation files in `data-raw/evals/` used by Inspect AI tasks: `data-raw/evals/category.csv`, `data-raw/evals/country.csv`, `data-raw/evals/threats.csv`, `data-raw/evals/taxon.jsonl`, `data-raw/evals/taxon_random.jsonl`.
- Notes
  - Requires network access and valid `IUCN_REDLIST_KEY`.
  - Targets use pointblank assertions; mismatches will stop the pipeline with helpful row/column checks.


### Run Evaluations (Inspect AI)

- Ensure `.env` is loaded or export variables in your shell (`INSPECT_LOG_DIR=logs`).
- Example commands (single model):
  - Taxonomy (phylogenetic): `inspect eval redlist-eval/taxon.py:taxon_multiple_question -m openai/gpt-4.1`
  - Taxonomy (random): `inspect eval redlist-eval/taxon.py:taxon_random_question -m anthropic/claude-sonnet-4-20250514`
  - Red List category: `inspect eval redlist-eval/rl_category.py:redlist_category_question -m grok/grok-3`
  - Geographic distribution: `inspect eval redlist-eval/locations.py:geo_distribution_question -m ollama/gemma3:27b`
  - Threats: `inspect eval redlist-eval/rl_threats.py:redlist_threat_factors_with_categories -m ollama/llama3.3:70b`
- Multiple models
  - Either pass `-m` repeatedly or set `INSPECT_EVAL_MODEL` (comma-separated) in `.env.sample:5`.
- Logs
  - Inspect AI writes JSON logs under `logs/` (configurable via `INSPECT_LOG_DIR`). The R pipeline expects one log per task×model combination.


### Analyze Results (R targets)

- Parse logs and compute metrics: `targets::tar_make()`
- Selected targets and outputs:
  - Combined metrics and summaries across tasks/models: `_targets.R:923` (combined via `extract_task_metrics()` in `R/metrics.R:740`).
  - Partial scoring for Task 2 (adjacent categories): `R/task2_partial_scoring.R:1` (applied within the pipeline; no manual file writes).
  - Summary table for the paper: `_targets.R:1328` (`task_performance_summary_table`).
  - Figures (e.g., alluvial for Task 2 adjacency): `_targets.R:2640` (`alluvial_plot`).
  - GLMM and bootstrap analyses (excluding Chromista) helpers: `R/statistical_analysis_no_chromista.R:1`.
- Expectations and checks
  - The pipeline validates counts (e.g., 5 tasks × 5 models = 25 logs) and data integrity with `pointblank`.


### Reproducibility Tips

- Determinism: Enable model determinism where supported; caching in Inspect AI is enabled in taxonomy tasks (`CachePolicy(expiry=None)` in `redlist-eval/taxon.py:354`).
- Locale: Task prompts and outputs assume English. Species names are provided in scientific form in datasets.
- Approved vocabularies: Countries and threat categories are normalized/validated in scorers (`redlist-eval/locations.py:1`, `redlist-eval/rl_threats.py:1`).


## Cite

- Uryu, S. (2025). Evaluating Large Language Models for IUCN Red List Species Information. arXiv:2510.02830. <https://doi.org/10.48550/ARXIV.2510.02830>


## Notes

- API keys are required for data assembly (`.Renviron.sample`) and for proprietary model access.
- If you use open-weight models locally (Ollama), ensure the models are pulled and running.
