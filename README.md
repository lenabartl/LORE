# LORE – LLM classification Of Regimen Exceptions

Analysis code for the study *Prompt design and its generalization across languages and models for LLM-based classification of multi-tablet antiretroviral regimens* (Swiss HIV Cohort Study, University Hospital Zurich).

We classified the clinical reason why 376 people with HIV were on a multi-tablet antiretroviral regimen (MTR), using locally hosted large language models (LLMs) and 96 prompt versions built factorially from modular components. Accuracy was compared against a physician reference standard, and a 44-prompt subset was re-run in English and with a second model.

> **No patient data are included in this repository.** Chart PDFs, LLM outputs and the reference standard contain sensitive health information and stay on hospital infrastructure.

## Study design

| Run | Model | Prompt language | Prompt versions |
|---|---|---|---|
| Primary Run | gpt-oss:120b (MXFP4) | German | 96 |
| Language Run | gpt-oss:120b (MXFP4) | English | 44 |
| Model Run | Qwen3.6-35B-A3B (Q4_K_M) | German | 44 |

Charts were in German in all runs. All models ran via Ollama at temperature 0 and returned JSON (`label` + one-sentence rationale).

**Prompt components** (4 × 8 × 3 = 96 versions):
- Role: No Role, Data Abstractor Role, ID Physician Role, Coding Specialist Role (`role_0`–`role_3`)
- Add-ons, each present or absent: step-by-step reasoning, rules, Instructions
- Worked examples: 0, 1 or 3

**Reference categories** (priority order): a long-acting therapy > b resistance > c detectable viral load > d side effects > e patient preference > f unclear

## Repository structure

```
lore_structure.R        # 1. organise raw outputs, build manifest + reference standard, check coverage
LORE_final_analysis.R   # 2. all analyses, figures and tables (Part A: per run, Part B: run comparisons)
prompts/                # prompt components in German and English
README.md
```

Chart text extraction and LLM requests were done with the in-house Python package **docflow** (separate repository).

## Workflow

1. **Classification** – run docflow for each prompt version; it writes one result CSV per version.
2. **Structure** – set `lore_root` in `lore_structure.R` and run it. It copies results into `runs/run1–run3`, keeps the latest runtime log per version, and writes `manifest.csv` and `reference_standard.csv`.
3. **Analysis** – set `lore_dir` in `LORE_final_analysis.R` and run it section by section:
   - Sections 0–3: load and prepare data (all runs)
   - Part A: per-run analysis (set `run_a`)
   - Part B: run comparisons (set `comparison` to `"language"` or `"model"`)

   Figures go to `figures/`, tables to `tables/`. Set `save_output <- FALSE` to view results without overwriting files.

Expected local layout (not in the repository):

```
LORE/
├── runs/
│   ├── run1/ run2/ run3/          # one result CSV per prompt version
│   ├── runtimes/                  # runtime logs, Primary + Language Run
│   └── runtimes_run3/             # runtime logs, Model Run
├── labels.csv                     # physician labels
├── reference_standard.csv         # written by lore_structure.R
├── manifest.csv                   # written by lore_structure.R
├── figures/  tables/              # written by the analysis script
```

### Note on category letters

Files on disk (results, `labels.csv`, `reference_standard.csv`) use the **original** category letters. The analysis script recodes them once after loading, so that a–f follow the priority ranking:

| On disk | e | a | b | c | f | d |
|---|---|---|---|---|---|---|
| In manuscript | a | b | c | d | e | f |

## Requirements

R ≥ 4.3 with `data.table`, `ggplot2`, `scales`, `broom`, `lme4`, `marginaleffects`, `patchwork`, and optionally `gt` (tables are skipped if it is not installed).

```r
install.packages(c("data.table", "ggplot2", "scales", "broom", "lme4",
                   "marginaleffects", "patchwork", "gt"))
```

## Citation

Bartl L, et al. [Title]. *J Am Med Inform Assoc*. [Year; in submission].

## Contact

Lena Bartl – Department of Infectious Diseases and Hospital Epidemiology, University Hospital Zurich
