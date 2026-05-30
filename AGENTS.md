# Agent & LLM Guide

This repository holds the data and code for a published research paper. If you
are an AI agent or LLM working in this repo, start here.

## What this is

- **Paper:** Pre-Registered Interim Analysis Designs (PRIADs): Increasing the Cost-Effectiveness of Hypothesis Testing
- **Authors:** Quentin André, Nicholas S. Reinholtz
- **Published in:** Journal of Consumer Research (2024)
- **DOI:** https://doi.org/10.1093/jcr/ucae028
- **Paper page:** https://quentinandre.net/publications/priad/
- **Citation:** see `CITATION.cff` — cite the **article**, not the repository.

## Layout

`README.md` is the authoritative description of the contents. In brief:
`PRIApp/` is the companion app (R); `Reproducing_JCR_Results.R` re-analyzes the
JCR studies; `Figure*.R` generate the figures; `WebAppendix_*` produce the web
appendix; `JCR_Papers.zip` bundles the reproduced studies' data and code (unzip
before running the reproduction).

## Reproducing the analysis

This project is **R** (plus a Quarto web appendix), not Python.

- Unzip `JCR_Papers.zip` before running `Reproducing_JCR_Results.R`.
- `Reproducing_JCR_Results.R` is **computationally intensive** — the 1,000-loop
  run takes ~10 hours on a 16-core machine. The pre-computed output is provided
  as `JCR_Results_Reproduced_N1000_20240409.csv`; prefer it unless a fresh run
  is explicitly requested.
- `PRIApp/` is an RStudio project (`PRIApp.Rproj`) with its own user manual.

## Conventions & gotchas for agents

- **Office files:** `.docx` (e.g., `WebAppendix.docx`) is binary — do not read
  it directly. Convert first (e.g., `pandoc file.docx -t markdown`).
- **Don't launch the 10-hour reproduction** to "check" something — use the
  provided pre-computed CSVs.

## License

- Original **code** authored for this project (the PRIApp, reproduction and
  figure scripts): MIT (see `LICENSE`).
- Original **text and figures**: CC-BY-4.0 (see `LICENSE-CC-BY-4.0.txt`).
- The **reproduced JCR studies' data and code** in `JCR_Papers.zip` are the work
  of their respective authors and remain under their original licenses and terms.
