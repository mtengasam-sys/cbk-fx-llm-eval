# CBK Daily FX — Local LLM Tool-Calling Evaluation

An R evaluation pipeline that benchmarks a local Ollama model (`qwen3:8b`) on Central Bank of Kenya (CBK) daily KES exchange-rate queries, comparing answers **without tools** versus **with a custom R tool** (`get_period_stats`).

## Files
- `llm.R` — Loads CBK HTML-table `.xls` data, normalizes currency aliases, defines `get_period_stats`, runs the Ollama tool-calling loop, and evaluates 10 questions.
- `cbk_llm_eval_results.csv` — Evaluation output comparing `ground_truth`, `llm_without_tools`, and `llm_with_tools`.

## Requirements
- R packages: `httr`, `jsonlite`, `dplyr`, `readr`, `lubridate`, `rvest`
- [Ollama](https://ollama.com/) running locally on `http://localhost:11434` with `qwen3:8b`:
  ```bash
  ollama pull qwen3:8b
  '''
## How to Run
1. Start Ollama in the background.
2. Open llm.R in RStudio and run it.
3. Select the CBK daily KES .xls file when file.choose() opens (or set xls_path explicitly).
