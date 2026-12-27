# install.packages(c("httr", "jsonlite", "dplyr", "readr", "lubridate", "rvest"))

library(jsonlite)
library(dplyr)
library(lubridate)
library(rvest)

if (!requireNamespace("httr", quietly = TRUE)) {
  install.packages("httr")
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

# 1. Load CBK HTML-table .xls into long format
xls_path <- file.choose()
# Or set explicitly:
# xls_path <- "C:/Users/user/Downloads/daily-kes-exchange-rates-2026-12-21 (1).xls"

raw_tbl <- read_html(xls_path) |>
  html_table(header = TRUE) |>
  first()

cbk <- raw_tbl |>
  transmute(
    date = dmy(Date),
    currency = toupper(trimws(Currency)),
    rate = suppressWarnings(as.numeric(`Exchange Rate`))
  ) |>
  filter(!is.na(date), !is.na(rate)) |>
  arrange(currency, date)

# 2. Helper to normalize common aliases to CBK labels
normalize_currency <- function(x) {
  key <- toupper(trimws(x))
  aliases <- c(
    "USD" = "US DOLLAR",
    "USD/KES" = "US DOLLAR",
    "USD_KES" = "US DOLLAR",
    "EUR" = "EURO",
    "EUR/KES" = "EURO",
    "EUR_KES" = "EURO",
    "GBP" = "STERLING POUND",
    "GBP/KES" = "STERLING POUND",
    "GBP_KES" = "STERLING POUND",
    "CNY" = "CHINESE YUAN",
    "CNY/KES" = "CHINESE YUAN",
    "CNY_KES" = "CHINESE YUAN"
  )
  if (key %in% names(aliases)) aliases[[key]] else key
}

# 3. Real R calculation tool
get_period_stats <- function(currency, start_date, end_date) {
  curr <- normalize_currency(currency)
  d_start <- suppressWarnings(as.Date(start_date))
  d_end <- suppressWarnings(as.Date(end_date))
  
  if (is.na(d_start) || is.na(d_end)) {
    return(list(error = "Invalid start_date or end_date. Use YYYY-MM-DD."))
  }
  
  sub <- cbk |>
    filter(currency == curr, date >= d_start, date <= d_end) |>
    arrange(date)
  
  if (nrow(sub) == 0) {
    return(list(
      error = paste0("No rows for ", curr, " between ", d_start, " and ", d_end, " (check weekends/holidays)."),
      available_currencies = sort(unique(cbk$currency))
    ))
  }
  
  rets <- diff(log(sub$rate))
  list(
    currency = curr,
    n_obs = nrow(sub),
    start_obs = as.character(min(sub$date)),
    end_obs = as.character(max(sub$date)),
    mean = mean(sub$rate),
    sd_level = if (nrow(sub) > 1) sd(sub$rate) else NA_real_,
    sd_log_return = if (length(rets) > 1) sd(rets) else NA_real_,
    min = min(sub$rate),
    max = max(sub$rate)
  )
}

# 4. Ollama tool schema, client, and runner
ollama_tools <- list(list(
  type = "function",
  `function` = list(
    name = "get_period_stats",
    description = "Compute summary stats for a CBK currency over a date range.",
    parameters = list(
      type = "object",
      properties = list(
        currency = list(type = "string", description = "e.g. US DOLLAR, EURO, STERLING POUND, CHINESE YUAN"),
        start_date = list(type = "string", description = "YYYY-MM-DD"),
        end_date = list(type = "string", description = "YYYY-MM-DD")
      ),
      required = c("currency", "start_date", "end_date")
    )
  )
))

call_ollama <- function(messages, tools = NULL, model = "qwen3:8b", timeout_sec = 600) {
  body <- list(
    model = model,
    messages = messages,
    stream = FALSE,
    think = FALSE,
    keep_alive = "30m"
  )
  if (!is.null(tools)) body$tools <- tools
  
  resp <- httr::POST(
    url = "http://localhost:11434/api/chat",
    body = jsonlite::toJSON(body, auto_unbox = TRUE),
    httr::content_type_json(),
    httr::timeout(timeout_sec)
  )
  
  httr::stop_for_status(resp)
  jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"), simplifyVector = FALSE)
}

run_agent <- function(question, use_tools = TRUE, model = "qwen3:8b") {
  msgs <- list(
    list(
      role = "system",
      content = if (use_tools) {
        "Always call get_period_stats for dataset calculations. Never guess numbers."
      } else {
        "Answer concisely. Do not claim access to local files."
      }
    ),
    list(role = "user", content = question)
  )
  
  for (step in 1:4) {
    resp <- call_ollama(msgs, tools = if (use_tools) ollama_tools else NULL, model = model)
    msg <- resp$message
    msgs <- append(msgs, list(msg))
    
    if (is.null(msg$tool_calls) || length(msg$tool_calls) == 0) {
      return(list(answer = msg$content, messages = msgs))
    }
    
    for (tc in msg$tool_calls) {
      args <- tc$`function`$arguments
      res <- tryCatch(
        get_period_stats(
          currency = args$currency %||% "",
          start_date = args$start_date %||% "",
          end_date = args$end_date %||% ""
        ),
        error = function(e) list(error = conditionMessage(e))
      )
      msgs <- append(msgs, list(list(
        role = "tool",
        name = tc$`function`$name,
        content = toJSON(res, auto_unbox = TRUE)
      )))
    }
  }
  
  list(answer = "Max tool steps reached.", messages = msgs)
}

# 5. Smoke test
get_period_stats("US DOLLAR", "2026-11-01", "2026-11-30")$mean
t0 <- run_agent("What was the average USD/KES rate in November 2026?", use_tools = FALSE)
print(t0$answer)

t1 <- run_agent("What was the average USD/KES rate in November 2026?", use_tools = TRUE)
str(t1$messages)
print(t1$answer)

# 6. Evaluation harness (10 Questions)
eval_set <- tibble::tribble(
  ~id, ~question, ~currency, ~start_date, ~end_date, ~metric,
  1,  "What was the average USD/KES rate in November 2026?", "US DOLLAR", "2026-11-01", "2026-11-30", "mean",
  2,  "What was the highest EUR/KES rate in October 2026?", "EURO", "2026-10-01", "2026-10-31", "max",
  3,  "What was the lowest GBP/KES rate in November 2026?", "STERLING POUND", "2026-11-01", "2026-11-30", "min",
  4,  "What was the standard deviation of the daily CNY/KES rate level in November 2026?", "CHINESE YUAN", "2026-11-01", "2026-11-30", "sd_level",
  5,  "What was the daily log-return volatility (sd_log_return) of USD/KES in October 2026?", "US DOLLAR", "2026-10-01", "2026-10-31", "sd_log_return",
  6,  "How many trading observations exist for EUR/KES between 2026-12-01 and 2026-12-18?", "EURO", "2026-12-01", "2026-12-18", "n_obs",
  7,  "What was the average GBP/KES rate between 2026-09-01 and 2026-09-30?", "STERLING POUND", "2026-09-01", "2026-09-30", "mean",
  8,  "What was the maximum USD/KES rate between 2026-01-01 and 2026-06-30?", "US DOLLAR", "2026-01-01", "2026-06-30", "max",
  9,  "What was the average CNY/KES rate between 2026-12-01 and 2026-12-18?", "CHINESE YUAN", "2026-12-01", "2026-12-18", "mean",
  10, "What was the USD/KES rate on Saturday, December 5, 2026?", "US DOLLAR", "2026-12-05", "2026-12-05", "error_check"
)

get_truth <- function(curr, s, e, metric) {
  res <- get_period_stats(curr, s, e)
  if (!is.null(res$error)) return(paste("ERROR:", res$error))
  if (metric == "error_check") {
    return(paste0("FOUND n_obs=", res$n_obs, ", rate=", round(res$mean, 6)))
  }
  as.character(round(res[[metric]], 6))
}

results <- eval_set |>
  rowwise() |>
  mutate(
    ground_truth = get_truth(currency, start_date, end_date, metric),
    llm_without_tools = {
      cat("Running Q", id, "(without tools)...\n")
      run_agent(question, use_tools = FALSE)$answer
    },
    llm_with_tools = {
      cat("Running Q", id, "(with tools)...\n")
      run_agent(question, use_tools = TRUE)$answer
    }
  ) |>
  ungroup()

write.csv(
  results |> select(id, question, ground_truth, llm_without_tools, llm_with_tools),
  "cbk_llm_eval_results.csv",
  row.names = FALSE
)

cat("Done! Saved to cbk_llm_eval_results.csv\n")