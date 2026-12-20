# Chat requests sent concurrently from the main R session on one curl pool, at
# most `workers` at a time. Requests refused for rate limiting (429) or by an
# overloaded gateway (502, 503, 504) are sent again after retry_delay();
# network errors are retried twice. A request may wait up to 30 minutes for the
# first byte of the answer, as reasoning models send nothing while they think.

new_api_queue <- function(config, workers = 1L, max_attempts = 8L) {
  base_url <- config$base_url
  if (is.null(base_url) || !nzchar(base_url)) base_url <- .openai_default_base_url
  queue <- new.env(parent = emptyenv())
  queue$config <- config
  queue$url <- build_chat_completions_url(base_url)
  queue$workers <- max(1L, as.integer(workers))
  queue$max_attempts <- max_attempts
  queue$pool <- curl::new_pool()
  queue$waiting <- list()
  queue$active <- 0L
  queue
}

# `done(response)` gets the parsed answer or an openai_api_error, and may
# submit more requests.
submit_chat <- function(queue, prompt, done) {
  request <- new.env(parent = emptyenv())
  request$body <- chat_request_body(prompt, queue$config$model)
  request$done <- done
  request$attempt <- 0L
  request$network_errors <- 0L
  request$ready_at <- 0
  queue$waiting[[length(queue$waiting) + 1L]] <- request
  invisible(NULL)
}

# Returns when every request, including those submitted by callbacks, is done.
run_api_queue <- function(queue) {
  on.exit(
    for (handle in curl::multi_list(queue$pool)) curl::multi_cancel(handle),
    add = TRUE
  )
  repeat {
    send_ready_requests(queue)
    if (queue$active == 0L && length(queue$waiting) == 0L) break
    ready_at <- vapply(queue$waiting, function(r) r$ready_at, numeric(1))
    wait <- if (queue$active < queue$workers && length(ready_at) > 0L) {
      max(0, min(ready_at) - as.numeric(Sys.time()))
    } else {
      Inf
    }
    if (queue$active == 0L) {
      openai_sleep(wait)
      # Ready now, even if the sleep returned early.
      queue$waiting[[which.min(ready_at)]]$ready_at <- 0
    } else {
      curl::multi_run(timeout = min(wait, 0.5), poll = TRUE, pool = queue$pool)
    }
  }
  invisible(NULL)
}

send_ready_requests <- function(queue) {
  while (queue$active < queue$workers) {
    now <- as.numeric(Sys.time())
    ready <- which(vapply(queue$waiting, function(r) r$ready_at <= now, logical(1)))
    if (length(ready) == 0L) return(invisible(NULL))
    request <- queue$waiting[[ready[1L]]]
    queue$waiting[[ready[1L]]] <- NULL
    send_request(queue, request)
  }
  invisible(NULL)
}

send_request <- function(queue, request) {
  request$attempt <- request$attempt + 1L
  queue$active <- queue$active + 1L
  start_chat_request(
    queue$pool, queue$url, queue$config$api_key, request$body,
    done = function(response) {
      queue$active <- queue$active - 1L
      on_chat_response(queue, request, response)
    },
    fail = function(message) {
      queue$active <- queue$active - 1L
      on_chat_failure(queue, request, message)
    }
  )
}

on_chat_response <- function(queue, request, response) {
  retryable <- response$status_code %in% c(429L, 502L, 503L, 504L)
  if (retryable && request$attempt < queue$max_attempts) {
    return(retry_later(queue, request, retry_delay(response, request$attempt)))
  }
  request$done(chat_result(response))
}

on_chat_failure <- function(queue, request, message) {
  request$network_errors <- request$network_errors + 1L
  if (request$network_errors <= 2L && request$attempt < queue$max_attempts) {
    return(retry_later(queue, request, 2^request$network_errors))
  }
  request$done(openai_api_error(message))
}

retry_later <- function(queue, request, delay) {
  request$ready_at <- as.numeric(Sys.time()) + delay
  queue$waiting[[length(queue$waiting) + 1L]] <- request
  invisible(NULL)
}

openai_api_error <- function(message) {
  structure(list(message = message), class = "openai_api_error")
}

chat_result <- function(response) {
  code <- response$status_code
  if (code == 200) {
    return(tryCatch(
      http_response_json(response),
      error = function(e) openai_api_error(conditionMessage(e))
    ))
  }
  # Providers put the actionable detail in the body (e.g. "Invalid model name").
  body <- tryCatch(http_response_text(response), error = function(e) "")
  body <- gsub("\\s+", " ", trimws(as.character(body)))
  if (nchar(body) > 300) body <- paste0(substr(body, 1, 300), "...")
  openai_api_error(sprintf("HTTP %s%s", code, if (nzchar(body)) paste0(": ", body) else ""))
}

chat_request_body <- function(prompt, model) {
  jsonlite::toJSON(list(
    model = model,
    messages = list(
      list(
        role = "system",
        content = paste0(
          "You are a precise program-analysis assistant for the R ",
          "language. You decide whether a mutant of an R function is ",
          "semantically equivalent to the original across all possible ",
          "inputs. You are conservative: when equivalence is not ",
          "certain, you answer DONT_KNOW rather than guess. You reply ",
          "with valid JSON only, with no prose or markdown."
        )
      ),
      list(role = "user", content = prompt)
    )
  ), auto_unbox = TRUE)
}

# nocov start
start_chat_request <- function(pool, url, api_key, body, done, fail) {
  handle <- http_handle(url, api_key, body = body, low_speed_time = 1800L)
  curl::multi_add(
    handle,
    done = function(res) done(as_http_response(res)),
    fail = fail,
    pool = pool
  )
}
# nocov end
