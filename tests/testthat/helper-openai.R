# A stand-in for start_chat_request() that answers each request at once with
# `answer(prompt)`, a parsed API response.
chat_answers <- function(answer) {
  function(pool, url, api_key, body, done, fail) {
    prompt <- jsonlite::fromJSON(body, simplifyVector = FALSE)$messages[[2]]$content
    json <- jsonlite::toJSON(answer(prompt), auto_unbox = TRUE)
    done(list(status_code = 200L, headers = list(), content = charToRaw(enc2utf8(json))))
  }
}
