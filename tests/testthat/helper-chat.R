# A stand-in for an ellmer Chat object so the non-LLM logic can be tested
# offline. `reply` maps a user prompt to the model's response. Clones share
# one log, which records the system prompt, every user prompt, and the
# largest number of turns sent through any single chat object.
fake_chat <- function(reply) {
  log <- new.env()
  log$system <- NULL
  log$prompts <- character()
  log$max_turns <- 0

  new_chat <- function() {
    self <- structure(new.env(), class = "Chat")
    turns <- 0
    self$log <- log
    self$clone <- function(deep = FALSE) new_chat()
    self$set_system_prompt <- function(value) {
      log$system <- value
      invisible(self)
    }
    self$chat <- function(...) {
      prompt <- paste0(...)
      turns <<- turns + 1
      log$max_turns <- max(log$max_turns, turns)
      log$prompts <- c(log$prompts, prompt)
      reply(prompt)
    }
    self
  }
  new_chat()
}

# Reply by looking the prompt's payload up in a named vector.
reply_from <- function(map, prefix = "Now process: ") {
  function(prompt) unname(map[[sub(prefix, "", prompt, fixed = TRUE)]])
}

# Tests that need a real model run only where one is available.
skip_if_no_ollama <- function() {
  skip_on_cran()
  skip_if_not_installed("ellmer")
  skip_if(Sys.which("ollama") == "", "ollama is not installed")
}
