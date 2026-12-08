test_that("emend_fct_match map messy data to correct levels", {
  skip_if_no_ollama()
  chat_mock <- ellmer::chat_ollama(model = "llama3.1:8b", seed = 0, echo = "none")

  truth_1 <- factor(c("UK", "USA", "Canada", "UK", "USA", "Canada", "UK", "USA", "NZ",
               "NZ", "Australia", "NZ", "UK", "UK", "UK", "USA", "UK", "Australia",
               "USA", "Australia"), levels = c("UK", "USA", "Canada", "Australia", "NZ"))
  result_1 <- emend_fct_match(messy$country, levels = c("UK", "USA", "Canada", "Australia", "NZ"), chat = chat_mock)
  expect_equal(result_1, truth_1)
})

test_that("emend_fct_match gives the same result for factor and character input", {
  lvls <- c("UK", "USA", "Canada", "Australia", "NZ")
  x <- c("UK", "US", "Canada", "New Zealand", "Australia", "US")
  chat <- fake_chat(reply_from(c(US = "USA", "New Zealand" = "NZ")))
  truth <- factor(c("UK", "USA", "Canada", "NZ", "Australia", "USA"), levels = lvls)

  expect_equal(emend_fct_match(x, levels = lvls, chat = chat), truth)
  expect_equal(emend_fct_match(factor(x), levels = lvls, chat = chat), truth)
})
