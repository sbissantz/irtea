answers_from <- function(...) {
  queue <- c(...)
  function(prompt) {
    answer <- queue[1]
    queue <<- queue[-1]
    answer
  }
}

test_that("play_roulette() needs an interactive session", {
  expect_error(play_roulette(), "interaktive")
})

test_that("each round records the model and whether the answer was right", {
  set.seed(6)
  played <- NULL
  capture.output(
    played <- run_roulette(
      3,
      n_items = 3:6,
      n = NULL,
      read = answers_from("a", "b", "c")
    )
  )
  expect_equal(nrow(played), 3)
  expect_equal(played$answer, c("a", "b", "c"))
  expect_equal(
    played$correct,
    played$answer == names(model_letters)[match(played$model, model_letters)]
  )
})

test_that("invalid input is asked again and q ends the game", {
  set.seed(7)
  played <- NULL
  output <- capture.output(
    played <- run_roulette(
      5,
      n_items = 3,
      n = NULL,
      read = answers_from("x", "A", "q")
    )
  )
  expect_true(any(grepl("Bitte tippen Sie", output)))
  expect_equal(nrow(played), 1)
  expect_equal(played$answer, "a")
})

test_that("the default is one round, without round number or score", {
  expect_identical(formals(play_roulette)$rounds, 1)
  set.seed(3)
  played <- NULL
  output <- capture.output(
    played <- run_roulette(1, n_items = 3:6, n = NULL, read = answers_from("e"))
  )
  expect_no_match(output, "Runde|Sie haben")
  expect_true(any(grepl("^(Richtig!|Leider falsch)", output)))
  expect_identical(output[1], "")
  expect_identical(
    played,
    data.frame(model = "tau_congeneric", answer = "e", correct = TRUE)
  )
})

test_that("several rounds show each round's number and the score", {
  set.seed(8)
  output <- capture.output(
    run_roulette(2, n_items = 3:6, n = NULL, read = answers_from("e", "d"))
  )
  expect_identical(
    grep("^Runde", output, value = TRUE),
    c("Runde 1 von 2", "Runde 2 von 2")
  )
  expect_identical(
    output[length(output)],
    "Sie haben 0 von 2 Messmodellen richtig erkannt."
  )

  # quitting early still ends with the score
  set.seed(7)
  output <- capture.output(
    run_roulette(5, n_items = 3, n = NULL, read = answers_from("a", "q"))
  )
  expect_identical(
    output[length(output)],
    sprintf(
      "Sie haben %d von 1 Messmodellen richtig erkannt.",
      sum(grepl("^Richtig!", output))
    )
  )
})

test_that("choices and feedback name the models as the shared list does", {
  choices <- strsplit(make_choices_text(), "\n", fixed = TRUE)[[1]]
  expect_identical(
    choices[-1],
    paste0("(", names(model_letters), ") ", model_names[model_letters])
  )
  for (model in models) {
    expect_true(endsWith(
      explain_model(model),
      paste0(": ", model_names[[model]], ".")
    ))
  }
})

test_that("n_items outside 3 to 6 stops the game", {
  expect_error(
    run_roulette(1, n_items = 2:3, n = NULL, read = answers_from("a")),
    "3 bis 6"
  )
})
