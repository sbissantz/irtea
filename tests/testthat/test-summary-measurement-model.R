# Strings with umlauts use \u escapes; `# fmt: skip` keeps the formatter from
# changing them.
# fmt: skip
umlaut <- "\u00e4"
# the message without its umlauts, which the C locale cannot show
older_version <- "Version von simulate_model()"

test_that("summary() shows the stored parameters of every model", {
  set.seed(40)
  for (size in 3:6) {
    for (model in models) {
      for (idealized in c(FALSE, TRUE)) {
        x <- simulate_model(model, n_items = size, idealized = idealized)
        s <- summary(x)
        expect_s3_class(s, "summary.measurement_model")
        expect_identical(s$model, model)
        expect_identical(s$name, make_model_name(model))
        expect_identical(s$parameters$Achsenabschnitt, unname(x$alpha))
        expect_identical(s$parameters$Ladung, unname(x$lambda))
        expect_identical(s$parameters$Fehlervarianz, unname(x$error_var))
        expect_identical(rownames(s$parameters), names(x$alpha))
        expect_null(s$n)

        printed <- capture.output(returned <- expect_invisible(print(s)))
        expect_identical(returned, s)
        expect_identical(printed[1], paste("Modell:", make_model_name(model)))
        expect_length(printed, size + 3)
      }
    }
  }
})

test_that("summary() prints the parameters with two decimals", {
  x <- simulate_model("essentially_tau_equivalent", idealized = TRUE)
  printed <- capture.output(summary(x))
  expect_identical(
    printed[-1],
    c(
      "",
      "   Achsenabschnitt Ladung Fehlervarianz",
      "x1            4.20   0.70          0.10",
      "x2            3.00   0.70          0.30",
      "x3            1.80   0.70          0.60"
    )
  )
  expect_match(printed[1], "^Modell: essenziell tau-")
})

test_that("models have the lecture's names, one per model", {
  expect_identical(names(model_names), models)
  expect_identical(make_model_name("parallel"), "parallel")
  expect_identical(
    make_model_name("essentially_parallel"),
    "essenziell parallel"
  )
  expect_identical(make_model_name("tau_congeneric"), "tau-kongenerisch")
  if (!is.na(iconv(umlaut, "UTF-8", ""))) {
    equivalent <- paste0("tau-", umlaut, "quivalent")
    expect_identical(make_model_name("tau_equivalent"), equivalent)
    expect_identical(
      make_model_name("essentially_tau_equivalent"),
      paste("essenziell", equivalent)
    )
    x <- simulate_model("tau_equivalent", idealized = TRUE)
    expect_output(print(summary(x)), paste("Modell:", equivalent), fixed = TRUE)
  }
})

test_that("plot titles write tau as a Greek letter, parallel models without", {
  shown <- if (is.na(iconv(umlaut, "UTF-8", ""))) "ae" else umlaut
  equivalent <- paste0("-", shown, "quivalent")
  expect_identical(make_model_title("parallel"), "parallel")
  expect_identical(
    make_model_title("essentially_parallel"),
    "essenziell parallel"
  )
  expect_identical(
    make_model_title("tau_equivalent"),
    bquote(tau * .(equivalent))
  )
  expect_identical(
    make_model_title("essentially_tau_equivalent"),
    bquote("essenziell " * tau * .(equivalent))
  )
  expect_identical(
    make_model_title("tau_congeneric"),
    quote(tau * "-kongenerisch")
  )
})

test_that("print() of a model still shows only means and covariances", {
  x <- simulate_model("essentially_tau_equivalent", idealized = TRUE)
  expect_identical(
    capture.output(print(x)),
    c(
      "             x1   x2   x3",
      "Mittelwert 4.20 3.00 1.80",
      "x1         0.59          ",
      "x2         0.49 0.79     ",
      "x3         0.49 0.49 1.09"
    )
  )
  set.seed(44)
  for (model in models) {
    for (n in list(NULL, 50)) {
      printed <- capture.output(print(simulate_model(model, n = n)))
      expect_no_match(
        printed,
        "Modell|tau|parallel|kongenerisch|essenziell|Ladung|Stichprobe"
      )
    }
  }
})

test_that("summary() of a sample names its size and shows the true values", {
  set.seed(41)
  x <- simulate_model("tau_congeneric", n_items = 4, n = 300)
  s <- summary(x)
  expect_identical(s$n, 300)
  expect_identical(s$parameters$Achsenabschnitt, unname(x$alpha))
  expect_identical(s$parameters$Ladung, unname(x$lambda))
  expect_identical(s$parameters$Fehlervarianz, unname(x$error_var))
  printed <- capture.output(print(s))
  expect_identical(
    printed[2],
    "Stichprobe mit n = 300; die Parameter stammen aus dem Modell, nicht aus der Stichprobe."
  )
  expect_length(printed, 4 + 4)

  large <- summary(simulate_model("parallel", n = 1e5))
  expect_output(print(large), "n = 100000;", fixed = TRUE)

  ideal_sample <- simulate_model("tau_congeneric", n = 50, idealized = TRUE)
  ideal <- simulate_model("tau_congeneric", idealized = TRUE)
  expect_identical(
    summary(ideal_sample)$parameters,
    summary(ideal)$parameters
  )
})

test_that("summary() uses no random numbers", {
  set.seed(43)
  x <- simulate_model("tau_congeneric", n_items = 5, n = 30)
  before <- .Random.seed
  capture.output(print(summary(x)))
  expect_identical(.Random.seed, before)
})

test_that("objects without the model's parameters stop with a clear message", {
  set.seed(42)
  x <- simulate_model("parallel")
  old <- unclass(x)[c("model", "means", "cov", "n")]
  old <- structure(old, class = "measurement_model")
  expect_error(summary(old), older_version, fixed = TRUE)
  expect_error(summary(old), "`object`", fixed = TRUE)
  expect_error(summary(old), "die summary() braucht", fixed = TRUE)
  # the plot keeps its own wording
  expect_error(plot(old), "`x`", fixed = TRUE)
  expect_error(plot(old), "die plot() braucht", fixed = TRUE)

  old_sample <- simulate_model("parallel", n = 20)
  old_sample[c("alpha", "lambda", "error_var", "eta")] <- NULL
  expect_error(summary(old_sample), older_version, fixed = TRUE)

  broken <- x
  broken$eta <- 1:5
  expect_error(summary(broken), older_version, fixed = TRUE)
})
