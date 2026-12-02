all_equal <- function(x) diff(range(x)) < 1e-9
all_distinct <- function(x) !anyDuplicated(round(x, 2))
off_diagonal <- function(m) m[lower.tri(m)]

test_that("each model shows its pattern in the exact moments", {
  set.seed(1)
  for (i in 1:20) {
    parallel <- simulate_model("parallel", n_items = 4)
    expect_true(all_equal(parallel$means))
    expect_true(all_equal(diag(parallel$cov)))
    expect_true(all_equal(off_diagonal(parallel$cov)))

    essentially_parallel <- simulate_model("essentially_parallel", n_items = 4)
    expect_true(all_distinct(essentially_parallel$means))
    expect_true(all_equal(diag(essentially_parallel$cov)))
    expect_true(all_equal(off_diagonal(essentially_parallel$cov)))

    tau_equivalent <- simulate_model("tau_equivalent", n_items = 4)
    expect_true(all_equal(tau_equivalent$means))
    expect_true(all_distinct(diag(tau_equivalent$cov)))
    expect_true(all_equal(off_diagonal(tau_equivalent$cov)))

    essentially_tau <- simulate_model("essentially_tau_equivalent", n_items = 4)
    expect_true(all_distinct(essentially_tau$means))
    expect_true(all_distinct(diag(essentially_tau$cov)))
    expect_true(all_equal(off_diagonal(essentially_tau$cov)))

    congeneric <- simulate_model("tau_congeneric", n_items = 4)
    expect_true(all_distinct(congeneric$means))
    expect_false(all_equal(off_diagonal(congeneric$cov)))
  }
})

test_that("tau-congeneric covariances come from one factor", {
  set.seed(2)
  for (i in 1:20) {
    s <- simulate_model("tau_congeneric", n_items = 4)$cov
    # one factor implies equal products of opposite covariance pairs
    expect_equal(s[1, 2] * s[3, 4], s[1, 3] * s[2, 4])
    expect_equal(s[1, 2] * s[3, 4], s[1, 4] * s[2, 3])
  }
})

test_that("moments are valid and have two decimals", {
  set.seed(3)
  for (size in 3:6) {
    for (model in models) {
      x <- simulate_model(model, n_items = size)
      expect_length(x$means, size)
      expect_equal(dim(x$cov), c(size, size))
      expect_true(isSymmetric(x$cov))
      expect_no_error(chol(x$cov))
      expect_equal(x$cov, round(x$cov, 2))
      expect_equal(x$means, round(x$means, 2))
    }
  }
})

test_that("a sample comes with data of size n", {
  set.seed(4)
  x <- simulate_model("parallel", n_items = 3, n = 500)
  expect_equal(dim(x$data), c(500L, 3L))
  expect_equal(x$means, colMeans(x$data))
})

test_that("stored parameters reproduce the exact moments", {
  set.seed(9)
  for (size in 3:6) {
    for (model in models) {
      for (idealized in c(FALSE, TRUE)) {
        x <- simulate_model(model, n_items = size, idealized = idealized)
        implied <- outer(x$lambda, x$lambda) + diag(x$error_var)
        expect_equal(x$cov, round(implied, 2), ignore_attr = TRUE)
        expect_equal(x$means, x$alpha)
        expect_length(x$lambda, size)
        expect_length(x$error_var, size)
        expect_null(x$eta)
      }
    }
  }
})

test_that("seeded draws without n keep the values the workbook relies on", {
  # website/workbook/guete-ii-ex.qmd draws versions A to E with set.seed(2026)
  set.seed(2026)
  versions <- list(
    A = simulate_model("tau_equivalent"),
    B = simulate_model("tau_congeneric"),
    C = simulate_model("parallel"),
    D = simulate_model("essentially_tau_equivalent"),
    E = simulate_model("essentially_parallel")
  )
  # covariance matrix from its diagonal and one common off-diagonal value
  fill <- function(diagonal, off) {
    m <- matrix(off, 3, 3)
    diag(m) <- diagonal
    m
  }
  expect_equal(unname(versions$A$means), c(4.3, 4.3, 4.3))
  expect_equal(unname(versions$A$cov), fill(c(0.95, 0.55, 0.8), 0.45))
  expect_equal(unname(versions$B$means), c(3, 1.9, 2.6))
  expect_equal(
    unname(versions$B$cov),
    matrix(c(0.91, 0.48, 0.24, 0.48, 0.79, 0.32, 0.24, 0.32, 0.61), 3)
  )
  expect_equal(unname(versions$C$means), c(2.6, 2.6, 2.6))
  expect_equal(unname(versions$C$cov), fill(0.8, 0.55))
  expect_equal(unname(versions$D$means), c(3.2, 4.4, 1.6))
  expect_equal(unname(versions$D$cov), fill(c(0.7, 0.85, 1), 0.4))
  expect_equal(unname(versions$E$means), c(2.6, 1.7, 4.4))
  expect_equal(unname(versions$E$cov), fill(0.7, 0.45))

  # the solution to part f in the workbook
  variance_d <- sum(versions$D$cov)
  alpha_d <- 3 / 2 * (1 - sum(diag(versions$D$cov)) / variance_d)
  expect_identical(sprintf("%.2f", c(variance_d, alpha_d)), c("4.95", "0.73"))
})

test_that("idealized parameters are the same on every call", {
  for (size in 3:6) {
    for (model in models) {
      set.seed(10)
      first <- simulate_model(model, n_items = size, idealized = TRUE)
      set.seed(11)
      second <- simulate_model(model, n_items = size, idealized = TRUE)
      expect_identical(first, second)
    }
  }
})

test_that("idealized parameters use no random numbers", {
  set.seed(12)
  before <- .Random.seed
  for (model in models) {
    simulate_model(model, n_items = 4, idealized = TRUE)
  }
  expect_identical(.Random.seed, before)
})

test_that("idealized parameters show each model's pattern", {
  for (size in 3:6) {
    parallel <- simulate_model("parallel", size, idealized = TRUE)
    expect_true(all_equal(parallel$means))
    expect_true(all_equal(diag(parallel$cov)))
    expect_true(all_equal(off_diagonal(parallel$cov)))

    essentially_parallel <- simulate_model(
      "essentially_parallel",
      size,
      idealized = TRUE
    )
    expect_true(all_distinct(essentially_parallel$means))
    expect_true(all_equal(diag(essentially_parallel$cov)))
    expect_true(all_equal(off_diagonal(essentially_parallel$cov)))

    tau_equivalent <- simulate_model("tau_equivalent", size, idealized = TRUE)
    expect_true(all_equal(tau_equivalent$means))
    expect_true(all_distinct(diag(tau_equivalent$cov)))
    expect_true(all_equal(off_diagonal(tau_equivalent$cov)))

    essentially_tau <- simulate_model(
      "essentially_tau_equivalent",
      size,
      idealized = TRUE
    )
    expect_true(all_distinct(essentially_tau$means))
    expect_true(all_distinct(diag(essentially_tau$cov)))
    expect_true(all_equal(off_diagonal(essentially_tau$cov)))

    congeneric <- simulate_model("tau_congeneric", size, idealized = TRUE)
    expect_true(all_distinct(congeneric$means))
    expect_true(all_distinct(congeneric$lambda))
    expect_false(all_equal(off_diagonal(congeneric$cov)))
    # item 1 has the highest intercept, lowest loading, smallest error
    expect_false(is.unsorted(rev(congeneric$alpha)))
    expect_false(is.unsorted(congeneric$lambda))
    expect_false(is.unsorted(congeneric$error_var))
  }
})

test_that("idealized tau-congeneric covariances differ for every pair", {
  for (size in 3:6) {
    x <- simulate_model("tau_congeneric", n_items = size, idealized = TRUE)
    expect_true(all_distinct(off_diagonal(x$cov)))
  }
  three <- simulate_model("tau_congeneric", idealized = TRUE)
  expect_equal(unname(three$lambda), c(0.4, 0.7, 1))
})

test_that("idealized covariances are exact at two decimals", {
  for (size in 3:6) {
    for (model in models) {
      x <- simulate_model(model, n_items = size, idealized = TRUE)
      implied <- outer(x$lambda, x$lambda) + diag(x$error_var)
      expect_equal(unclass(x$cov), implied, ignore_attr = TRUE)
    }
  }
})

test_that("idealized samples keep the parameters and vary the persons", {
  set.seed(13)
  first <- simulate_model("tau_congeneric", n = 50, idealized = TRUE)
  second <- simulate_model("tau_congeneric", n = 50, idealized = TRUE)
  exact <- simulate_model("tau_congeneric", idealized = TRUE)
  expect_identical(first$lambda, exact$lambda)
  expect_identical(first$alpha, second$alpha)
  expect_false(identical(first$data, second$data))
})

test_that("a sample follows the model equation", {
  set.seed(14)
  x <- simulate_model("tau_congeneric", n_items = 4, n = 20000)
  expect_length(x$eta, 20000)
  expect_equal(mean(x$eta), 0, tolerance = 0.05)
  expect_equal(stats::sd(x$eta), 1, tolerance = 0.05)

  expected <- sweep(outer(x$eta, x$lambda), 2, x$alpha, "+")
  errors <- as.matrix(x$data) - expected
  expect_equal(apply(errors, 2, stats::var), x$error_var, tolerance = 0.05)
  expect_equal(unname(colMeans(errors)), rep(0, 4), tolerance = 0.05)
  expect_true(all(abs(stats::cor(errors, x$eta)) < 0.03))
})

test_that("invalid arguments stop with a message", {
  expect_error(simulate_model("unknown"))
  for (n_items in list(7, 2, 10.5, 4.5, NA, NA_real_, c(3, 4), "4", Inf)) {
    expect_error(
      simulate_model("parallel", n_items = n_items),
      "`n_items` muss eine ganze Zahl von 3 bis 6 sein."
    )
  }
  for (n in list(5, 10.5, NA, NA_real_, c(20, 30), "40", Inf)) {
    expect_error(
      simulate_model("parallel", n = n),
      "`n` muss `NULL` oder eine ganze Zahl ab 10 sein."
    )
  }
  expect_error(simulate_model("parallel", idealized = NA), "idealized")
})

test_that("whole numbers of any type are valid sizes", {
  set.seed(33)
  expect_no_error(simulate_model("parallel", n_items = 4L, n = 20L))
  expect_no_error(simulate_model("parallel", n_items = 4, n = 1e3))
})

test_that("the table shows means and the lower triangle", {
  set.seed(5)
  table <- as.data.frame(simulate_model("parallel", n_items = 3))
  expect_equal(rownames(table), c("Mittelwert", "x1", "x2", "x3"))
  expect_equal(table["x1", "x2"], "")
  expect_match(table["x2", "x1"], "^\\d\\.\\d{2}$")
})
