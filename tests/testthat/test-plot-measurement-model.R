# Strings with umlauts use \u escapes; `# fmt: skip` keeps the formatter from
# changing them.
# fmt: skip
umlaut <- "\u00e4"
older_version <- paste0(umlaut, "lteren Version")

# Run `code` and return the calls it makes to the graphics functions in
# `functions`, each with its arguments, its value and the coordinate system in
# effect.
record_drawing <- function(
  code,
  functions = c("points", "segments", "legend", "box")
) {
  calls <- list()
  recorder <- function(name) {
    real <- getExportedValue("graphics", name)
    function(...) {
      call <- list(
        name = name,
        args = list(...),
        usr = graphics::par("usr"),
        pin = graphics::par("pin")
      )
      call$value <- real(...)
      calls[[length(calls) + 1]] <<- call
      invisible(call$value)
    }
  }
  mocks <- stats::setNames(lapply(functions, recorder), functions)
  do.call(
    local_mocked_bindings,
    c(mocks, list(.package = "irtea", .env = environment()))
  )
  force(code)
  calls
}

pick_calls <- function(calls, name) {
  Filter(\(call) call$name == name, calls)
}

# The errors of a stored sample: answers minus the model's expected answers.
compute_errors <- function(x) {
  expected <- sweep(outer(x$eta, x$lambda), 2, x$alpha, "+")
  unname(as.matrix(x$data) - expected)
}

test_that("plot() draws every model without error or warning", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(15)
  for (size in 3:6) {
    for (model in models) {
      variants <- list(
        exact = simulate_model(model, n_items = size),
        idealized = simulate_model(model, n_items = size, idealized = TRUE),
        sample = simulate_model(model, n_items = size, n = 50)
      )
      for (x in variants) {
        for (type in c("lines", "path")) {
          expect_no_warning(returned <- expect_invisible(plot(x, type = type)))
          expect_identical(returned, x)
        }
      }
    }
  }
})

test_that("plot() works on small devices", {
  set.seed(18)
  for (size in list(c(5.5, 4.5), c(4, 3), c(300, 200) / 72)) {
    grDevices::pdf(NULL, width = size[1], height = size[2])
    for (n_items in c(3, 6)) {
      for (model in models) {
        x <- simulate_model(model, n_items = n_items, idealized = TRUE)
        expect_no_warning(plot(x))
        expect_no_warning(plot(x, type = "path"))
      }
    }
    grDevices::dev.off()
  }
})

test_that("small devices do not waste the panel above the data", {
  # samples for which the old version left about 60 percent of the left
  # panel empty above the data on a 300 x 200 pixel device
  grDevices::pdf(NULL, width = 300 / 72, height = 200 / 72)
  on.exit(grDevices::dev.off())
  for (seed in c(22, 86, 95)) {
    set.seed(seed)
    x <- simulate_model(sample(models, 1), n_items = sample(3:6, 1), n = 40)
    n_items <- length(x$alpha)
    calls <- record_drawing(plot(x))
    left <- pick_calls(calls, "box")[[1]]
    dots <- pick_calls(calls, "points")[seq_len(n_items)]
    data_top <- max(
      unlist(lapply(dots, \(call) call$args[[2]])),
      outer(left$usr[1:2], x$lambda) + rep(x$alpha, each = 2)
    )
    empty_share <- (left$usr[4] - data_top) / diff(left$usr[3:4])
    expect_lt(empty_share, 0.4)
  }
})

test_that("equal means equal up to floating-point error", {
  expect_true(is_constant(c(0.3, 0.1 + 0.2, 0.3)))
  expect_false(is_constant(c(0.3, 0.31, 0.3)))
  equal <- relate_items(
    c(0.3, 0.1 + 0.2, 0.3),
    quote(Var(epsilon[i])),
    quote(Var(epsilon[j]))
  )
  different <- relate_items(c(0.1, 0.3, 0.6), quote(alpha[i]), quote(alpha[j]))
  expect_identical(equal, quote(Var(epsilon[i]) == Var(epsilon[j])))
  expect_identical(different, quote(alpha[i] != alpha[j]))
})

test_that("items with equal intercept and loading share one line", {
  lines <- group_lines(
    alpha = c(3, 1 + 2, 3, 3.1),
    lambda = c(0.3, 0.1 + 0.2, 0.4, 0.3)
  )
  expect_identical(lines, list(1:2, 3L, 4L))
})

test_that("each stick is as long as the person's error", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(20)
  x <- simulate_model("tau_congeneric", n_items = 4, n = 30)
  sticks <- pick_calls(record_drawing(plot(x)), "segments")[1:4]
  lengths <- sapply(sticks, \(call) call$args[[4]] - call$args[[2]])
  expect_equal(lengths, compute_errors(x))
})

test_that("the error panel shows the errors of a stored sample", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(21)
  x <- simulate_model("essentially_tau_equivalent", n_items = 3, n = 25)
  error_dots <- pick_calls(record_drawing(plot(x)), "points")[4:6]
  expect_equal(sapply(error_dots, \(call) call$args[[2]]), compute_errors(x))
})

test_that("both panels have the same y scale, and the errors are centered", {
  set.seed(22)
  for (size in list(c(7, 7), c(5.5, 4.5))) {
    grDevices::pdf(NULL, width = size[1], height = size[2])
    for (model in models) {
      boxes <- pick_calls(
        record_drawing(plot(simulate_model(model, n_items = 5))),
        "box"
      )
      inches_per_unit <- sapply(boxes, \(call) {
        call$pin[2] / diff(call$usr[3:4])
      })
      expect_equal(inches_per_unit[1], inches_per_unit[2])
      expect_equal(sum(boxes[[2]]$usr[3:4]), 0)
    }
    grDevices::dev.off()
  }
})

test_that("the relation labels stay clear of the data", {
  set.seed(23)
  for (size in list(c(7, 7), c(5.5, 4.5), c(4, 3))) {
    grDevices::pdf(NULL, width = size[1], height = size[2])
    for (run in 1:30) {
      x <- simulate_model(
        sample(models, 1),
        n_items = sample(3:6, 1),
        n = sample(list(NULL, 40, 300), 1)[[1]]
      )
      calls <- record_drawing(plot(x, n_persons = 60))
      n_items <- length(x$alpha)
      drawn <- Filter(
        \(call) isTRUE(call$args$plot),
        pick_calls(calls, "legend")
      )
      labels <- lapply(drawn, \(call) call$value$rect)
      dots <- pick_calls(calls, "points")
      sticks <- pick_calls(calls, "segments")[seq_len(n_items)]

      # left: dots, stick ends and lines under the label
      corner <- c(
        pick_calls(calls, "box")[[1]]$usr[1],
        labels[[1]]$left + labels[[1]]$w
      )
      under <- unlist(lapply(c(dots[seq_len(n_items)], sticks), \(call) {
        call$args[[2]][call$args[[1]] <= corner[2]]
      }))
      lines <- outer(corner, x$lambda) + rep(x$alpha, each = 2)
      expect_lt(max(under, lines), labels[[1]]$top - labels[[1]]$h)

      # right: all errors and error bars
      error_dots <- dots[n_items + seq_len(n_items)]
      error_top <- max(
        unlist(lapply(error_dots, \(call) call$args[[2]])),
        sqrt(x$error_var)
      )
      expect_lt(error_top, labels[[2]]$top - labels[[2]]$h)
    }
    grDevices::dev.off()
  }
})

test_that("the error label fits a narrow panel", {
  grDevices::pdf(NULL, width = 5.5, height = 4.5)
  on.exit(grDevices::dev.off())
  relations <- list(quote(Var(epsilon[i]) != Var(epsilon[j])))
  graphics::par(plt = c(0.4, 0.6, 0.2, 0.8))
  graphics::plot.new()
  graphics::plot.window(c(0.4, 3.6), c(-3, 3))
  size <- fit_label_size(relations, relation_size)
  label <- draw_relations(relations, size, plot = FALSE)
  expect_lt(size, relation_size)
  expect_lte(label$left + label$w, graphics::par("usr")[2])
})

test_that("titles name the model in German", {
  titles <- vapply(models, \(model) deparse1(make_model_title(model)), "")
  expect_match(titles[["essentially_parallel"]], "essenziell")
  expect_match(titles[["essentially_tau_equivalent"]], "essenziell")
  expect_no_match(titles, "essentiell")
  if (!is.na(iconv(umlaut, "UTF-8", ""))) {
    expect_match(titles[["tau_equivalent"]], paste0(umlaut, "quivalent"))
  }
})

test_that("both plot types take their title from the shared model name", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(34)
  for (model in models) {
    x <- simulate_model(model, idealized = TRUE)
    for (type in c("lines", "path")) {
      calls <- record_drawing(plot(x, type = type), "title")
      expect_identical(calls[[1]]$args$main, make_model_title(model))
    }
  }
})

test_that("titles fall back to ae where the umlaut cannot be shown", {
  old_locale <- Sys.getlocale("LC_CTYPE")
  on.exit(Sys.setlocale("LC_CTYPE", old_locale))
  suppressWarnings(Sys.setlocale("LC_CTYPE", "C"))
  skip_if_not(is.na(iconv(umlaut, "UTF-8", "")), "the C locale shows umlauts")
  expect_match(deparse1(make_model_title("tau_equivalent")), "-aequivalent")
})

test_that("item colors are viridis, distinct, and avoid the pale end", {
  for (n_items in 3:6) {
    colors <- pick_item_colors(n_items)
    expect_identical(colors, viridisLite::viridis(n_items, end = 0.85))
    expect_false(anyDuplicated(colors) > 0)
    expect_lt(max(sapply(colors, compute_luminance)), 0.6)
  }
})

test_that("plot() restores the graphics parameters it changes", {
  for (type in c("lines", "path")) {
    grDevices::pdf(NULL)
    graphics::par(mar = c(1, 2, 3, 4), cex = 1.3, las = 0, col.axis = "red")
    graphics::plot.new()
    before <- graphics::par(no.readonly = TRUE)
    set.seed(16)
    plot(simulate_model("tau_congeneric", n_items = 6), type = type)
    after <- graphics::par(no.readonly = TRUE)
    graphics::plot(1:10)
    plot_region <- graphics::par("plt")
    grDevices::dev.off()

    # only the plot's own coordinates differ
    derived <- c("usr", "xaxp", "yaxp")
    kept <- setdiff(names(before), derived)
    expect_identical(after[kept], before[kept])

    # the next plot looks as if plot() had not been called
    grDevices::pdf(NULL)
    graphics::par(mar = c(1, 2, 3, 4), cex = 1.3)
    graphics::plot.new()
    graphics::plot(1:10)
    expect_equal(plot_region, graphics::par("plt"))
    grDevices::dev.off()
  }
})

test_that("plot() restores the graphics parameters in a tiny plot", {
  # the default margins do not fit, so the caller's plt is invalid
  x <- simulate_model("parallel", idealized = TRUE)
  cases <- list(
    list(inches = 0.5, type = "path"),
    list(inches = 1, type = "path"),
    list(inches = 1, type = "lines")
  )
  for (case in cases) {
    grDevices::pdf(NULL, width = case$inches, height = case$inches)
    before <- graphics::par(no.readonly = TRUE)
    set.seed(35)
    expect_no_error(plot(x, type = case$type))
    after <- graphics::par(no.readonly = TRUE)
    grDevices::dev.off()
    kept <- setdiff(names(before), c("usr", "xaxp", "yaxp"))
    expect_identical(after[kept], before[kept])
  }
})

test_that("plot() fills the caller's next cell of par(mfrow)", {
  grDevices::pdf(NULL, width = 10, height = 8)
  on.exit(grDevices::dev.off())
  x <- simulate_model("parallel", idealized = TRUE)
  graphics::par(mfrow = c(2, 2))
  set.seed(24)
  plot(x)
  expect_equal(graphics::par("fig"), c(0, 0.5, 0.5, 1))
  plot(x, type = "path")
  expect_equal(graphics::par("mfg"), c(1, 2, 2, 2))
  graphics::plot(1:3)
  expect_equal(graphics::par("mfg"), c(2, 1, 2, 2))
  expect_equal(graphics::par("mfrow"), c(2, 2))
})

test_that("plot() fills the caller's next cell of layout()", {
  grDevices::pdf(NULL, width = 10, height = 4)
  on.exit(grDevices::dev.off())
  x <- simulate_model("tau_congeneric", idealized = TRUE)
  graphics::layout(matrix(1:3, 1), widths = c(1, 2, 1))
  set.seed(25)
  plot(x, type = "path")
  expect_equal(graphics::par("fig"), c(0, 0.25, 0, 1))
  plot(x)
  expect_equal(graphics::par("fig"), c(0.25, 0.75, 0, 1))
  graphics::plot(1:3)
  expect_equal(graphics::par("fig"), c(0.75, 1, 0, 1))
})

test_that("five models fit on one page", {
  for (grid in list(c(1, 5), c(5, 1))) {
    pages <- file.path(tempdir(), sprintf("models-%d-%%02d.png", grid[1]))
    grDevices::png(pages, width = 1000, height = 1000)
    graphics::par(mfrow = grid)
    set.seed(26)
    for (model in models) {
      expect_no_warning(plot(simulate_model(model, idealized = TRUE)))
    }
    grDevices::dev.off()
    files <- Sys.glob(file.path(tempdir(), sprintf("models-%d-*.png", grid[1])))
    expect_length(files, 1)
    unlink(files)
  }
})

test_that("plotting a stored sample uses no random numbers", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(17)
  x <- simulate_model("parallel", n = 100)
  before <- .Random.seed
  plot(x)
  expect_identical(.Random.seed, before)
})

test_that("without a stored sample, plot() draws persons reproducibly", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  x <- simulate_model("tau_equivalent", idealized = TRUE)
  dots <- function(seed) {
    set.seed(seed)
    calls <- record_drawing(plot(x, n_persons = 25), "points")
    list(y = lapply(calls, \(call) call$args[[2]]), seed = .Random.seed)
  }
  first <- dots(27)
  expect_identical(dots(27), first)
  expect_false(identical(dots(28)$y, first$y))
  set.seed(27)
  expect_false(identical(.Random.seed, first$seed))
  expect_length(first$y[[1]], 25)
})

test_that("plot() checks the number of persons only when it draws them", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  x <- simulate_model("parallel", idealized = TRUE)
  for (n_persons in list(0, 2.5, NA, NA_real_, c(10, 20), "20", Inf)) {
    expect_error(
      plot(x, n_persons = n_persons),
      "`n_persons` muss eine ganze Zahl ab 1"
    )
  }
  expect_no_error(plot(x, n_persons = 1))
  expect_no_error(plot(x, type = "path", n_persons = "20"))

  set.seed(29)
  sample <- simulate_model("parallel", n = 30)
  calls <- record_drawing(plot(sample, n_persons = "many"), "points")
  expect_length(calls[[1]]$args[[2]], 30)
})

test_that("objects without the model's parameters stop with a clear message", {
  set.seed(30)
  x <- simulate_model("parallel")
  old <- unclass(x)[c("model", "means", "cov", "n")]
  old <- structure(old, class = "measurement_model")
  expect_error(plot(old), older_version)
  expect_error(plot(old, type = "path"), older_version)

  old_sample <- simulate_model("parallel", n = 20)
  old_sample[c("alpha", "lambda", "error_var", "eta")] <- NULL
  expect_error(plot(old_sample), older_version)

  broken <- x
  broken$eta <- 1:5
  expect_error(plot(broken), older_version)
  expect_error(plot(x, type = "bars"))
})
