# Draw the path diagram of `x` and return the drawn text boxes (left, right,
# bottom, top in user units), the white label backgrounds, the arrows, the
# circles and the plot region's user coordinates.
record_path_diagram <- function(x) {
  drawn <- list(text = list(), labels = list(), boxes = list())
  local_mocked_bindings(
    text = function(x, y, labels, cex = 1, ...) {
      width <- graphics::strwidth(labels, cex = cex)
      height <- graphics::strheight(labels, cex = cex)
      drawn$text[[length(drawn$text) + 1]] <<- list(
        # written as typed: x[1] rather than x[1L]
        label = gsub("L]", "]", deparse1(labels), fixed = TRUE),
        box = c(x - width / 2, x + width / 2, y - height / 2, y + height / 2)
      )
      drawn$usr <<- graphics::par("usr")
      graphics::text(x, y, labels, cex = cex, ...)
    },
    rect = function(xleft, ybottom, xright, ytop, col = NA, ...) {
      if (identical(col, "white")) {
        drawn$labels <<- cbind(xleft, xright, ybottom, ytop)
      } else {
        drawn$boxes[[length(drawn$boxes) + 1]] <<- c(
          xleft,
          xright,
          ybottom,
          ytop
        )
      }
      graphics::rect(xleft, ybottom, xright, ytop, col = col, ...)
    },
    arrows = function(...) {
      drawn$arrows <<- list(...)
      graphics::arrows(...)
    },
    polygon = function(x, y, ...) {
      drawn$shapes[[length(drawn$shapes) + 1]] <<- list(x = x, y = y, ...)
      graphics::polygon(x, y, ...)
    },
    .package = "irtea"
  )
  plot(x, type = "path")
  drawn
}

# TRUE if no two boxes (rows: left, right, bottom, top) overlap.
is_apart <- function(boxes) {
  pairs <- utils::combn(nrow(boxes), 2)
  all(apply(pairs, 2, \(pair) {
    a <- boxes[pair[1], ]
    b <- boxes[pair[2], ]
    a[2] <= b[1] || b[2] <= a[1] || a[4] <= b[3] || b[4] <= a[3]
  }))
}

# Length of each segment (rows: x0, y0, x1, y1) inside the box (left, right,
# bottom, top), by Liang-Barsky clipping.
clip_segments <- function(segments, box) {
  start <- segments[, 1:2, drop = FALSE]
  delta <- segments[, 3:4, drop = FALSE] - start
  enter <- rep(0, nrow(segments))
  leave <- rep(1, nrow(segments))
  outside <- rep(FALSE, nrow(segments))
  sides <- list(
    list(p = -delta[, 1], q = start[, 1] - box[1]),
    list(p = delta[, 1], q = box[2] - start[, 1]),
    list(p = -delta[, 2], q = start[, 2] - box[3]),
    list(p = delta[, 2], q = box[4] - start[, 2])
  )
  for (side in sides) {
    parallel <- side$p == 0
    outside <- outside | (parallel & side$q < 0)
    t <- side$q / side$p
    entering <- !parallel & side$p < 0
    leaving <- !parallel & side$p > 0
    enter[entering] <- pmax(enter[entering], t[entering])
    leave[leaving] <- pmin(leave[leaving], t[leaving])
  }
  inside <- pmax(0, leave - enter) * sqrt(rowSums(delta^2))
  inside[outside] <- 0
  inside
}

# The arrows drawn by arrows(): shafts and the two strokes of each head, with
# the arrow's number as owner.
trace_arrows <- function(args) {
  shafts <- cbind(args[[1]], args[[2]], args[[3]], args[[4]])
  back <- atan2(shafts[, 2] - shafts[, 4], shafts[, 1] - shafts[, 3])
  heads <- lapply(c(-1, 1) * pi / 6, \(turn) {
    cbind(
      shafts[, 3],
      shafts[, 4],
      shafts[, 3] + args$length * cos(back + turn),
      shafts[, 4] + args$length * sin(back + turn)
    )
  })
  owner <- seq_len(nrow(shafts))
  list(segments = rbind(shafts, heads[[1]], heads[[2]]), owner = rep(owner, 3))
}

# The outlines of the shapes: polygons and item boxes, as segments.
trace_shapes <- function(drawn) {
  polygons <- lapply(drawn$shapes, \(shape) {
    x <- c(shape$x, shape$x[1])
    y <- c(shape$y, shape$y[1])
    cbind(utils::head(x, -1), utils::head(y, -1), x[-1], y[-1])
  })
  boxes <- lapply(drawn$boxes, \(b) {
    cbind(
      b[c(1, 2, 2, 1)],
      b[c(3, 3, 4, 4)],
      b[c(2, 2, 1, 1)],
      b[c(3, 4, 4, 3)]
    )
  })
  do.call(rbind, c(polygons, boxes))
}

# Labels whose box touches a line or text that is not their own: arrows and
# arrow heads, shape outlines, and the text of x, epsilon, 1 and eta. The
# boxes are the white backgrounds and the text of the error variances, widened
# by half the arrows' line width.
find_label_hits <- function(drawn) {
  labels <- vapply(drawn$text, \(text) text$label, "")
  texts <- do.call(rbind, lapply(drawn$text, \(text) text$box))
  on_arrows <- grepl("^(alpha|lambda)", labels)
  below_errors <- grepl("^Var", labels)
  boxes <- rbind(drawn$labels, texts[below_errors, , drop = FALSE])
  label_names <- c(labels[on_arrows], labels[below_errors])
  # the labels on the arrows come in the arrows' order: alpha, then lambda;
  # the error variances own no arrow
  owners <- c(seq_len(sum(on_arrows)), rep(0, sum(below_errors)))
  half_line <- drawn$arrows$lwd / 96 / 2
  arrows <- trace_arrows(drawn$arrows)
  shapes <- trace_shapes(drawn)
  others <- texts[!on_arrows & !below_errors, , drop = FALSE]
  hits <- character(0)
  for (k in seq_len(nrow(boxes))) {
    box <- boxes[k, ] + c(-1, 1, -1, 1) * half_line
    foreign <- arrows$owner != owners[k]
    on_text <- !(box[2] <= others[, 1] |
      others[, 2] <= box[1] |
      box[4] <= others[, 3] |
      others[, 4] <= box[3])
    touched <- any(clip_segments(arrows$segments[foreign, ], box) > 0) ||
      any(clip_segments(shapes, box) > 0) ||
      any(on_text)
    if (touched) {
      hits <- c(hits, label_names[k])
    }
  }
  hits
}

test_that("labels show equal parameters without index, free ones with", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  equivalent <- record_path_diagram(simulate_model(
    "tau_equivalent",
    idealized = TRUE
  ))
  labels <- vapply(equivalent$text, \(text) text$label, "")
  expect_equal(sum(labels == 'alpha == "3.0"'), 3)
  expect_equal(sum(labels == 'lambda == "0.7"'), 3)
  expect_true(all(
    c('Var(epsilon[1]) == "0.1"', 'Var(epsilon[3]) == "0.6"') %in% labels
  ))

  congeneric <- record_path_diagram(simulate_model(
    "tau_congeneric",
    idealized = TRUE
  ))
  labels <- vapply(congeneric$text, \(text) text$label, "")
  expect_true(all(
    c('alpha[1] == "3.6"', 'lambda[1] == "0.4"', 'lambda[3] == "1.0"') %in%
      labels
  ))
  expect_false(any(grepl("^(alpha|lambda) ==", labels)))
})

test_that("labels use the shared rule for equal values", {
  labels <- label_parameter(c(0.3, 0.1 + 0.2, 0.3), "error_var")
  expect_identical(labels[[2]], quote(Var(epsilon) == "0.3"))
  labels <- label_parameter(c(0.3, 0.31, 0.3), "alpha")
  expect_identical(labels[[2]], bquote(alpha[.(2L)] == "0.31"))
})

test_that("values have two decimals at most, the same number per parameter", {
  expect_identical(format_values(c(3, 3, 3)), c("3.0", "3.0", "3.0"))
  expect_identical(format_values(c(0.4, 0.7, 1)), c("0.4", "0.7", "1.0"))
  expect_identical(
    format_values(c(0.1, 0.27, 0.6)),
    c("0.10", "0.27", "0.60")
  )
  expect_identical(format_values(sqrt(0.45)), "0.67")
  expect_identical(format_values(c(4.449, 1.5)), c("4.45", "1.50"))
})

test_that("labels neither overlap nor leave the plot region", {
  set.seed(31)
  for (size in list(c(7, 7), c(8, 5), c(5.5, 4.5))) {
    grDevices::pdf(NULL, width = size[1], height = size[2])
    for (n_items in 3:6) {
      for (model in models) {
        for (idealized in c(TRUE, FALSE)) {
          x <- simulate_model(model, n_items = n_items, idealized = idealized)
          drawn <- record_path_diagram(x)
          texts <- do.call(rbind, lapply(drawn$text, \(text) text$box))
          expect_true(is_apart(texts))
          expect_true(is_apart(drawn$labels))
          expect_true(all(
            texts[, 1] >= drawn$usr[1] & texts[, 2] <= drawn$usr[2]
          ))
          expect_true(all(
            texts[, 3] >= drawn$usr[3] & texts[, 4] <= drawn$usr[4]
          ))
        }
      }
    }
    grDevices::dev.off()
  }
})

test_that("labels touch no arrow but their own, no shape and no other text", {
  # the chapter's size as a PNG at 192 pixels per inch, a smaller plot, and
  # cells of par(mfrow)
  cells <- list(
    list(device = "png", size = c(7, 5.5), mfrow = c(1, 1)),
    list(device = "pdf", size = c(7, 5.5), mfrow = c(1, 1)),
    list(device = "pdf", size = c(5, 4), mfrow = c(1, 1)),
    list(device = "pdf", size = c(7, 5.5), mfrow = c(1, 2)),
    list(device = "pdf", size = c(7, 5.5), mfrow = c(2, 2))
  )
  if (!capabilities("png")) {
    cells <- cells[-1]
  }
  set.seed(36)
  for (cell in cells) {
    if (cell$device == "png") {
      grDevices::png(
        tempfile(fileext = ".png"),
        width = cell$size[1],
        height = cell$size[2],
        units = "in",
        res = 192
      )
    } else {
      grDevices::pdf(NULL, width = cell$size[1], height = cell$size[2])
    }
    graphics::par(mfrow = cell$mfrow)
    for (n_items in 3:6) {
      for (model in models) {
        for (idealized in c(TRUE, FALSE)) {
          x <- simulate_model(model, n_items = n_items, idealized = idealized)
          drawn <- record_path_diagram(x)
          case <- sprintf(
            "%s %s, mfrow %s, %d items, %s, idealized %s",
            cell$device,
            paste(cell$size, collapse = " x "),
            paste(cell$mfrow, collapse = " x "),
            n_items,
            model,
            idealized
          )
          expect_identical(find_label_hits(drawn), character(0), info = case)
          boxes <- drawn$labels
          usr <- drawn$usr
          expect_true(
            all(boxes[, 1] >= usr[1] & boxes[, 2] <= usr[2]),
            info = case
          )
          expect_true(
            all(boxes[, 3] >= usr[3] & boxes[, 4] <= usr[4]),
            info = case
          )
        }
      }
    }
    grDevices::dev.off()
  }
})

test_that("the layout keeps labels apart in any region shape", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  graphics::plot.new()
  line <- graphics::par("cin")[2] * graphics::par("cex")
  for (n_items in 3:6) {
    x <- simulate_model("tau_congeneric", n_items = n_items, idealized = TRUE)
    sizes <- measure_path_labels(make_path_labels(x), n_items)
    # from wide to tall, past the largest lift
    for (aspect in list(NULL, 0.3, 0.5, 0.7, 0.8, 1, 1.2, 1.5, 2)) {
      diagram <- place_path_diagram(
        n_items,
        label = sizes$label / line,
        var = sizes$var / line,
        aspect = aspect
      )
      labels <- diagram$labels
      boxes <- cbind(
        labels$x - labels$w / 2,
        labels$x + labels$w / 2,
        labels$y - labels$h / 2,
        labels$y + labels$h / 2
      )
      expect_true(is_apart(boxes))
      expect_true(all(boxes[, 1] >= 0 & boxes[, 2] <= diagram$size[1]))
      expect_true(all(boxes[, 3] >= 0 & boxes[, 4] <= diagram$size[2]))

      # labels on the arrows stay clear of the other arrows; arrow heads are
      # at most half a line long
      arrows <- diagram$arrows
      lines <- trace_arrows(list(
        arrows$x0,
        arrows$y0,
        arrows$x1,
        arrows$y1,
        length = 0.5
      ))
      for (k in which(labels$kind != "error_var")) {
        foreign <- lines$segments[lines$owner != k, ]
        expect_true(all(clip_segments(foreign, boxes[k, ]) == 0))
      }
    }
  }
})

test_that("arrows take their item's color and one width; errors one size", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (n_items in 3:6) {
    x <- simulate_model("tau_congeneric", n_items = n_items, idealized = TRUE)
    drawn <- record_path_diagram(x)
    colors <- pick_item_colors(n_items)
    # one arrow each from the triangle, from eta and from the error
    expect_identical(drawn$arrows$col, rep(colors, 3))
    expect_length(drawn$arrows$lwd, 1)

    errors <- Filter(
      \(shape) !identical(shape$col, "white") && !is.null(shape$border),
      drawn$shapes
    )
    radii <- vapply(errors, \(shape) diff(range(shape$x)) / 2, numeric(1))
    expect_length(radii, n_items)
    expect_equal(radii, rep(radii[1], n_items))
  }
})

test_that("text on the item boxes is readable", {
  contrast <- function(a, b) {
    luminance <- sort(c(compute_luminance(a), compute_luminance(b)))
    (luminance[2] + 0.05) / (luminance[1] + 0.05)
  }
  for (n_items in 3:6) {
    for (color in pick_item_colors(n_items)) {
      expect_gte(contrast(color, pick_text_color(color)), 3)
    }
  }
  expect_identical(pick_text_color("#440154"), "white")
  expect_identical(pick_text_color("#FDE725"), "#23373b")
})

test_that("the path diagram uses no random numbers", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  set.seed(32)
  x <- simulate_model("essentially_tau_equivalent", n_items = 4)
  before <- .Random.seed
  plot(x, type = "path")
  expect_identical(.Random.seed, before)
})
