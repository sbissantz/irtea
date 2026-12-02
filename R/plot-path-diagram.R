# Path diagram of a measurement model: the latent variable eta in a circle at
# the top, the constant 1 for the intercepts in a triangle at the left, the
# items as boxes in a row, and under each item its error in a circle. The
# layout is computed in lines (the height of a line of text) and then scaled
# to the plot region, with inches on both axes, so circles stay round on any
# device. If the region is too small, the text shrinks with the diagram.
draw_path_diagram <- function(x, item_colors) {
  n_items <- length(x$alpha)
  regions <- place_panels(widths = 1, margins = list(c(0.5, 0.5, 2.6, 0.5)))
  open_panel(regions$panels[[1]], regions$margins[[1]])
  title(main = make_model_title(x$model))

  labels <- make_path_labels(x)
  line <- par("cin")[2] * par("cex")
  sizes <- measure_path_labels(labels, n_items)
  region <- par("pin")
  diagram <- place_path_diagram(
    n_items,
    label = sizes$label / line,
    var = sizes$var / line,
    aspect = region[2] / region[1]
  )
  # The text grows a little with a roomy region and shrinks with a small one;
  # either way it keeps its place in the layout.
  scale <- min(region / (diagram$size * line))
  unit <- scale * line
  text_scale <- min(1.25, scale)
  plot.window(c(0, region[1]), c(0, region[2]), xaxs = "i", yaxs = "i")
  offset <- (region - diagram$size * unit) / 2
  to_x <- function(v) offset[1] + v * unit
  to_y <- function(v) offset[2] + v * unit

  arrows_in <- diagram$arrows
  arrows(
    to_x(arrows_in$x0),
    to_y(arrows_in$y0),
    to_x(arrows_in$x1),
    to_y(arrows_in$y1),
    length = 0.5 * min(unit, line),
    lwd = 2,
    col = item_colors[arrows_in$item]
  )

  items <- diagram$items
  for (item in seq_len(n_items)) {
    rect(
      to_x(items$x[item] - items$w[item] / 2),
      to_y(items$y[item] - items$h[item] / 2),
      to_x(items$x[item] + items$w[item] / 2),
      to_y(items$y[item] + items$h[item] / 2),
      col = item_colors[item],
      border = NA
    )
    text(
      to_x(items$x[item]),
      to_y(items$y[item]),
      bquote(x[.(item)]),
      cex = 1.5 * text_scale,
      col = pick_text_color(item_colors[item])
    )
    errors <- diagram$errors
    draw_circle(
      to_x(errors$x[item]),
      to_y(errors$y[item]),
      errors$r[item] * unit,
      col = adjustcolor(item_colors[item], 0.25),
      border = item_colors[item],
      lwd = 2
    )
    text(
      to_x(errors$x[item]),
      to_y(errors$y[item]),
      bquote(epsilon[.(item)]),
      cex = text_scale,
      col = plot_colors$dark
    )
  }

  triangle <- diagram$triangle
  polygon(
    to_x(triangle$x),
    to_y(triangle$y),
    col = "white",
    border = plot_colors$dark,
    lwd = 2
  )
  text(
    to_x(triangle$text[1]),
    to_y(triangle$text[2]),
    "1",
    cex = 1.1 * text_scale,
    col = plot_colors$dark
  )
  eta <- diagram$eta
  draw_circle(
    to_x(eta$x),
    to_y(eta$y),
    eta$r * unit,
    col = "white",
    border = plot_colors$dark,
    lwd = 2
  )
  text(
    to_x(eta$x),
    to_y(eta$y),
    quote(eta),
    cex = 1.6 * text_scale,
    col = plot_colors$dark
  )

  # values on the arrows get a white background; text keeps its own size
  placed <- diagram$labels
  on_arrow <- placed$kind != "error_var"
  half_w <- placed$w / 2 * line * text_scale
  half_h <- placed$h / 2 * line * text_scale
  rect(
    (to_x(placed$x) - half_w)[on_arrow],
    (to_y(placed$y) - half_h)[on_arrow],
    (to_x(placed$x) + half_w)[on_arrow],
    (to_y(placed$y) + half_h)[on_arrow],
    col = "white",
    border = NA
  )
  for (k in seq_len(nrow(placed))) {
    text(
      to_x(placed$x[k]),
      to_y(placed$y[k]),
      labels[[placed$kind[k]]][[placed$item[k]]],
      cex = path_text_sizes[[placed$kind[k]]] * text_scale,
      col = plot_colors$dark
    )
  }
}

# Text sizes of the labels, relative to the plot's text size.
path_text_sizes <- list(alpha = 1, lambda = 1, error_var = 0.95)

# Plotmath labels "symbol = value" for each parameter and item.
make_path_labels <- function(x) {
  list(
    alpha = label_parameter(x$alpha, "alpha"),
    lambda = label_parameter(x$lambda, "lambda"),
    error_var = label_parameter(x$error_var, "error_var")
  )
}

# Labels for one parameter: without index if the parameter is equal for all
# items (lambda = 0.7), otherwise with the item's index (lambda[1] = 0.4).
label_parameter <- function(values, parameter) {
  shown <- format_values(values)
  free <- !is_constant(values)
  lapply(seq_along(values), \(item) {
    bquote(.(name_parameter(parameter, if (free) item)) == .(shown[item]))
  })
}

# The symbol of a parameter, with an index or, if `item` is NULL, without.
name_parameter <- function(parameter, item = NULL) {
  symbol <- switch(
    parameter,
    alpha = quote(alpha),
    lambda = quote(lambda),
    error_var = quote(epsilon)
  )
  if (!is.null(item)) {
    symbol <- bquote(.(symbol)[.(item)])
  }
  if (parameter == "error_var") bquote(Var(.(symbol))) else symbol
}

# Values rounded to two decimals, all with the same number of decimals: one,
# or two if any value needs two. So 0.7 stays 0.7, and 0.1 next to 0.27
# becomes 0.10.
format_values <- function(values) {
  rounded <- round(values, 2)
  tenths <- rounded * 10
  digits <- if (any(abs(tenths - round(tenths)) > 1e-8)) 2 else 1
  unname(formatC(rounded, format = "f", digits = digits))
}

# Widths and heights in inches of the widest labels: on the arrows, and the
# error variances below the errors. Templates with two decimals and the
# largest index give every diagram with the same number of items the same
# layout.
measure_path_labels <- function(labels, n_items) {
  measure <- function(expressions, cex) {
    expressions <- as.expression(expressions)
    c(
      max(strwidth(expressions, units = "inches", cex = cex)),
      max(strheight(expressions, units = "inches", cex = cex))
    )
  }
  on_arrows <- c(
    labels$alpha,
    labels$lambda,
    bquote(alpha[.(n_items)] == "0.00"),
    bquote(lambda[.(n_items)] == "0.00")
  )
  var <- c(labels$error_var, bquote(Var(epsilon[.(n_items)]) == "0.00"))
  list(
    label = measure(on_arrows, path_text_sizes$alpha),
    var = measure(var, path_text_sizes$error_var)
  )
}

# Positions of all parts of the diagram, in lines. `label` is the width and
# height of the labels on the arrows, `var` of the labels below the errors,
# and `aspect` the height-to-width ratio of the region to fill (NULL keeps the
# compact layout). Returns shapes, arrows (with the item they point to) and
# label centers with the room each label takes; `size` is the width and
# height of the diagram, whose bottom left corner is (0, 0).
place_path_diagram <- function(n_items, label, var, aspect = NULL) {
  box <- c(4, 3)
  error_radius <- 1.35
  eta_radius <- 1.9
  triangle_size <- c(3, 2.7)
  arrow_head <- 0.5
  # room around the labels on the arrows: white space, and the gap between
  # two labels in a row
  label_room <- label + 2 * c(0.3, 0.15)
  gap <- 0.6
  # white space around the diagram: bottom, left, top, right
  frame <- c(0.4, 0.4, 1, 0.4)

  # Items in a row, box tops at y = 0. The labels on the arrows sit in two
  # rows: alpha just above the boxes, lambda above the triangle. Along a row,
  # the arrows' crossings must be a label width apart; they spread out with
  # the distance from where the arrows start, which sets the heights of the
  # triangle and of eta.
  spacing <- max(
    var[1] + 1.2,
    box[1] + 1.5,
    label_room[1] + gap + 2.5,
    9 - (n_items - 3)
  )
  item_x <- (seq_len(n_items) - 1) * spacing
  stretch <- spacing / (spacing - label_room[1] - gap)
  alpha_y <- arrow_head + 0.4 + label_room[2] / 2
  start_y <- max(5.5, alpha_y * stretch)
  lambda_y <- start_y + 0.6
  eta_y <- max(13, lambda_y * stretch)
  error_y <- -box[2] - 2 - error_radius
  var_y <- error_y - error_radius - 0.5 - var[2] / 2

  # arrow ends: intercepts on the box's left part, loadings right of center;
  # the intercept arrows start at the middle of the triangle's right edge
  alpha_end <- item_x - 1.3
  lambda_end <- item_x + 0.6
  start_x <- item_x[1] - 4.8

  # where an arrow from (x0, y0) to (x1, 0) crosses the height y
  cross <- function(x0, y0, x1, y) x0 + (x1 - x0) * (y0 - y) / y0

  # In a region taller than the diagram, lift everything above the boxes:
  # the arrows get steeper and the rows of labels move apart, while the
  # spacing along each row and the width stay the same.
  if (!is.null(aspect)) {
    left <- min(
      start_x - 0.75 * triangle_size[1],
      cross(start_x, start_y, alpha_end[1], alpha_y) - label_room[1] / 2
    )
    width <- item_x[n_items] +
      max(box[1], var[1]) / 2 -
      left +
      frame[2] +
      frame[4]
    depth <- var[2] / 2 - var_y + frame[1]
    lift <- (aspect * width - depth - eta_radius - frame[3]) / eta_y
    lift <- min(1.6, max(1, lift))
    alpha_y <- alpha_y * lift
    start_y <- start_y * lift
    lambda_y <- lambda_y * lift
    eta_y <- eta_y * lift
  }

  eta <- list(x = mean(item_x), y = eta_y, r = eta_radius)
  triangle <- list(
    x = start_x + c(-0.75, 0.25, -0.25) * triangle_size[1],
    y = start_y + c(-0.5, -0.5, 0.5) * triangle_size[2],
    text = c(start_x - 0.25 * triangle_size[1], start_y - triangle_size[2] / 6)
  )
  toward_eta <- atan2(0 - eta$y, lambda_end - eta$x)
  arrows <- rbind(
    data.frame(
      x0 = start_x,
      y0 = start_y,
      x1 = alpha_end,
      y1 = 0,
      item = seq_len(n_items)
    ),
    data.frame(
      x0 = eta$x + eta$r * cos(toward_eta),
      y0 = eta$y + eta$r * sin(toward_eta),
      x1 = lambda_end,
      y1 = 0,
      item = seq_len(n_items)
    ),
    data.frame(
      x0 = item_x,
      y0 = error_y + error_radius,
      x1 = item_x,
      y1 = -box[2],
      item = seq_len(n_items)
    )
  )

  labels <- rbind(
    data.frame(
      kind = "alpha",
      item = seq_len(n_items),
      x = cross(start_x, start_y, alpha_end, alpha_y),
      y = alpha_y,
      w = label_room[1],
      h = label_room[2]
    ),
    data.frame(
      kind = "lambda",
      item = seq_len(n_items),
      x = cross(eta$x, eta$y, lambda_end, lambda_y),
      y = lambda_y,
      w = label_room[1],
      h = label_room[2]
    ),
    data.frame(
      kind = "error_var",
      item = seq_len(n_items),
      x = item_x,
      y = var_y,
      w = var[1],
      h = var[2]
    )
  )

  # move the bottom left corner to (0, 0), with white space around the
  # diagram; more on top keeps eta clear of the title
  left <- min(triangle$x, labels$x - labels$w / 2, item_x - box[1] / 2) -
    frame[2]
  right <- max(labels$x + labels$w / 2, item_x + box[1] / 2) + frame[4]
  bottom <- min(labels$y - labels$h / 2) - frame[1]
  top <- eta$y + eta$r + frame[3]
  shift_x <- function(v) v - left
  shift_y <- function(v) v - bottom
  arrows[c("x0", "x1")] <- lapply(arrows[c("x0", "x1")], shift_x)
  arrows[c("y0", "y1")] <- lapply(arrows[c("y0", "y1")], shift_y)
  labels$x <- shift_x(labels$x)
  labels$y <- shift_y(labels$y)
  list(
    items = data.frame(
      x = shift_x(item_x),
      y = shift_y(-box[2] / 2),
      w = box[1],
      h = box[2]
    ),
    errors = data.frame(
      x = shift_x(item_x),
      y = shift_y(error_y),
      r = error_radius
    ),
    eta = list(x = shift_x(eta$x), y = shift_y(eta$y), r = eta$r),
    triangle = list(
      x = shift_x(triangle$x),
      y = shift_y(triangle$y),
      text = c(shift_x(triangle$text[1]), shift_y(triangle$text[2]))
    ),
    arrows = arrows,
    labels = labels,
    size = c(right - left, top - bottom)
  )
}

# Draw a circle; x, y and the radius are in user coordinates with equal units
# on both axes.
draw_circle <- function(x, y, radius, ...) {
  angle <- seq(0, 2 * pi, length.out = 100)
  polygon(x + radius * cos(angle), y + radius * sin(angle), ...)
}
