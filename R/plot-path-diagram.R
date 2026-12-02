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

# Shapes and distances of the path diagram, in lines.
path_layout <- list(
  box = c(4, 3),
  error_radius = 1.35,
  eta_radius = 1.9,
  triangle = c(3, 2.7),
  arrow_head = 0.5,
  # white space around the labels on the arrows, and the gap between two
  # labels in a row
  label_pad = c(0.3, 0.15),
  gap = 0.6,
  # least distance between a label and an arrow it does not belong to
  clearance = 0.15,
  # white space around the diagram: bottom, left, top, right
  frame = c(0.4, 0.4, 1, 0.4)
)

# Positions of all parts of the diagram, in lines. `label` is the width and
# height of the labels on the arrows, `var` of the labels below the errors,
# and `aspect` the height-to-width ratio of the region to fill (NULL keeps the
# compact layout). Returns shapes, arrows (with the item they point to) and
# label centers with the room each label takes; `size` is the width and
# height of the diagram, whose bottom left corner is (0, 0).
#
# Each label must stay clear of all arrows but its own. The intercept arrows
# to the far items run flat and pass close to the loading arrow of the item
# before; a higher triangle makes them steeper. For each of a few item
# spacings, the triangle goes up until all labels are clear, and the spacing
# that fills the region best wins: wide in a wide region, narrow in a tall
# one.
place_path_diagram <- function(n_items, label, var, aspect = NULL) {
  label_room <- label + 2 * path_layout$label_pad
  narrowest <- max(
    var[1] + 1.2,
    path_layout$box[1] + 1.5,
    label_room[1] + path_layout$gap + 2.5
  )
  layouts <- lapply(narrowest + seq(0, 3.5, by = 0.5), \(spacing) {
    start_y <- raise_triangle(n_items, spacing, label_room, var)
    layout <- build_path_layout(n_items, spacing, start_y, label_room, var)
    lift <- find_lift(layout, aspect)
    build_path_layout(n_items, spacing, start_y, label_room, var, lift)
  })
  fits <- vapply(layouts, \(layout) rate_fit(layout$size, aspect), numeric(1))
  move_to_origin(layouts[[which.max(fits)]])
}

# Height of the row of intercept labels: just above the arrow heads.
find_alpha_y <- function(label_room) {
  path_layout$arrow_head + 0.4 + label_room[2] / 2
}

# The lowest height of the triangle, in steps of a quarter line, at which
# every label on an arrow is clear of the other arrows. It starts at 5.5
# lines, or higher if the intercept labels would come closer than the gap.
# If no height up to 30 lines above the start clears all labels, the one
# with the fewest hits wins.
raise_triangle <- function(n_items, spacing, label_room, var) {
  stretch <- spacing / (spacing - label_room[1] - path_layout$gap)
  lowest <- max(5.5, find_alpha_y(label_room) * stretch)
  count_hits <- function(start_y) {
    layout <- build_path_layout(n_items, spacing, start_y, label_room, var)
    measure_label_hits(layout)
  }
  # whole lines first, then back down in quarter lines
  coarse <- lowest + 0:30
  hits <- rep(NA_real_, length(coarse))
  for (k in seq_along(coarse)) {
    hits[k] <- count_hits(coarse[k])
    if (hits[k] == 0) {
      break
    }
  }
  if (all(hits > 0, na.rm = TRUE)) {
    return(coarse[which.min(hits)])
  }
  clear <- coarse[k]
  for (start_y in clear - c(0.25, 0.5, 0.75)) {
    if (start_y < lowest || count_hits(start_y) > 0) {
      break
    }
    clear <- start_y
  }
  clear
}

# Positions of all parts of the diagram for an item spacing and a triangle
# height, in lines, with the first item at x = 0 and the tops of the item
# boxes at y = 0. `lift` raises everything above the boxes by a factor.
# Labels and arrows come in the same order: the intercepts of all items, then
# the loadings, then the errors.
build_path_layout <- function(
  n_items,
  spacing,
  start_y,
  label_room,
  var,
  lift = 1
) {
  box <- path_layout$box
  error_radius <- path_layout$error_radius
  triangle_size <- path_layout$triangle
  frame <- path_layout$frame

  # Items in a row, box tops at y = 0. The labels on the arrows sit in two
  # rows: alpha just above the boxes, lambda above all intercept arrows.
  # Along a row, the arrows' crossings must be a label width apart; they
  # spread out with the distance from where the arrows start, which sets the
  # height of eta: with eta at lambda_y * stretch, the loading labels are a
  # label width and the gap apart.
  item_x <- (seq_len(n_items) - 1) * spacing
  stretch <- spacing / (spacing - label_room[1] - path_layout$gap)

  # arrow ends: intercepts on the box's left part, loadings right of center;
  # the intercept arrows start at the middle of the triangle's right edge
  alpha_end <- item_x - 1.3
  lambda_end <- item_x + 0.6
  start_x <- item_x[1] - 4.8

  # The lambda row lies just above the intercept arrow to the last item, the
  # highest one, where the first loading label begins; eta stays at least 13
  # lines high.
  clearance <- path_layout$clearance
  first_left <- lambda_end[1] +
    (mean(item_x) - lambda_end[1]) / stretch -
    label_room[1] / 2 -
    clearance
  last_run <- alpha_end[n_items] - start_x
  under_label <- start_y *
    min(1, max(0, (alpha_end[n_items] - first_left) / last_run))
  lambda_y <- max(13 / stretch, under_label + label_room[2] / 2 + clearance)
  heights <- lift *
    c(
      alpha = find_alpha_y(label_room),
      start = start_y,
      lambda = lambda_y,
      eta = lambda_y * stretch
    )
  error_y <- -box[2] - 2 - error_radius
  var_y <- error_y - error_radius - 0.5 - var[2] / 2

  # where an arrow from (x0, y0) to (x1, 0) crosses the height y
  cross <- function(x0, y0, x1, y) x0 + (x1 - x0) * (y0 - y) / y0

  eta <- list(
    x = mean(item_x),
    y = heights[["eta"]],
    r = path_layout$eta_radius
  )
  triangle <- list(
    x = start_x + c(-0.75, 0.25, -0.25) * triangle_size[1],
    y = heights[["start"]] + c(-0.5, -0.5, 0.5) * triangle_size[2],
    text = c(
      start_x - 0.25 * triangle_size[1],
      heights[["start"]] - triangle_size[2] / 6
    )
  )
  toward_eta <- atan2(0 - eta$y, lambda_end - eta$x)
  # lists rather than data frames: the search builds many layouts
  arrows <- list(
    x0 = c(rep(start_x, n_items), eta$x + eta$r * cos(toward_eta), item_x),
    y0 = c(
      rep(heights[["start"]], n_items),
      eta$y + eta$r * sin(toward_eta),
      rep(error_y + error_radius, n_items)
    ),
    x1 = c(alpha_end, lambda_end, item_x),
    y1 = rep(c(0, 0, -box[2]), each = n_items),
    item = rep(seq_len(n_items), 3)
  )
  labels <- list(
    kind = rep(c("alpha", "lambda", "error_var"), each = n_items),
    item = rep(seq_len(n_items), 3),
    x = c(
      cross(start_x, heights[["start"]], alpha_end, heights[["alpha"]]),
      cross(eta$x, eta$y, lambda_end, heights[["lambda"]]),
      item_x
    ),
    y = rep(c(heights[["alpha"]], heights[["lambda"]], var_y), each = n_items),
    w = rep(c(label_room[1], label_room[1], var[1]), each = n_items),
    h = rep(c(label_room[2], label_room[2], var[2]), each = n_items)
  )

  # white space around the diagram; more on top keeps eta clear of the title
  bounds <- c(
    left = min(triangle$x, labels$x - labels$w / 2, item_x - box[1] / 2) -
      frame[2],
    right = max(labels$x + labels$w / 2, item_x + box[1] / 2) + frame[4],
    bottom = min(labels$y - labels$h / 2) - frame[1],
    top = eta$y + eta$r + frame[3]
  )
  list(
    items = list(x = item_x, y = -box[2] / 2, w = box[1], h = box[2]),
    errors = list(x = item_x, y = error_y, r = error_radius),
    eta = eta,
    triangle = triangle,
    arrows = arrows,
    labels = labels,
    bounds = bounds,
    size = unname(c(
      bounds["right"] - bounds["left"],
      bounds["top"] - bounds["bottom"]
    ))
  )
}

# In a region taller than the diagram, lift everything above the boxes: the
# arrows get steeper and the rows of labels move apart, while the spacing
# along each row and the width stay the same. Returns the factor, from 1 to
# 1.6; without a region, 1.
find_lift <- function(layout, aspect) {
  if (is.null(aspect)) {
    return(1)
  }
  room <- aspect *
    layout$size[1] +
    layout$bounds[["bottom"]] -
    layout$eta$r -
    path_layout$frame[3]
  min(1.6, max(1, room / layout$eta$y))
}

# How well a diagram of `size` fills a region of `aspect`: the scale it can
# take, or, without a region, the inverse of its area.
rate_fit <- function(size, aspect) {
  if (is.null(aspect)) {
    1 / prod(size)
  } else {
    min(1 / size[1], aspect / size[2])
  }
}

# Total length of arrow lines inside the labels on other arrows, each label
# widened by the clearance; 0 if all labels are clear. Arrow heads count with
# their longest strokes.
measure_label_hits <- function(layout) {
  lines <- trace_arrow_lines(layout$arrows, path_layout$arrow_head)
  labels <- layout$labels
  on_arrow <- which(labels$kind != "error_var")
  # every label with every line of the other arrows
  label <- rep(on_arrow, times = nrow(lines))
  line <- rep(seq_len(nrow(lines)), each = length(on_arrow))
  foreign <- label != lines[line, "arrow"]
  label <- label[foreign]
  line <- line[foreign]
  half_w <- labels$w[label] / 2 + path_layout$clearance
  half_h <- labels$h[label] / 2 + path_layout$clearance
  boxes <- cbind(
    labels$x[label] - half_w,
    labels$x[label] + half_w,
    labels$y[label] - half_h,
    labels$y[label] + half_h
  )
  sum(clip_segments(lines[line, 1:4, drop = FALSE], boxes))
}

# The lines of each arrow, as a matrix with columns x0, y0, x1, y1 and the
# arrow's number: the shaft and the two strokes of its head, which arrows()
# draws at 30 degrees to the shaft. `head` is the stroke length.
trace_arrow_lines <- function(arrows, head) {
  back <- atan2(arrows$y0 - arrows$y1, arrows$x0 - arrows$x1)
  strokes <- lapply(c(-1, 1) * pi / 6, \(turn) {
    cbind(
      arrows$x1,
      arrows$y1,
      arrows$x1 + head * cos(back + turn),
      arrows$y1 + head * sin(back + turn)
    )
  })
  shafts <- cbind(arrows$x0, arrows$y0, arrows$x1, arrows$y1)
  lines <- rbind(shafts, strokes[[1]], strokes[[2]])
  cbind(lines, arrow = rep(seq_along(arrows$x0), 3))
}

# Length of each segment (rows: x0, y0, x1, y1) inside its box (rows: left,
# right, bottom, top), by Liang-Barsky clipping: the segment enters the box
# at the latest side it crosses inward and leaves at the earliest it crosses
# outward.
clip_segments <- function(segments, boxes) {
  start <- segments[, 1:2, drop = FALSE]
  delta <- segments[, 3:4, drop = FALSE] - start
  # per side: the movement toward the outside, and the room inside at start
  outward <- cbind(-delta[, 1], delta[, 1], -delta[, 2], delta[, 2])
  room <- cbind(
    start[, 1] - boxes[, 1],
    boxes[, 2] - start[, 1],
    start[, 2] - boxes[, 3],
    boxes[, 4] - start[, 2]
  )
  enter <- rep(0, nrow(segments))
  leave <- rep(1, nrow(segments))
  missed <- rep(FALSE, nrow(segments))
  for (side in 1:4) {
    still <- outward[, side] == 0
    missed <- missed | (still & room[, side] < 0)
    t <- room[, side] / outward[, side]
    inward <- !still & outward[, side] < 0
    outward_now <- !still & outward[, side] > 0
    enter[inward] <- pmax(enter[inward], t[inward])
    leave[outward_now] <- pmin(leave[outward_now], t[outward_now])
  }
  inside <- pmax(0, leave - enter) * sqrt(rowSums(delta^2))
  inside[missed] <- 0
  inside
}

# Move the diagram so that its bottom left corner, with the white space
# around it, lies at (0, 0). Items, errors, arrows and labels become data
# frames.
move_to_origin <- function(layout) {
  shift_x <- function(v) v - layout$bounds[["left"]]
  shift_y <- function(v) v - layout$bounds[["bottom"]]
  arrows <- layout$arrows
  arrows[c("x0", "x1")] <- lapply(arrows[c("x0", "x1")], shift_x)
  arrows[c("y0", "y1")] <- lapply(arrows[c("y0", "y1")], shift_y)
  labels <- layout$labels
  labels$x <- shift_x(labels$x)
  labels$y <- shift_y(labels$y)
  items <- layout$items
  items$x <- shift_x(items$x)
  items$y <- shift_y(items$y)
  errors <- layout$errors
  errors$x <- shift_x(errors$x)
  errors$y <- shift_y(errors$y)
  triangle <- layout$triangle
  list(
    items = data.frame(items),
    errors = data.frame(errors),
    eta = list(
      x = shift_x(layout$eta$x),
      y = shift_y(layout$eta$y),
      r = layout$eta$r
    ),
    triangle = list(
      x = shift_x(triangle$x),
      y = shift_y(triangle$y),
      text = c(shift_x(triangle$text[1]), shift_y(triangle$text[2]))
    ),
    arrows = data.frame(arrows),
    labels = data.frame(labels),
    size = layout$size
  )
}

# Draw a circle; x, y and the radius are in user coordinates with equal units
# on both axes.
draw_circle <- function(x, y, radius, ...) {
  angle <- seq(0, 2 * pi, length.out = 100)
  polygon(x + radius * cos(angle), y + radius * sin(angle), ...)
}
