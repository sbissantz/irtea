#' Messmodell zeichnen
#'
#' Zeichnet ein Messmodell aus [simulate_model()], als Liniendiagramm
#' (`type = "lines"`, Voreinstellung) oder als Pfaddiagramm
#' (`type = "path"`). Der Titel nennt das Modell; jedes Item hat in beiden
#' Diagrammen dieselbe Farbe.
#'
#' @section Liniendiagramm:
#' Das linke Feld zeigt für jedes Item \eqn{i} die Gerade
#' \eqn{\alpha_i + \lambda_i \eta}{alpha_i + lambda_i eta}, die erwartete
#' Antwort in Abhängigkeit von der latenten Variable \eqn{\eta}. Die Punkte
#' sind die Antworten der Personen, die dünnen Striche von den Punkten zur
#' Geraden ihre Fehler \eqn{\varepsilon_i}{epsilon_i}. Die Punkte eines Items
#' sind leicht seitlich versetzt, damit die Striche einer Person nebeneinander
#' stehen. Items mit gleichem Achsenabschnitt und gleicher Ladung liegen auf
#' derselben Geraden und erscheinen als eine dicke, mehrfarbige Linie. Oben
#' links steht, ob die Achsenabschnitte \eqn{\alpha_i} und die Ladungen
#' \eqn{\lambda_i} der Items gleich sind.
#'
#' Das rechte Feld zeigt nur die Fehler, je Item als Streifen, dazu einen
#' Balken von plus/minus einer Standardabweichung des Fehlers im Modell. Oben
#' links steht, ob die Fehlervarianzen
#' \eqn{\mathrm{Var}(\varepsilon_i)}{Var(epsilon_i)} der Items gleich sind.
#' Beide Felder haben denselben Maßstab: Eine Einheit ist links und rechts
#' gleich lang.
#'
#' Enthält `x` eine Stichprobe (mit `n` erzeugt), zeigt die Grafik deren
#' Personen. Sonst zieht die Funktion `n_persons` Personen aus dem Modell;
#' mit [set.seed()] lässt sich die Grafik dann reproduzieren.
#'
#' @section Pfaddiagramm:
#' Oben steht die latente Variable \eqn{\eta} im Kreis, links die Konstante 1
#' im Dreieck, darunter stehen die Items \eqn{x_i} als Kästen und unter jedem
#' Item sein Fehler \eqn{\varepsilon_i}{epsilon_i} im Kreis, darunter die
#' Fehlervarianz \eqn{\mathrm{Var}(\varepsilon_i)}{Var(epsilon_i)}. Die
#' Pfeile vom Kreis zu den Items tragen die Ladungen \eqn{\lambda_i}, die
#' Pfeile vom Dreieck die Achsenabschnitte \eqn{\alpha_i}. Alle Pfeile zu
#' einem Item haben die Farbe des Items.
#'
#' Ist ein Parameter bei allen Items gleich, steht er ohne Index (etwa
#' \eqn{\lambda = 0.7}), sonst mit Index (\eqn{\lambda_1 = 0.4}). Die Werte
#' sind auf zwei Dezimalstellen gerundet; alle Werte eines Parameters haben
#' gleich viele Dezimalstellen, mindestens eine. Das Pfaddiagramm verwendet
#' keine Zufallszahlen.
#'
#' @section Mehrere Grafiken auf einer Seite:
#' Die Grafik füllt die nächste Zelle der Seite, auch wenn mit
#' `par(mfrow = ...)` oder [graphics::layout()] mehrere Zellen eingerichtet
#' sind. So lassen sich mehrere Messmodelle neben- oder untereinander
#' zeichnen; die nächste Grafik kommt in die nächste Zelle. In kleinen Zellen
#' wird die Schrift kleiner, damit alles Platz findet. Die Grafikparameter,
#' die die Funktion ändert, stellt sie danach wieder her.
#'
#' @param x Ein Messmodell aus [simulate_model()].
#' @param type `"lines"` (Voreinstellung) zeichnet das Liniendiagramm,
#'   `"path"` das Pfaddiagramm.
#' @param n_persons Anzahl der Personen im Liniendiagramm, eine ganze Zahl
#'   ab 1. Gilt nur, wenn `x` keine Stichprobe enthält; sonst wird es
#'   ignoriert.
#' @param ... Wird nicht verwendet.
#'
#' @return `x`, unsichtbar.
#'
#' @seealso [simulate_model()] erzeugt das Messmodell,
#'   [summary.measurement_model()] zeigt seine Parameter.
#' @examples
#' set.seed(1)
#' simulate_model("tau_equivalent") |> plot()
#' simulate_model("tau_equivalent") |> plot(type = "path")
#'
#' # feste Parameter, bei denen sich das Muster leicht erkennen lässt
#' simulate_model("tau_congeneric", idealized = TRUE) |> plot()
#' simulate_model("tau_congeneric", idealized = TRUE) |> plot(type = "path")
#'
#' # simulierte Stichprobe
#' simulate_model("parallel", n = 300) |> plot()
#'
#' # zwei Modelle nebeneinander
#' old <- par(mfrow = c(1, 2))
#' simulate_model("parallel", idealized = TRUE) |> plot(type = "path")
#' simulate_model("tau_congeneric", idealized = TRUE) |> plot(type = "path")
#' par(old)
#' @importFrom graphics abline arrows axis box legend par plot.new
#' @importFrom graphics plot.window points polygon rect segments strheight
#' @importFrom graphics strwidth text title
#' @importFrom grDevices adjustcolor col2rgb
#' @export
plot.measurement_model <- function(
  x,
  type = c("lines", "path"),
  n_persons = 40,
  ...
) {
  check_model_object(x)
  type <- match.arg(type)
  if (type == "lines") {
    persons <- pick_persons(x, n_persons)
  }

  # layout() cannot be saved with par(), so the plot never calls it: it takes
  # the caller's next cell and places its panels inside that cell with
  # par(plt). Only the parameters set here are restored, in this order:
  # setting mar recomputes plt from the text size, and setting it last gives
  # the caller's next plot its margins back.
  old_par <- par(c(
    "cex",
    "col.axis",
    "col.lab",
    "col.main",
    "fg",
    "las",
    "mgp",
    "tcl",
    "cex.main",
    "font.main",
    "plt",
    "mar"
  ))
  on.exit(par(old_par))
  par(mar = c(0, 0, 0, 0))
  plot.new()
  par(
    cex = 0.85,
    col.axis = plot_colors$dark,
    col.lab = plot_colors$dark,
    col.main = plot_colors$dark,
    fg = plot_colors$dark,
    las = 1,
    mgp = c(2.2, 0.7, 0),
    tcl = -0.3,
    cex.main = 1.2,
    font.main = 1
  )

  item_colors <- pick_item_colors(length(x$alpha))
  if (type == "lines") {
    draw_line_plot(x, persons, item_colors)
  } else {
    draw_path_diagram(x, item_colors)
  }
  invisible(x)
}

plot_colors <- list(dark = "#23373b", light = "#d6dadb")

# Stop if `x` lacks what the plots and the summary need, for example because
# an older version of simulate_model() made it. `arg` and `fun` name the
# argument and the function in the message.
check_model_object <- function(x, arg = "x", fun = "plot()") {
  n_items <- length(x$alpha)
  parameters <- list(x$alpha, x$lambda, x$error_var)
  complete <- is.list(x) &&
    isTRUE(x$model %in% models) &&
    n_items %in% 3:6 &&
    all(vapply(
      parameters,
      \(values) is.numeric(values) && length(values) == n_items,
      logical(1)
    )) &&
    all(is.finite(unlist(parameters)))
  sample_complete <- is.null(x$eta) ||
    (is.numeric(x$eta) &&
      is.data.frame(x$data) &&
      identical(dim(x$data), c(length(x$eta), n_items)))
  if (!complete || !sample_complete) {
    # fmt: skip
    stop(
      "`", arg, "` enth\u00e4lt nicht alle Parameter, die ", fun,
      " braucht; vielleicht stammt es aus einer \u00e4lteren Version von ",
      "simulate_model(). Erzeugen Sie es mit simulate_model() neu.",
      call. = FALSE
    )
  }
}

# The persons in the line plot: the stored sample, or `n_persons` persons
# drawn from the model. Each person has a value on eta and one error per item.
pick_persons <- function(x, n_persons) {
  if (is.null(x$eta)) {
    if (!is_whole_number(n_persons, 1)) {
      stop("`n_persons` muss eine ganze Zahl ab 1 sein.", call. = FALSE)
    }
    persons <- draw_persons(n_persons, x$error_var)
  } else {
    # the sample's errors: answers minus the model's expected answers
    expected <- compute_answers(x, list(eta = x$eta, errors = 0))
    persons <- list(eta = x$eta, errors = as.matrix(x$data) - expected)
  }
  persons$errors <- unname(persons$errors)
  persons
}

# The rule for "equal" parameters in both plots: values that differ only by
# floating-point error, such as 0.1 + 0.2 and 0.3, count as equal.
is_equal <- function(a, b) {
  abs(a - b) < 1e-8
}

# TRUE if all values are equal by that rule.
is_constant <- function(values) {
  all(is_equal(values, values[1]))
}

# Viridis colors without the pale yellow end, which is hard to see on white.
pick_item_colors <- function(n_items) {
  viridisLite::viridis(n_items, end = 0.85)
}

# White or dark text on a filled background, whichever has the higher
# contrast ratio (WCAG).
pick_text_color <- function(fill) {
  contrast <- function(a, b) {
    (max(a, b) + 0.05) / (min(a, b) + 0.05)
  }
  fill_luminance <- compute_luminance(fill)
  white <- contrast(fill_luminance, 1)
  dark <- contrast(fill_luminance, compute_luminance(plot_colors$dark))
  if (white >= dark) "white" else plot_colors$dark
}

# Relative luminance of a color (WCAG), from 0 (black) to 1 (white).
compute_luminance <- function(color) {
  channels <- col2rgb(color)[, 1] / 255
  linear <- ifelse(
    channels <= 0.03928,
    channels / 12.92,
    ((channels + 0.055) / 1.055)^2.4
  )
  sum(c(0.2126, 0.7152, 0.0722) * linear)
}

# German model names in plain text, as the workbook writes them. A locale that
# cannot show the umlaut (such as C) gets "ae" instead of a garbled character.
# Strings with umlauts use \u escapes; `# fmt: skip` keeps the formatter from
# changing them.
make_model_name <- function(model) {
  # fmt: skip
  umlaut <- if (is.na(iconv("\u00e4", "UTF-8", ""))) "ae" else "\u00e4"
  equivalent <- paste0("tau-", umlaut, "quivalent")
  switch(
    model,
    parallel = "tau-parallel",
    essentially_parallel = "essenziell tau-parallel",
    tau_equivalent = equivalent,
    essentially_tau_equivalent = paste("essenziell", equivalent),
    tau_congeneric = "tau-kongenerisch"
  )
}

# The model name as plotmath, tau as a Greek letter.
make_model_title <- function(model) {
  parts <- strsplit(make_model_name(model), "tau", fixed = TRUE)[[1]]
  if (parts[1] == "") {
    bquote(tau * .(parts[2]))
  } else {
    bquote(.(parts[1]) * tau * .(parts[2]))
  }
}

# Place panels side by side in the current figure region, above a strip for
# a legend. Margins (bottom, left, top, right) and the strip are in lines.
# Returns each panel's plot region and the strip as fractions of the figure
# region, for par(plt). In a small cell the text shrinks, so that the margins
# take at most half of the cell.
place_panels <- function(widths, margins, strip = 0) {
  figure <- par("fin")
  cell_widths <- figure[1] * widths / sum(widths)
  # par("csi") lags behind par(cex) until the next plot.new()
  line <- par("cin")[2] * par("cex") * par("mex")
  shares <- c(
    vapply(margins, \(m) m[2] + m[4], numeric(1)) * line / cell_widths,
    vapply(margins, \(m) m[1] + m[3] + strip, numeric(1)) * line / figure[2]
  )
  shrink <- min(1, 0.5 / max(shares))
  par(cex = par("cex") * shrink)
  line <- line * shrink

  cell_left <- cumsum(c(0, cell_widths))
  panels <- lapply(seq_along(margins), \(i) {
    margin <- margins[[i]] * line
    c(
      (cell_left[i] + margin[2]) / figure[1],
      (cell_left[i + 1] - margin[4]) / figure[1],
      (strip * line + margin[1]) / figure[2],
      1 - margin[3] / figure[2]
    )
  })
  list(
    panels = panels,
    margins = margins,
    strip = c(0, 1, 0, strip * line / figure[2])
  )
}

# Start a panel in the current cell. `plt` places it; `mar` (in lines) only
# places the title, which follows mar, not plt. Setting mar before plt keeps
# the panel where plt puts it.
open_panel <- function(plt, mar = c(0, 0, 0, 0)) {
  par(mar = mar, plt = plt, new = TRUE)
  plot.new()
}

# Line plot: the answers and lines on the left, the errors on the right, the
# legend below.
draw_line_plot <- function(x, persons, item_colors) {
  n_items <- length(x$alpha)
  regions <- place_panels(
    widths = c(3, 0.5 + 0.27 * n_items),
    margins = list(c(3.8, 3.8, 2.6, 0.5), c(3.8, 2.6, 2.6, 0.8)),
    strip = 3
  )
  item_labels <- as.expression(lapply(seq_len(n_items), \(i) bquote(x[.(i)])))
  error_relation <- relate_items(
    x$error_var,
    quote(Var(epsilon[i])),
    quote(Var(epsilon[j]))
  )

  open_panel(regions$panels[[1]], regions$margins[[1]])
  answers <- draw_answer_panel(x, persons, item_colors, error_relation)

  open_panel(regions$panels[[2]], regions$margins[[2]])
  draw_error_panel(
    x,
    persons$errors,
    item_colors,
    item_labels,
    answers$span,
    answers$label_size,
    error_relation
  )

  open_panel(regions$strip)
  legend(
    "center",
    legend = item_labels,
    col = item_colors,
    lwd = 3,
    seg.len = 1.6,
    horiz = TRUE,
    bty = "n",
    text.col = plot_colors$dark
  )
}

# Opacity of dots and sticks: full up to 40 persons, then falling with the
# square root of the number of persons, down to half from 160 persons on.
pick_opacity <- function(n_persons, opacity) {
  opacity * min(1, max(0.5, sqrt(40 / n_persons)))
}

# Smaller dots for many persons.
pick_dot_size <- function(n_persons) {
  if (n_persons > 100) 0.55 else 0.7
}

# Positions in the left panel: each item's dots shifted sideways, so that one
# person's sticks stand side by side; the dots' points on the lines; and the x
# and y ranges that hold dots and lines.
place_dots <- function(x, persons) {
  n_items <- length(x$alpha)
  step <- min(0.07, 0.25 / (n_items - 1))
  offsets <- (seq_len(n_items) - (n_items + 1) / 2) * step
  dots_x <- outer(persons$eta, offsets, "+")
  on_line <- sweep(sweep(dots_x, 2, x$lambda, "*"), 2, x$alpha, "+")
  dots_y <- on_line + persons$errors

  x_max <- max(2.5, abs(dots_x))
  xlim <- c(-x_max, x_max)
  line_ends <- outer(xlim, x$lambda) + rep(x$alpha, each = 2)
  ylim <- range(dots_y, line_ends)
  # the error panel needs the same span and must fit all errors
  needed <- 2.1 * max(abs(persons$errors), sqrt(x$error_var))
  if (diff(ylim) < needed) {
    ylim <- mean(ylim) + c(-1, 1) * needed / 2
  }
  list(x = dots_x, y = dots_y, on_line = on_line, xlim = xlim, ylim = ylim)
}

# Left panel: one line per item, the persons' answers, and a stick from each
# answer to its line. Returns the panel's y span and the size of the relation
# labels for the error panel.
draw_answer_panel <- function(x, persons, item_colors, error_relation) {
  n_persons <- length(persons$eta)
  dots <- place_dots(x, persons)
  relations <- list(
    relate_items(x$alpha, quote(alpha[i]), quote(alpha[j])),
    relate_items(x$lambda, quote(lambda[i]), quote(lambda[j]))
  )
  room <- make_label_room(x, dots, persons$errors, relations, error_relation)

  plot.window(dots$xlim, room$ylim)
  axis(1)
  axis(2)
  box()
  title(
    main = make_model_title(x$model),
    xlab = quote("latente Variable " * eta),
    ylab = "Antwort"
  )

  dot_opacity <- pick_opacity(n_persons, 0.7)
  stick_opacity <- pick_opacity(n_persons, 0.55)
  for (item in seq_along(x$alpha)) {
    segments(
      dots$x[, item],
      dots$on_line[, item],
      dots$x[, item],
      dots$y[, item],
      col = adjustcolor(item_colors[item], stick_opacity)
    )
    points(
      dots$x[, item],
      dots$y[, item],
      pch = 16,
      cex = pick_dot_size(n_persons),
      col = adjustcolor(item_colors[item], dot_opacity)
    )
  }
  draw_item_lines(x$alpha, x$lambda, item_colors)
  draw_relations(relations, room$label_size)
  list(span = diff(room$ylim), label_size = room$label_size)
}

# Right panel: the errors alone, one strip per item, with a bar of plus or
# minus one standard deviation of the error.
draw_error_panel <- function(
  x,
  errors,
  item_colors,
  item_labels,
  span,
  label_size,
  error_relation
) {
  n_items <- length(x$alpha)
  n_persons <- nrow(errors)

  plot.window(c(0.4, n_items + 0.6), c(-span, span) / 2)
  axis(1, at = seq_len(n_items), labels = item_labels)
  axis(2)
  box()
  title(main = quote("Fehler " * epsilon[i]))
  abline(h = 0, col = plot_colors$light)

  # golden-ratio steps spread the dots evenly without random numbers
  spread <- ((seq_len(n_persons) * 0.618034) %% 1 - 0.5) * 0.44
  dot_opacity <- pick_opacity(n_persons, 0.45)
  for (item in seq_len(n_items)) {
    points(
      item - 0.08 + spread,
      errors[, item],
      pch = 16,
      cex = pick_dot_size(n_persons),
      col = adjustcolor(item_colors[item], dot_opacity)
    )
    error_sd <- sqrt(x$error_var[item])
    segments(
      item + 0.36,
      -error_sd,
      item + 0.36,
      error_sd,
      lwd = 4,
      col = item_colors[item],
      lend = "butt"
    )
  }
  # the panel is narrow, so the label may need a smaller size
  relations <- list(error_relation)
  draw_relations(relations, fit_label_size(relations, label_size))
}

# Group the items whose lines are identical: equal intercept and equal
# loading. Returns a list of item numbers per line.
group_lines <- function(alpha, lambda) {
  first <- vapply(
    seq_along(alpha),
    \(item) {
      which(is_equal(alpha, alpha[item]) & is_equal(lambda, lambda[item]))[1]
    },
    integer(1)
  )
  unname(split(seq_along(alpha), first))
}

# Draw one line per item. Identical lines are shifted by one line width each,
# so they touch and read as one thick, multi-colored line.
draw_item_lines <- function(alpha, lambda, item_colors) {
  usr <- par("usr")
  pin <- par("pin")
  x_inch <- pin[1] / (usr[2] - usr[1])
  y_inch <- pin[2] / (usr[4] - usr[3])
  for (items in group_lines(alpha, lambda)) {
    # thinner lines for big groups keep the band from getting too wide
    width <- min(3, 9 / length(items))
    slope_inch <- lambda[items[1]] * y_inch / x_inch
    # one line width is 1/96 inch; convert it to a vertical shift in y units
    step <- width / 96 * sqrt(1 + slope_inch^2) / y_inch
    shifts <- (seq_along(items) - mean(seq_along(items))) * step
    for (k in seq_along(items)) {
      item <- items[k]
      abline(
        alpha[item] - shifts[k],
        lambda[item],
        lwd = width,
        col = item_colors[item],
        lend = "butt"
      )
    }
  }
}

# Plotmath for "equal across items" or "different across items", such as
# alpha[i] == alpha[j].
relate_items <- function(values, item_i, item_j) {
  if (is_constant(values)) {
    bquote(.(item_i) == .(item_j))
  } else {
    bquote(.(item_i) != .(item_j))
  }
}

relation_size <- 1.1

# Write relations between items in the panel's top left corner. Returns the
# corner box; with `plot = FALSE` it only measures.
draw_relations <- function(relations, cex = relation_size, plot = TRUE) {
  legend(
    "topleft",
    legend = as.expression(relations),
    bty = "n",
    cex = cex,
    inset = c(-0.02, 0),
    text.col = plot_colors$dark,
    plot = plot
  )$rect
}

# Return the label size for the relations: `size`, shrunk only if the label
# would stick out of a narrow panel on the right. Text width is not quite
# proportional to its size, so measure again.
fit_label_size <- function(relations, size) {
  for (attempt in 1:5) {
    label <- draw_relations(relations, size, plot = FALSE)
    overhang <- label$left + label$w - par("usr")[2]
    if (overhang <= 0) {
      break
    }
    size <- size * 0.97 * (label$w - overhang) / label$w
  }
  size
}

# Return the left panel's y range and the size of the relation labels. Each
# label sits in a panel's top left corner and must stay clear of the data
# below it: the left label of the dots, sticks and lines under it, the error
# label of all errors and error bars. Raising the top of the y range makes
# room. Both panels have the same span and plot height, so a label's height
# in inches holds for both. If the room would stretch the range by more than
# 40 percent, as in small panels, both labels shrink instead, down to 40
# percent of their size.
make_label_room <- function(x, dots, errors, relations, error_relation) {
  plot.window(dots$xlim, dots$ylim)
  usr <- par("usr")
  plot_height <- par("pin")[2]
  left_label <- draw_relations(relations, plot = FALSE)
  error_label <- draw_relations(list(error_relation), plot = FALSE)
  label_heights <- c(left_label$h, error_label$h) * plot_height / diff(usr[3:4])
  gap <- 0.06

  # highest point under the left label: dots, sticks and lines
  corner <- c(usr[1], left_label$left + left_label$w)
  in_corner <- dots$x <= corner[2]
  corner_top <- max(
    dots$y[in_corner],
    dots$on_line[in_corner],
    outer(corner, x$lambda) + rep(x$alpha, each = 2)
  )

  # With the y range c(bottom, bottom + span), the left panel's top lies at
  # bottom + 1.04 * span, the error panel's at 0.54 * span, and a label of
  # h inches takes 1.08 * h / plot_height of the span. Below the labels, the
  # data reach corner_top - bottom on the left and error_top on the right.
  panel_tops <- c(1.04, 0.54)
  data_tops <- c(corner_top - dots$ylim[1], max(0, errors, sqrt(x$error_var)))
  span <- diff(dots$ylim)
  max_span <- 1.4 * span
  free_inches <- (panel_tops - data_tops / max_span) * plot_height / 1.08
  shrink <- max(0.4, min(1, (free_inches - gap) / label_heights))
  shares <- 1.08 * (label_heights * shrink + gap) / plot_height
  # the floor only matters if the labels cannot shrink enough
  needed <- data_tops / pmax(panel_tops - shares, 0.05)
  list(
    ylim = dots$ylim[1] + c(0, max(span, needed)),
    label_size = relation_size * shrink
  )
}
