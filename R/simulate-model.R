#' Mittelwerte und Kovarianzmatrix eines Messmodells erzeugen
#'
#' Erzeugt Mittelwerte und Kovarianzmatrix von Items, die einem der fünf
#' Messmodelle der Klassischen Testtheorie folgen. Jedes Item \eqn{i} folgt
#' der Modellgleichung
#' \deqn{x_i = \alpha_i + \lambda_i \eta + \varepsilon_i}{x_i = alpha_i +
#' lambda_i eta + epsilon_i}
#' mit dem Achsenabschnitt \eqn{\alpha_i}, der Ladung \eqn{\lambda_i}, der
#' latenten Variable \eqn{\eta \sim N(0, 1)}{eta ~ N(0, 1)} und dem Fehler
#' \eqn{\varepsilon_i}{epsilon_i} mit der Fehlervarianz
#' \eqn{\mathrm{Var}(\varepsilon_i)}{Var(epsilon_i)}.
#' Die Parameter werden bei jedem Aufruf neu gezogen; mit [set.seed()] lassen
#' sich die Werte reproduzieren. Mit `idealized = TRUE` sind sie fest gewählt,
#' sodass sich das Muster des Modells leicht erkennen lässt.
#'
#' Ohne `n` gibt die Funktion die exakten modellimplizierten Werte zurück, wie
#' in den Tabellen der Vorlesung. Mit `n` simuliert sie eine Stichprobe dieser
#' Größe: Sie zieht für jede Person einen Wert \eqn{\eta} und für jedes Item
#' einen Fehler und berechnet die Antworten aus der Modellgleichung. Dann gibt
#' sie Mittelwerte und Kovarianzmatrix der Stichprobe zurück, und die Muster
#' des Modells gelten nur noch ungefähr.
#'
#' Die Modelle zeigen sich so in den Werten:
#'
#' | Modell | Mittelwerte | Varianzen | Kovarianzen |
#' |---|---|---|---|
#' | `"parallel"` | gleich | gleich | gleich |
#' | `"essentially_parallel"` | verschieden | gleich | gleich |
#' | `"tau_equivalent"` | gleich | verschieden | gleich |
#' | `"essentially_tau_equivalent"` | verschieden | verschieden | gleich |
#' | `"tau_congeneric"` | verschieden | verschieden | verschieden |
#'
#' @param model Messmodell, eines von `"parallel"`, `"essentially_parallel"`,
#'   `"tau_equivalent"`, `"essentially_tau_equivalent"` und
#'   `"tau_congeneric"`.
#' @param n_items Anzahl der Items, eine ganze Zahl von 3 bis 6.
#' @param n Stichprobengröße, eine ganze Zahl ab 10. `NULL` (Voreinstellung)
#'   gibt die exakten modellimplizierten Werte zurück.
#' @param idealized `FALSE` (Voreinstellung) zieht die Parameter zufällig.
#'   `TRUE` wählt feste Parameter, bei jedem Aufruf dieselben, sodass sich das
#'   Muster des Modells leicht erkennen lässt. Bei drei Items sind die
#'   Achsenabschnitte gleich 3 oder 4.2, 3 und 1.8 (beim tau-kongenerischen
#'   Modell 3.6, 3 und 2.4), die Ladungen gleich 0.7 oder 0.4, 0.7 und 1, die
#'   Fehlervarianzen gleich 0.3 oder 0.1, 0.3 und 0.6. Bei mehr Items liegen
#'   die Werte in denselben Bereichen. Mit `n` bleibt die Stichprobe zufällig.
#'
#' @return Eine Liste der Klasse `measurement_model` mit den Elementen
#'   `model`, `means` (Mittelwerte), `cov` (Kovarianzmatrix), `n` sowie den
#'   Parametern `alpha` (Achsenabschnitte), `lambda` (Ladungen) und
#'   `error_var` (Fehlervarianzen). Bei simulierten Werten kommen `eta` (die
#'   Werte der Personen auf der latenten Variable) und `data` (die simulierten
#'   Antworten) hinzu. Die Ausgabe zeigt nur Mittelwerte und Kovarianzmatrix,
#'   nicht das Modell; [summary.measurement_model()] zeigt seine Parameter,
#'   [plot.measurement_model()] zeichnet es.
#'
#' @seealso [play_roulette()] zum Üben, [summary.measurement_model()] für die
#'   Parameter, [plot.measurement_model()] zum Zeichnen.
#' @examples
#' set.seed(1)
#' simulate_model("tau_equivalent", n_items = 4)
#'
#' # feste Parameter, bei denen sich das Muster leicht erkennen lässt
#' simulate_model("tau_congeneric", idealized = TRUE)
#'
#' # simulierte Stichprobe: die Muster gelten nur noch ungefähr
#' simulate_model("parallel", n = 300)
#' @export
simulate_model <- function(
  model = c(
    "parallel",
    "essentially_parallel",
    "tau_equivalent",
    "essentially_tau_equivalent",
    "tau_congeneric"
  ),
  n_items = 3,
  n = NULL,
  idealized = FALSE
) {
  model <- match.arg(model)
  if (!is_whole_number(n_items, 3, 6)) {
    stop("`n_items` muss eine ganze Zahl von 3 bis 6 sein.", call. = FALSE)
  }
  if (!is.null(n) && !is_whole_number(n, 10)) {
    stop("`n` muss `NULL` oder eine ganze Zahl ab 10 sein.", call. = FALSE)
  }
  if (!isTRUE(idealized) && !isFALSE(idealized)) {
    stop("`idealized` muss `TRUE` oder `FALSE` sein.", call. = FALSE)
  }

  parameters <- if (idealized) {
    fix_parameters(model, n_items)
  } else {
    draw_parameters(model, n_items)
  }

  means <- parameters$alpha
  covariance <- outer(parameters$lambda, parameters$lambda)
  diag(covariance) <- parameters$lambda^2 + parameters$error_var
  covariance <- round(covariance, 2)
  item_names <- paste0("x", seq_len(n_items))
  names(means) <- item_names
  dimnames(covariance) <- list(item_names, item_names)
  parameters <- lapply(parameters, stats::setNames, item_names)

  result <- c(
    list(model = model, means = means, cov = covariance, n = n),
    parameters
  )
  if (!is.null(n)) {
    persons <- draw_persons(n, parameters$error_var)
    data <- compute_answers(parameters, persons)
    colnames(data) <- item_names
    result$means <- colMeans(data)
    result$cov <- stats::cov(data)
    result$eta <- persons$eta
    result$data <- as.data.frame(data)
  }
  structure(result, class = "measurement_model")
}

models <- eval(formals(simulate_model)$model)

# The models' names as the lecture writes them: the one list of names for the
# summary, the plot titles and the quiz. Strings with umlauts use \u escapes;
# `# fmt: skip` keeps the formatter from changing them.
# fmt: skip
model_names <- c(
  parallel = "parallel",
  essentially_parallel = "essenziell parallel",
  tau_equivalent = "tau-\u00e4quivalent",
  essentially_tau_equivalent = "essenziell tau-\u00e4quivalent",
  tau_congeneric = "tau-kongenerisch"
)

# The model's name from `model_names`. A locale that cannot show the umlaut
# (such as C) gets "ae" instead of a garbled character.
make_model_name <- function(model) {
  name <- model_names[[model]]
  # fmt: skip
  if (is.na(iconv("\u00e4", "UTF-8", ""))) {
    name <- gsub("\u00e4", "ae", name, fixed = TRUE)
  }
  name
}

# TRUE for a single whole number from `min` to `max`, such as 4 or 4L; FALSE
# for 4.5, NA, Inf, "4" and vectors.
is_whole_number <- function(x, min, max = Inf) {
  is.numeric(x) &&
    length(x) == 1 &&
    is.finite(x) &&
    x == round(x) &&
    x >= min &&
    x <= max
}

# Which parameters are equal across items in each model.
describe_model <- function(model) {
  list(
    equal_intercepts = model %in% c("parallel", "tau_equivalent"),
    equal_error_var = model %in% c("parallel", "essentially_parallel"),
    congeneric = model == "tau_congeneric"
  )
}

# Draw random parameters. The order of the draws is fixed: workbook chapters
# rely on set.seed() giving the same means and covariances as before.
draw_parameters <- function(model, n_items) {
  features <- describe_model(model)

  alpha <- if (features$equal_intercepts) {
    rep(draw_distinct(seq(1.5, 4.5, by = 0.1), 1), n_items)
  } else {
    draw_distinct(seq(1.5, 4.5, by = 0.1), n_items, min_gap = 0.2)
  }

  error_var <- if (features$equal_error_var) {
    rep(draw_distinct(seq(0.2, 0.5, by = 0.05), 1), n_items)
  } else {
    draw_distinct(seq(0.1, 0.6, by = 0.05), n_items, min_gap = 0.1)
  }

  # one-decimal loadings keep every covariance at two decimals
  lambda <- if (features$congeneric) {
    draw_distinct(seq(0.4, 1, by = 0.1), n_items)
  } else {
    rep(sqrt(draw_distinct(seq(0.3, 0.7, by = 0.05), 1)), n_items)
  }

  list(alpha = alpha, lambda = lambda, error_var = error_var)
}

# Fixed parameters that show the model's pattern clearly. Item 1 has the
# highest intercept, the lowest loading and the smallest error variance.
fix_parameters <- function(model, n_items) {
  features <- describe_model(model)

  lambda <- if (features$congeneric) {
    ideal_loadings[[n_items - 2]]
  } else {
    rep(0.7, n_items)
  }

  alpha <- if (features$equal_intercepts) {
    rep(3, n_items)
  } else if (features$congeneric) {
    # all lines cross at eta = 2, inside the plot
    round(4.4 - 2 * lambda, 2)
  } else {
    round(seq(4.2, 1.8, length.out = n_items), 2)
  }

  error_var <- if (features$equal_error_var) {
    rep(0.3, n_items)
  } else {
    ideal_error_var[[n_items - 2]]
  }

  list(alpha = alpha, lambda = lambda, error_var = error_var)
}

# Loadings for 3 to 6 items, spread over 0.4 to 1. One decimal keeps every
# covariance at two decimals, so 5 and 6 items are not exactly evenly spaced.
# No two covariances are equal; for 6 items this rules out 0.4, 0.5, 0.8 and
# 1 together (0.4 * 1 = 0.5 * 0.8).
ideal_loadings <- list(
  c(0.4, 0.7, 1),
  c(0.4, 0.6, 0.8, 1),
  c(0.4, 0.5, 0.7, 0.9, 1),
  c(0.4, 0.5, 0.6, 0.7, 0.9, 1)
)

# Error variances for 3 to 6 items, spread over 0.1 to 0.6.
ideal_error_var <- list(
  c(0.1, 0.3, 0.6),
  c(0.1, 0.27, 0.43, 0.6),
  c(0.1, 0.22, 0.35, 0.48, 0.6),
  c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6)
)

# Draw each person's value on the latent variable and one error per item.
draw_persons <- function(n, error_var) {
  eta <- stats::rnorm(n)
  noise <- matrix(stats::rnorm(n * length(error_var)), n, length(error_var))
  list(eta = eta, errors = sweep(noise, 2, sqrt(error_var), "*"))
}

# Linear model equation x_i = alpha_i + lambda_i * eta + epsilon_i. Another
# link, such as the logit for the Rasch model, would replace only this step.
compute_answers <- function(parameters, persons) {
  expected <- sweep(
    outer(persons$eta, parameters$lambda),
    2,
    parameters$alpha,
    "+"
  )
  unname(expected + persons$errors)
}

# Draw `size` values from `values` without replacement, at least `min_gap`
# apart, so that different values stay visibly different after rounding.
draw_distinct <- function(values, size, min_gap = 0) {
  repeat {
    drawn <- values[sample.int(length(values), size)]
    if (size == 1 || min(diff(sort(drawn))) >= min_gap - 1e-9) {
      return(drawn)
    }
  }
}

#' @export
as.data.frame.measurement_model <- function(x, ...) {
  formatted <- formatC(x$cov, format = "f", digits = 2)
  formatted[upper.tri(formatted)] <- ""
  table <- rbind(
    Mittelwert = formatC(x$means, format = "f", digits = 2),
    formatted
  )
  as.data.frame(table, stringsAsFactors = FALSE)
}

#' @export
print.measurement_model <- function(x, ...) {
  print(as.data.frame(x), right = TRUE)
  invisible(x)
}
