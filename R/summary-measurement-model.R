#' Parameter eines Messmodells anzeigen
#'
#' Zeigt die Modellseite eines Messmodells aus [simulate_model()]: den Namen
#' des Modells und für jedes Item den Achsenabschnitt \eqn{\alpha_i}, die
#' Ladung \eqn{\lambda_i} und die Fehlervarianz
#' \eqn{\mathrm{Var}(\varepsilon_i)}{Var(epsilon_i)}, gerundet auf zwei
#' Dezimalstellen. Die Ausgabe des Messmodells selbst zeigt dagegen nur
#' Mittelwerte und Kovarianzmatrix.
#'
#' Enthält `object` eine Stichprobe (mit `n` erzeugt), nennt die Ausgabe
#' deren Größe. Die Parameter stammen auch dann aus dem Modell, aus dem die
#' Stichprobe gezogen wurde; es sind keine Schätzungen aus der Stichprobe.
#'
#' @param object Ein Messmodell aus [simulate_model()].
#' @param x Ein Objekt aus `summary()`.
#' @param ... Wird nicht verwendet.
#'
#' @return `summary()` gibt eine Liste der Klasse `summary.measurement_model`
#'   zurück, mit den Elementen `model` (das Modell wie in [simulate_model()]),
#'   `name` (der Name des Modells wie in der Vorlesung, etwa
#'   „tau-äquivalent“), `parameters` (ein Data Frame mit
#'   einer Zeile pro Item und den Spalten `Achsenabschnitt`, `Ladung` und
#'   `Fehlervarianz`, ungerundet) und `n` (die Stichprobengröße, `NULL` ohne
#'   Stichprobe). `print()` gibt `x` unsichtbar zurück.
#'
#' @seealso [simulate_model()] erzeugt das Messmodell,
#'   [plot.measurement_model()] zeichnet es.
#' @examples
#' x <- simulate_model("essentially_tau_equivalent", idealized = TRUE)
#' x
#' summary(x)
#'
#' # simulierte Stichprobe: die Parameter stammen aus dem Modell
#' set.seed(1)
#' simulate_model("tau_congeneric", n = 300) |> summary()
#' @export
summary.measurement_model <- function(object, ...) {
  check_model_object(object, arg = "object", fun = "summary()")
  parameters <- data.frame(
    Achsenabschnitt = unname(object$alpha),
    Ladung = unname(object$lambda),
    Fehlervarianz = unname(object$error_var),
    row.names = names(object$alpha)
  )
  structure(
    list(
      model = object$model,
      name = make_model_name(object$model),
      parameters = parameters,
      n = object$n
    ),
    class = "summary.measurement_model"
  )
}

#' @rdname summary.measurement_model
#' @export
print.summary.measurement_model <- function(x, ...) {
  cat("Modell: ", x$name, "\n", sep = "")
  if (!is.null(x$n)) {
    sample_size <- as.integer(x$n)
    cat(
      "Stichprobe mit n = ",
      sample_size,
      "; die Parameter stammen aus dem Modell, nicht aus der Stichprobe.\n",
      sep = ""
    )
  }
  cat("\n")
  table <- as.data.frame(
    lapply(x$parameters, formatC, format = "f", digits = 2),
    row.names = rownames(x$parameters)
  )
  print(table, right = TRUE)
  invisible(x)
}
