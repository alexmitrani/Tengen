#' Tengen: ratings del Club Tengen de Go
#'
#' El paquete contiene la aplicación web del club, que calcula los ratings de las
#' personas con los resultados de sus partidas, y las funciones que agregan los
#' resultados de los torneos a esos datos. Los datos no son parte del paquete:
#' se guardan en un repositorio privado.
#'
#' Las funciones principales son [run_app()], [update_player_index()],
#' [import_tournaments()] y [report_new_players()]. La documentación completa
#' está en `vignette("tengen", package = "Tengen")`.
#'
#' @importFrom dplyr %>%
#' @importFrom stats ave setNames
#' @importFrom utils head
#' @keywords internal
"_PACKAGE"

# nombres de columnas que se usan en las expresiones de dplyr, tidyr y ggplot2
utils::globalVariables(c(
  "Deviation", "Games", "Loss", "Player", "Rating", "Volatility", "Win",
  "color", "comentario", "derrotas", "fecha", "fecha_hora", "grupo", "handicap",
  "handicap_factor", "handicap_rating", "incluir", "name", "oponente",
  "partida", "partidos", "periodo", "persona", "persona.1", "persona.2",
  "rango", "rating", "tablero", "tasa_victoria", "tp", "value", "victoria",
  "victorias"
))
