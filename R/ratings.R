# Supuestos y calculo de ratings.

#' Supuestos del cálculo de ratings
#'
#' Los factores de equivalencia de las piedras de handicap en los distintos
#' tamaños de tablero se discuten en
#' <https://web.archive.org/web/20231014034254/https://forums.online-go.com/t/ranking-and-handicaps/17739/26?u=alemitrani>.
#' Las constantes de la fórmula de rango siguen a OGS
#' (<https://github.com/online-go/online-go.com/blob/2e9ccea12b16fefeba8fb86e0312875964e16857/src/lib/rank_utils.ts#L50C1-L51C17>);
#' `const_d` se ajustó para que el rating 1918 sea el rango 0, como en OGS.
#' Desde ese rating se considera dan; bajo él, kyu.
#'
#' @return una lista con:
#'   \describe{
#'     \item{rating_por_unidad_handicap}{rating equivalente a una piedra de handicap.}
#'     \item{handicap_factor}{factor según el tamaño del tablero.}
#'     \item{const_a, const_c, const_d}{constantes de la fórmula de rango.}
#'     \item{rango_minimo}{rango mínimo de la tabla y del gráfico (30 kyu).}
#'     \item{init}{rating, desviación y volatilidad iniciales.}
#'     \item{personas_max_ratings_grafico}{máximo de personas en el gráfico si no se elige ninguna.}
#'     \item{minimo_partidos}{partidos que distinguen los grupos 1 y 2.}
#'   }
#' @keywords internal
rating_parameters <- function() {
  list(
    rating_por_unidad_handicap = 66.21465,
    handicap_factor = c("9 x 9" = 4, "13 x 13" = 16 / 9, "19 x 19" = 1),
    const_a = 525,
    const_c = 23.15,
    const_d = -30,
    rango_minimo = -30,
    init = c(1500, 350, 0.06),
    personas_max_ratings_grafico = 10,
    minimo_partidos = 10
  )
}

#' Convertir ratings en rangos
#'
#' rango = log(rating / const_a) * const_c + const_d, con un decimal.
#'
#' @param rating vector de ratings.
#' @param params supuestos, como los de [rating_parameters()].
#' @return el rango de cada rating. No se aplica el rango mínimo (ver
#'   [apply_min_rank()]). Para los
#'   ratings sin logaritmo definido el resultado es `NaN` o `-Inf`.
#' @keywords internal
rating_to_rank <- function(rating, params = rating_parameters()) {
  # algunos ratings calculados son negativos; el aviso de log() no aporta
  round(suppressWarnings(log(rating / params$const_a)) * params$const_c + params$const_d, 1)
}

#' Aplicar el rango mínimo
#'
#' Algunos ratings calculados quedan bajo el rango mínimo o son negativos, en cuyo
#' caso la fórmula de rango no está definida. A todos se les asigna el rango
#' mínimo, tanto en la tabla como en el gráfico.
#'
#' @param rango vector de rangos, como los de [rating_to_rank()].
#' @inheritParams rating_to_rank
#' @return los rangos, sin valores bajo el mínimo, faltantes ni infinitos
#'   negativos.
#' @keywords internal
apply_min_rank <- function(rango, params = rating_parameters()) {
  ifelse(is.na(rango) | rango < params$rango_minimo, params$rango_minimo, rango)
}

#' Calcular los ratings Glicko-2
#'
#' El handicap entra como una modificación del rating (argumento `gamma`).
#' Cada día con partidas es un período.
#'
#' @param partidas una fila por partida, vista por la persona con negras, con las
#'   columnas `fecha_hora`, `persona`, `oponente`, `victoria` y
#'   `handicap_rating`.
#' @inheritParams rating_to_rank
#' @return una lista con `resultados` (tabla de ratings), `persona_incluir`
#'   (personas que aparecen en el gráfico), `ratings_data` (datos usados) y
#'   `sobj` (resultado de [PlayerRatings::glicko2()]).
#' @keywords internal
calculate_ratings <- function(partidas, params = rating_parameters()) {
  handicap_vector <- as.vector(partidas$handicap_rating)

  ratings_data <- partidas %>%
    dplyr::mutate(tp = as.integer(format(fecha_hora, "%Y%m%d"))) %>%
    dplyr::select(tp, persona, oponente, victoria)

  sobj <- PlayerRatings::glicko2(ratings_data, init = params$init, gamma = handicap_vector,
                                 history = TRUE)

  resultados <- sobj[["ratings"]] %>%
    dplyr::mutate(grupo = ifelse(Games >= params$minimo_partidos, 1, 2)) %>%
    dplyr::rename(persona = Player, rating = Rating, volatilidad = Volatility,
                  partidos = Games, victorias = Win, derrotas = Loss)
  names(resultados)[names(resultados) == "Deviation"] <- "desviaci\u00f3n"

  resultados$rango <- apply_min_rank(rating_to_rank(resultados$rating, params), params)

  columnas <- c("grupo", "persona", "rating", "rango", "desviaci\u00f3n", "partidos",
                "victorias", "derrotas")
  resultados <- dplyr::select(resultados, dplyr::all_of(columnas))
  resultados$rating <- round(resultados$rating, 0)
  resultados[["desviaci\u00f3n"]] <- round(resultados[["desviaci\u00f3n"]], 0)
  resultados$tasa_victoria <- round(resultados$victorias / resultados$partidos, 2)

  persona_incluir <- resultados %>%
    dplyr::arrange(dplyr::desc(partidos)) %>%
    dplyr::mutate(incluir = ifelse(dplyr::row_number() <= params$personas_max_ratings_grafico, 1, 0)) %>%
    dplyr::select(persona, incluir)

  list(resultados = resultados, persona_incluir = persona_incluir,
       ratings_data = ratings_data, sobj = sobj)
}

#' Evolución del rango de cada persona
#'
#' @param calculo resultado de [calculate_ratings()].
#' @inheritParams rating_to_rank
#' @return un data frame con `fecha`, `persona`, `rating`, `rango` e `incluir`.
#' @keywords internal
rating_history <- function(calculo, params = rating_parameters()) {
  history <- as.data.frame(calculo$sobj[["history"]])
  history_long <- as.data.frame(t(history)) %>%
    tibble::rownames_to_column(var = "periodo") %>%
    tibble::as_tibble() %>%
    dplyr::filter(grepl("Rating", periodo)) %>%
    dplyr::mutate(periodo = stringr::str_replace(periodo, ".Rating", "")) %>%
    tidyr::pivot_longer(cols = !periodo) %>%
    dplyr::mutate(periodo = as.numeric(periodo)) %>%
    dplyr::rename(persona = name, rating = value)

  fechas <- calculo$ratings_data %>%
    dplyr::group_by(tp) %>%
    dplyr::summarize(count = dplyr::n()) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(tp) %>%
    dplyr::mutate(periodo = dplyr::row_number()) %>%
    dplyr::select(periodo, tp)

  history_long %>%
    dplyr::left_join(fechas, by = "periodo") %>%
    dplyr::mutate(fecha = as.Date(as.character(tp), "%Y%m%d"),
                  rango = apply_min_rank(rating_to_rank(rating, params), params)) %>%
    dplyr::select(fecha, persona, rating, rango) %>%
    dplyr::left_join(calculo$persona_incluir, by = "persona")
}
