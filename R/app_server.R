# Servidor de la aplicacion.

#' Servidor de la aplicación
#'
#' @inheritParams app_ui
#' @return la función de servidor que usa [shiny::shinyApp()].
#' @keywords internal
app_server <- function(data) {

  gamesdf <- data$gamesdf

  function(input, output, session) {

    session$onSessionEnded(shiny::stopApp)

    # filas de las personas elegidas; todas si no se elige ninguna
    elegidas <- function(d) {
      if (is.null(input$persona_Input_games)) return(d)
      dplyr::filter(d, persona %in% input$persona_Input_games)
    }

    # datos generales -------------------------------------------------------

    output$numero_personas <- shiny::renderText({
      length(unique(data$resultados$persona))
    })

    output$numero_partidos <- shiny::renderText({
      nrow(data$mydf)  # una fila por partida (la de negras)
    })

    output$date_time_update <- shiny::renderText({
      as.character(data$mydf$fecha_hora[1])
    })

    # rating ----------------------------------------------------------------

    history_data <- shiny::reactive({
      if (is.null(input$persona_Input_games)) {
        dplyr::filter(data$history_long2, incluir == 1)
      } else {
        elegidas(data$history_long2)
      }
    })

    output$history_plot <- plotly::renderPlotly({

      ymin <- floor(min(history_data()$rango))
      ymax <- ceiling(max(history_data()$rango))

      # plotly interpreta algunas etiquetas HTML (p. ej. enlaces) en la leyenda y
      # en el texto emergente, así que los nombres se escapan
      datos_grafico <- history_data() %>%
        dplyr::mutate(persona = as.character(htmltools::htmlEscape(persona)))

      p <- ggplot2::ggplot(datos_grafico, ggplot2::aes(x = fecha, y = rango, color = persona)) +
        ggplot2::geom_line() +
        ggplot2::xlab("fecha") +
        ggplot2::ylab("rango") +
        ggplot2::scale_y_continuous(breaks = seq(ymin, ymax, by = 1))

      plotly::ggplotly(p)

    })

    rating_data <- shiny::reactive(elegidas(data$resultados))

    output$rating_data_table <- DT::renderDataTable(DT::datatable(
      dplyr::arrange(rating_data(), grupo, dplyr::desc(rating)),
      style = "bootstrap"))

    # resumen ---------------------------------------------------------------

    resumen_data <- shiny::reactive({
      elegidas(gamesdf) %>%
        dplyr::group_by(persona, oponente, tablero, handicap) %>%
        dplyr::summarize(partidos = dplyr::n(), victorias = sum(victoria),
                         tasa_victoria = round(victorias / partidos, 2), .groups = "drop")
    })

    output$resumen_data_table <- DT::renderDataTable(DT::datatable(
      dplyr::arrange(resumen_data(), dplyr::desc(partidos), dplyr::desc(tasa_victoria)),
      style = "bootstrap"))

    # partidos --------------------------------------------------------------

    games_data <- shiny::reactive(elegidas(gamesdf))

    output$games_data_table <- DT::renderDataTable({

      partidas <- dplyr::arrange(games_data(), dplyr::desc(fecha_hora))

      # solo la columna comentario (ya escapada por format_comment) se muestra como
      # HTML. Se suma 1 porque DT cuenta los nombres de fila como la primera columna.
      columna_html <- match("comentario", names(partidas)) + 1

      DT::datatable(partidas, escape = -columna_html, style = "bootstrap")

    })

  }
}
