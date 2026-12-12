# Interfaz de la aplicacion.

#' Tema visual de la aplicación
#'
#' @return un tema de [bslib::bs_theme()].
#' @keywords internal
app_theme <- function() {
  bslib::bs_theme(bootswatch = "darkly",
                  base_font = bslib::font_google("Inconsolata"),
                  version = 5)
}

#' Versión de la aplicación
#'
#' La versión se define solo en el archivo `DESCRIPTION`.
#'
#' @return la versión, como texto.
#' @keywords internal
app_version <- function() {
  unname(read.dcf(system.file("DESCRIPTION", package = "Tengen"), fields = "Version")[1, 1])
}

#' Fecha de la versión de la aplicación
#'
#' Se define en el campo `Date` del archivo `DESCRIPTION`, junto a la versión.
#'
#' @return la fecha, como texto `aaaa-mm-dd`.
#' @keywords internal
app_date <- function() {
  unname(read.dcf(system.file("DESCRIPTION", package = "Tengen"), fields = "Date")[1, 1])
}

#' Interfaz de usuario
#'
#' @param data datos de la aplicación, como los de [load_app_data()].
#' @param theme tema visual.
#' @return la interfaz de la aplicación.
#' @keywords internal
app_ui <- function(data, theme = app_theme()) {

  tabla <- function(id) {
    shiny::fluidPage(shiny::fluidRow(shiny::tags$br(), shiny::column(12, DT::dataTableOutput(id))))
  }

  shiny::fluidPage(

    theme = theme,

    shiny::tags$style(type = "text/css", "html, body {width:100%; height:100%}"),

    shiny::tags$div(
      shiny::tags$br(),
      shiny::tags$a(href = "https://online-go.com/group/615", target = "_blank", "Club Tengen de Go"),
      shiny::tags$br(),
      shiny::tags$br(),
      shiny::img(src = "tengen/tengen.png", height = 114, width = 344),
      shiny::tags$br(),
      shiny::tags$br()
    ),

    shiny::mainPanel(

      shiny::tags$div(
        shiny::textOutput("numero_partidos", inline = TRUE), " partidos, ",
        shiny::textOutput("numero_personas", inline = TRUE), " personas, actualizado ",
        shiny::textOutput("date_time_update", inline = TRUE), "."
      ),

      shiny::tags$br(),

      shiny::fluidRow(
        shiny::column(12,
                      shiny::selectizeInput("persona_Input_games", "personas:",
                                            sort(unique(data$gamesdf$persona)),
                                            selected = NULL, multiple = TRUE))
      ),

      shiny::tabsetPanel(
        type = "tabs",

        shiny::tabPanel(
          "rating",
          shiny::tags$br(),
          shiny::fluidPage(
            shiny::fluidRow(shiny::column(12, plotly::plotlyOutput("history_plot"))),
            shiny::hr(),
            shiny::fluidRow(shiny::tags$br(),
                            shiny::column(12, DT::dataTableOutput("rating_data_table")))
          )
        ),

        shiny::tabPanel("resumen", shiny::tags$br(), tabla("resumen_data_table")),

        shiny::tabPanel("partidos", shiny::tags$br(), tabla("games_data_table"))
      )
    ),

    shiny::tags$div(
      shiny::tags$br(),
      shiny::tags$a(href = "https://github.com/alexmitrani/Tengen", "Tengen-app GitHub"),
      shiny::tags$br(),
      paste0("Versi\u00f3n ", app_version(), ", del ", app_date(), "."),
      shiny::tags$br()
    )

  )
}
