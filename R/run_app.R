# Lanzar la aplicacion.

#' Aplicación web del Club Tengen de Go
#'
#' Descarga las partidas de la Google Sheet, calcula los ratings y construye la
#' aplicación. Los datos se cargan una vez, al llamar la función.
#'
#' @param sheet_url enlace a la Google Sheet. Por defecto, la variable de entorno
#'   `TENGEN_SHEET_URL`. El enlace es privado: no escribirlo en el repositorio.
#' @param name_fixes correcciones de nombres: un data frame con las columnas
#'   `variant` y `canonical`. Por defecto se leen de la variable de entorno
#'   `TENGEN_NAME_FIXES` (`"variante=nombre;variante=nombre"`), vacía si no
#'   existe.
#' @return un objeto de [shiny::shinyApp()]. Al imprimirlo en la consola, la
#'   aplicación se ejecuta.
#' @examples
#' \dontrun{
#' run_app()
#' }
#' @export
run_app <- function(sheet_url = Sys.getenv("TENGEN_SHEET_URL"),
                    name_fixes = parse_name_fixes(Sys.getenv("TENGEN_NAME_FIXES"))) {
  thematic::thematic_shiny(font = "auto")
  shiny::addResourcePath("tengen", system.file("app", "www", package = "Tengen"))
  data <- load_app_data(sheet_url, name_fixes)
  shiny::shinyApp(ui = app_ui(data), server = app_server(data))
}
