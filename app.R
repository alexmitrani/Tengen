# Punto de entrada para publicar la aplicación desde el IDE (Posit Connect Cloud).
# Carga el paquete desde el código de esta carpeta, así que no hace falta
# instalarlo en el servidor. Para usar la aplicación con el paquete instalado:
# Tengen::run_app()
pkgload::load_all(".", export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
run_app()
