# Tengen 0.3.2

- Corregido: dos jugadores podían quedar con el mismo `player_id` cuando una unión
  anterior de nombres dejaba de reproducirse; si uno estaba excluido, se quitaban
  las partidas de ambos. Ahora las uniones anteriores se conservan.
- Columna nueva `distinct_from` en la hoja `decisions`, para indicar que dos nombres
  son personas distintas (también sirve para deshacer una unión).
- Corregida la falsa alarma de "descarga antigua" por diferencias de fracciones de
  segundo.
- Una celda `0=` ya no detiene la lectura de un torneo.

# Tengen 0.3.1

- El gráfico aplica el mismo rango mínimo (30 kyu) que la tabla. Antes fallaba
  al elegir a una persona con algún rating negativo.

# Tengen 0.3.0

- El proyecto es ahora un paquete de R. La aplicación se ejecuta con `run_app()`;
  `app.R` solo se usa para publicarla.
- Los scripts de importación pasan a ser funciones: `update_player_index()` y
  `import_tournaments()`. Trabajan sobre una carpeta de datos separada (el
  repositorio privado `Tengen-Go`) con el mismo formato de archivos.
- Función nueva `report_new_players()`.
- Las correcciones de nombres salen del código: `config/name_fixes.csv` en la
  carpeta de datos y, en la aplicación, la variable opcional `TENGEN_NAME_FIXES`.
- Se acepta la copia de la planilla con el nombre en inglés o en español.
- Todas las funciones tienen documentación; el README es la viñeta del paquete.

# Tengen 0.2.1

- El enlace a la Google Sheet se lee de `TENGEN_SHEET_URL`.
- Los comentarios se escapan antes de mostrarse, y los nombres en el gráfico.
- Las partidas con la misma fecha y hora ya no se mezclan.
- Las partidas de una persona contra sí misma no se muestran ni se calculan.
- Se eliminó Google Analytics.
