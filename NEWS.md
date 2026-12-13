# Tengen 0.4.2

- Cuando un torneo no indica los colores, ya no se supone que ganó blancas: se
  sortean de forma reproducible (hoja, ronda y nombres) y el comentario lo dice
  (`Colores desconocidos - asignados por sorteo reproducible.`).
- `import_tournaments()` corrige con el mismo sorteo las filas que agregó una
  importación anterior. No toca las partidas registradas por personas. Los ratings
  no cambian.
- Corregido: `import_tournaments()` podía detenerse por una falsa «descarga
  antigua», porque la Google Sheet quita las fracciones de segundo.
- Dependencia nueva: `digest`.

# Tengen 0.4.1

- El pie de la aplicación muestra la versión y su fecha.

# Tengen 0.4.0

- Funciones nuevas: `find_duplicate_games()` lista las partidas de torneo que pueden
  estar ya en la planilla (las decisiones se guardan en `config/duplicates.csv`) y
  `summarize_update()` resume cada actualización y marca los cambios inusuales.
- `config/tournaments.csv` (opcional) indica libros, hojas, títulos y fechas.
- Se leen tablas sin título ni pie de OpenGotha, con columnas `Nombre` y
  `Apellido`; las hojas vacías se omiten.
- `tournaments_file` acepta varios libros, en `data/`, en otra carpeta de los datos
  o con ruta absoluta.
- Los apellidos compuestos (`de la ...`, `del ...`, `van ...`) se mantienen juntos.
- La etiqueta de un torneo solo cuenta para filas fechadas cerca de él, así que no
  se confunden las ediciones de años distintos.
- El nombre recomendado es el más completo; los nombres ya asignados se conservan.
- Una decisión que no se puede aplicar se avisa una sola vez (columna `note`).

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
