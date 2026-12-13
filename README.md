# Tengen

[Aplicación web](https://clubtengen-tengen-app.share.connect.posit.cloud/) para presentar de una manera interactiva los datos de las partidas del [Club Tengen de Go](https://online-go.com/group/615).

`Tengen` es un paquete de R que contiene esa aplicación y las funciones para agregar los resultados de los torneos a los datos de partidas.

El trabajo está separado en dos repositorios:

| Repositorio | Visibilidad | Contenido |
|---|---|---|
| `Tengen` (este) | público | el paquete: código, aplicación, pruebas y documentación. No tiene datos. |
| `Tengen-Go` | privado | los datos (`data/`), los resultados (`outputs/`) y las correcciones de nombres (`config/`). Se trabaja en él usando el paquete. |

# Instalación

```r
# install.packages("remotes")
remotes::install_github("alexmitrani/Tengen", build_vignettes = TRUE)
```

Con `build_vignettes = TRUE` (necesita `knitr`, `rmarkdown` y pandoc) este documento queda disponible en `vignette("tengen", package = "Tengen")`. La ayuda de cada función está en `?run_app`, `?import_tournaments`, etc. Mientras se modifica el paquete, en vez de instalarlo se puede cargar desde el código con `devtools::load_all("ruta/a/Tengen")`.

# La aplicación

Con el paquete instalado y la variable `TENGEN_SHEET_URL` definida (ver [Configuración y publicación](#configuración-y-publicación)), la aplicación se ejecuta con `Tengen::run_app()`.

## Personas

Se puede seleccionar una o más personas para filtrar y enfocar los contenidos mostrados. Si no se selecciona a nadie se mostrarán todos los datos.

## Ratings

### Metodología

Los ratings se calculan con la metodología Glicko-2 [@glickman2001] utilizando el paquete R PlayerRatings [@stephenson2020]. 

Cada persona nueva al sistema se inicializa con rating de 1500, desviación 350 y volatilidad 0.06.  

Los ratings se transforman en rangos mediante la fórmula:

rango = log(rating/const_a)\*const_c + const_d

donde: 

const_a = 525

const_c = 23.15

const_d = -30

Los valores de las constantes y los valores iniciales se escogieron para comparabilidad con el sistema de rating OGS [@online-go.com2023]. El valor de const_d se ajustó considerando que rating 1918 sea rango 0 al igual que en OGS. Rangos mayores o iguales a 0 (rating 1918) se consideran dan, menores kyu. Se debe sumar 1 a los rangos positivos para obtener el rango dan - por ejemplo un rango de 0.5 se considera 1.5 dan. Se considera un rango mínimo de -30 (30 kyu), tanto en la tabla como en el gráfico; también se aplica a los ratings negativos, para los que la fórmula no está definida.

El handicap se considera como una modificación del rating y se mide en las mismas unidades que el rating [@glickman2001].

Se puede calcular el valor de 1 unidad de rango en unidades del rating así:

rango1 = log(rating1/const_a)\*const_c + const_d

rango2 = log(rating2/const_a)\*const_c + const_d

(rango1 - rango2) = const_c\*log(rating1/rating2)

Cuando rango1 - rango2 = 1:

rating1 = exp(1/const_c)\*rating2

rating1 - rating2 = exp(1/const_c)\*rating2 - rating2

rating1 - rating2 = rating2\*(exp(1/const_c)-1)

Cuando rating2 = 1500 y rango1 - rango2 = 1, rating1 - rating2 = 66.21465

rating_por_unidad_handicap = 66.21465

El cálculo de rating se considera los siguientes factores de equivalencia entre las piedras handicap en los distintos tamaños de tablero [@alemitrani2023]:

handicap_factor_9x9 = 4

handicap_factor_13x13 = (16/9)

handicap_factor_19x19 = 1

El handicap entra en el cálculo del rating en unidades de rating:

handicap_rating = handicap\*handicap_factor\*rating_por_unidad_handicap

### Gráfico

Se muestra la evolución del rango de cada persona, con el rango en el eje-y y la fecha en el eje-x. Si no se especifican personas, se muestran las líneas de las 10 personas con más partidos registrados.

### Tabla de datos

Se muestra para cada persona el rango, el rating, la desviación del rating (indica el nivel de incertidumbre), y sus cantidades de partidas, victorias y derrotas.

## Resumen

Resumen de las partidas por persona, oponente, tamaño del tablero y handicap. Muestra los totales de partidas y victorias. Incluye también la tasa de victorias que es el total de victorias dividido por el total de partidas correspondiente.

## Partidas

Se muestran los datos detallados de todas las partidas, en orden descendiente de fecha/hora - los casos más recientes arriba. Hay una fila por persona-partida, es decir dos filas por partida.

Cada fila de la Google Sheet es una partida distinta, aunque dos filas tengan la misma fecha y hora (función `add_opponents()`).

Las filas con la misma persona jugando con negras y con blancas son errores de ingreso: la aplicación las quita de todos sus datos (rating, gráfico, resumen, partidas y cantidad de partidas del encabezado; función `remove_self_games()`). Siguen en la Google Sheet, donde se pueden corregir.

En la columna de comentarios, si el comentario comienza con una dirección web (`http://` o `https://`), esa dirección se muestra como un enlace. Todo el resto del texto se muestra tal como se escribió: el código HTML no se interpreta (función `format_comment()`).

# Configuración y publicación

## Enlace a la Google Sheet

La aplicación lee las partidas directamente de la Google Sheet cuando se inicia, así que los resultados nuevos se reflejan sin pasos manuales. El enlace se lee de la variable de entorno `TENGEN_SHEET_URL`. Si la variable falta, la aplicación se detiene con un mensaje.

**El enlace es privado.** La Sheet contiene los correos de quienes registran resultados y cualquiera que tenga el enlace puede leerla. Este repositorio es público: **nunca** escribir el enlace en el código, la documentación, las pruebas ni en los issues.

- **En el computador:** crear un archivo `.Renviron` en la carpeta desde la que se ejecuta la aplicación (p. ej. la del repositorio `Tengen`) con la línea `TENGEN_SHEET_URL=<enlace>` y reiniciar la sesión de R. Git ignora este archivo.
- **En Posit Connect Cloud:** definir `TENGEN_SHEET_URL` como variable secreta en la configuración de la aplicación.

La Sheet se comparte como «cualquier persona con el enlace: lector», porque la aplicación la lee sin iniciar sesión. Debe mantener las ocho columnas en el mismo orden (la segunda es `Email address`) en una hoja llamada `Form responses 1`.

## Correcciones de nombres en la aplicación

Si la Google Sheet todavía tiene alguna forma antigua de un nombre, la aplicación la reemplaza usando la variable de entorno opcional `TENGEN_NAME_FIXES`, con el formato `variante=nombre;variante=nombre`. Solo reemplaza nombres idénticos a la variante. Como contiene nombres de personas, se define en `.Renviron` o como variable secreta en Posit Connect Cloud, nunca en el repositorio. Después de consolidar los datos (ver más abajo) normalmente no hace falta.

## Publicación

La aplicación se publica en Posit Connect Cloud desde el IDE, usando el mismo contenido para que la dirección no cambie. El archivo `app.R` de la raíz existe solo para esto: carga el paquete desde el código publicado y llama a `run_app()`, así que no hace falta subir los cambios a GitHub ni instalar el paquete antes de publicar.

Posit Publisher (Positron) publica solo los archivos de la lista `files` en `.posit/publish/Tengen-G2OQ.toml`. Debe incluir `app.R`, `DESCRIPTION`, `NAMESPACE`, `R/` e `inst/`. Si se publica con `rsconnect` (RStudio), el archivo `.rscignore` excluye lo que **no se debe publicar**: `.Renviron`, `.RData`, `CLAUDE.md`, `data/`, `notes/` y `outputs/`.

### Cómo cambiar el enlace de la Google Sheet

El enlace de una Google Sheet no se puede cambiar: se necesita un archivo nuevo.

1. En el mismo Google Form, cambiar el destino de las respuestas a una planilla nueva. Mantener activada la recolección de correos.
2. Copiar a la planilla nueva **todos los datos actuales** de la anterior, incluidos los correos. No basta con volver a vincular el formulario: se perderían las correcciones manuales y las filas pegadas a mano.
3. Revisar las columnas y el nombre de la hoja, compartirla como se indica arriba, enviar una respuesta de prueba, comprobar que llega con su correo, borrarla y comparar la cantidad de filas con la planilla anterior.
4. Definir `TENGEN_SHEET_URL` en Posit Connect Cloud, publicar y comprobar que la aplicación muestra los datos y un resultado nuevo.
5. Solo entonces dejar la planilla anterior como **Restringida** y comprobar, sin iniciar sesión, que el enlace antiguo ya no funciona.
6. Revisar que «cualquier persona con el enlace» no pueda editar ninguna de las dos planillas y que solo personas de confianza puedan editar el formulario.

# Trabajo con los datos

Las funciones trabajan sobre una carpeta de datos (el repositorio privado `Tengen-Go`) con esta estructura:

```
Tengen-Go/
  config/name_fixes.csv     correcciones de nombres
  config/tournaments.csv    libros, hojas, títulos y fechas de los torneos (opcional)
  config/duplicates.csv     decisiones sobre partidas ya registradas (opcional)
  data/                     archivos de entrada (solo lectura)
  outputs/                  archivos que escriben las funciones
```

Su primer argumento, `root`, es la ruta de esa carpeta; por defecto es la carpeta de trabajo. La versión del paquete es la del archivo `DESCRIPTION` (`packageVersion("Tengen")`).

### Formato esperado de los torneos

Uno o más libros de Excel con **una hoja por torneo**. En cada hoja: una fila de encabezado cuya primera celda es `Num`, con las columnas de nombres y `R 1`, `R 2`, ...; y una fila por jugador. Los nombres van en `Name` (`APELLIDO NOMBRE`, como los escribe OpenGotha) o en dos columnas, `Nombre` y `Apellido`, que tienen prioridad. Cada celda de resultado es `N+` (ganó contra el jugador N) o `N-` (perdió), con `/b0` o `/w0` opcional (jugó con negras o blancas; el número es el handicap). `0+`, `0-` y `0=` (ronda sin partida) se ignoran. Si no se conoce el color, se sortea (ver «Colores desconocidos»). El tamaño del tablero se toma del nombre de la hoja o del título (`9x9`, `13x13`, `19x19`); si no aparece se asume 19 x 19.

OpenGotha escribe además el título en la celda A1 y, debajo de la tabla, una celda que empieza con `OpenGotha` con la fecha **justo debajo** (p. ej. `24/01/2026 18:32:00`). Esa fecha puede ser la de exportación, o faltar: se puede indicar la correcta en `config/tournaments.csv`. Las hojas vacías se omiten con un aviso.

### Configuración de los torneos

`config/tournaments.csv` es opcional, con las columnas `file` (nombre del libro), `sheet`, `title` y `date` (`aaaa-mm-dd`); solo `sheet` es obligatoria. `title` y `date` mandan sobre lo que diga la hoja. De un libro que figura en `file` se leen **solo** las hojas listadas. Sin el argumento `tournaments_file`, las funciones usan los libros de la columna `file` y, si no hay, `Torneos CMM 2026.xlsx`. Un libro se indica con su ruta absoluta, o relativa a `data/` o a la carpeta de los datos.

### Partidas ya registradas

Una partida de torneo no se agrega si la planilla tiene una del mismo par de personas y ganador el mismo día, o con la etiqueta `Torneo <título> R<n>` en una fila fechada entre 90 días antes y 300 días después del torneo. Las que se ingresaron otro día y sin etiqueta se buscan con `find_duplicate_games()`, que escribe `outputs/posibles_duplicados.csv`. La decisión se anota en `config/duplicates.csv`, con las columnas `sheet`, `round`, `player1`, `player2` (como en el listado), `existing_date` (`aaaa-mm-dd`) y `decision`: `duplicate` (ya registrada; es el valor por defecto) o `distinct` (es otra partida).

### Colores desconocidos

Cuando la tabla no indica los colores, el color no puede depender del resultado. Se sortea de forma reproducible: la hoja, la ronda y los dos nombres recomendados (sin tildes ni mayúsculas) determinan quién juega con blancas, así que repetir la importación da el mismo resultado. El comentario queda como `Torneo <título> R<n>. Colores desconocidos - asignados por sorteo reproducible.`; **en cualquier análisis por color hay que excluir esas partidas**. Sin handicap, el color no afecta los ratings.

Si la planilla tiene filas agregadas por una importación anterior (sin correo, a las 12 h y con el comentario exacto `Torneo <título> R<n>`), `import_tournaments()` les aplica el mismo sorteo. Las partidas registradas por personas no se tocan. Una fila ya anotada no se vuelve a sortear, aunque después cambie un nombre.

### Correcciones de nombres

`config/name_fixes.csv` es un CSV en UTF-8 con las columnas `variant` (el nombre tal como aparece) y `canonical` (el nombre que corresponde), una fila por corrección. Es obligatorio: si no hay correcciones, debe tener solo el encabezado.

### Procedimiento

1. Dejar los archivos en `data/`: la copia en Excel de la Google Sheet y los libros de torneos. La copia de la planilla puede tener el nombre en inglés (`Club Tengen de Go - Registro de Partidas (Responses).xlsx`) o en español (`... (Respuestas).xlsx`). Si están las dos, la función se detiene: dejar solo la vigente o indicar cuál usar con `ratings_file`. Los libros de torneos se indican en `config/tournaments.csv` o con `tournaments_file`.
2. **Construir el índice de jugadores:** `update_player_index()`. Crea/actualiza `outputs/player_index.xlsx` con las hojas:
   - `index`: un jugador por fila (solo jugadores incluidos, ver la regla de los dos nombres), con `player_id` estable (P001...), los nombres usados en las partidas (`ratings_names`), los nombres en los torneos (`tournament_names`), el `recommended_name` (formato NOMBRE APELLIDO), el estado (`ratings_only`, `tournament_only`, `linked`) `needs_review`, `needs_surname` y las cantidades de partidas (`n_games_ratings`, `n_games_tournament` = partidas de torneo que todavía no están en las partidas, `n_games_total`).
   - `excluded`: jugadores excluidos por la regla de los dos nombres (ver abajo), con su `player_id` y cantidad de partidas.
   - `decisions`: jugadores de torneos que podrían ser alguien ya existente, con `suggested_matches` y `suggested_match_player_id` (los `player_id` de los jugadores sugeridos, separados por `;`). **Si son la misma persona, copiar ese `player_id` (o escribir el nombre) del otro jugador en `merge_into`** y volver a ejecutar la función. **Si son personas distintas, copiar el `player_id` del otro en `distinct_from`** (varios separados por `;`): la sugerencia no vuelve a aparecer.
   - `renames`: para cambiar el nombre recomendado de un jugador (por ejemplo, agregar el apellido o las tildes), escribir `new_name` en formato NOMBRE APELLIDO en la fila del jugador y volver a ejecutar la función. Se agrega automáticamente una fila vacía para cada jugador cuyo nombre recomendado tiene una sola palabra (columna `needs_surname` de `index`), ordenados por cantidad de partidas (`n_games_total`); las filas se conservan al volver a ejecutar. Un cambio de nombre **no une** jugadores.
   - **Dos filas para la misma persona:** si el mismo jugador aparece con dos `player_id`, agregar una fila en `decisions` con `source` (`ratings` o `tournament`, según dónde aparece el nombre), `name_variant` (uno de sus nombres) y en `merge_into` el `player_id` del otro. Se conserva el `player_id` menor. Orden recomendado: primero unir duplicados (`decisions`), después poner apellidos (`renames`), después ejecutar `import_tournaments()`, que advierte si hay nombres recomendados sin apellido o dos `player_id` con el mismo nombre.
   - `lookup`: tabla nombre → `player_id` (con la columna `excluded`) que usa `import_tournaments()` (no editar).
3. **Regla de fusión:** solo se unen automáticamente nombres idénticos salvo tildes/mayúsculas/espacios (Ines = Inés) y las correcciones de `config/name_fixes.csv`. Nombres parecidos (p. ej. Dani y Daniel Quiroga) **no** se unen sin una decisión explícita. Una vez unidos, siguen unidos en las ejecuciones siguientes aunque se borre la decisión o corrección que los unió; para separarlos, agregar en `decisions` una fila con ese nombre (`source`, `name_variant`) y en `distinct_from` el `player_id` del que no es. Los nombres de la columna `Name` se convierten a NOMBRE APELLIDO tomando la primera palabra como apellido, junto con las que siguen si es una partícula (`de`, `del`, `la`, `van`, `san`, ...); revisar los demás apellidos compuestos en `renames`.
   - **Nombre recomendado:** al unir nombres se usa la forma más completa (más palabras; luego más tildes; luego la del torneo). El nombre que una persona ya tiene se conserva, salvo que se le una uno nuevo más completo; para cambiarlo, usar `renames`.
   - Una decisión que no se puede aplicar se anota en la columna `note` de `decisions` y se avisa solo la primera vez.
4. **Revisar duplicados:** `find_duplicate_games()` (ver «Partidas ya registradas»).
5. **Agregar los torneos:** `import_tournaments()`. Si quedan jugadores de torneos con coincidencias posibles sin resolver, se detiene y los lista (con `allow_unresolved = TRUE` se tratan como personas distintas). La función:
   - reemplaza los nombres de las partidas por el nombre recomendado;
   - detecta duplicados: una partida de torneo ya registrada (mismo par de personas y mismo ganador, con el comentario `Torneo <título> R<n>` o en el mismo día) no se agrega;
   - registra como `conflict` (y no agrega) las partidas del mismo torneo con distinto ganador;
   - agrega las partidas nuevas con fecha del torneo, hora desde las 12:00:00 (única para cada partida) y comentario `Torneo <título> R<n>`;
   - sortea los colores que faltan (ver «Colores desconocidos»).
6. **Resultados** en `outputs/`: `Club Tengen de Go - Registro de Partidas (Responses).xlsx` (misma hoja y columnas que la Google Sheet; reemplazar los datos de la Google Sheet con este contenido) y `tournament_import_report.csv` (estado de cada partida de torneo: `new`, `duplicate`, `conflict`, `excluded`). Revisar el reporte antes de reemplazar los datos. El archivo de salida tiene siempre ese nombre.
7. **Resumen:** `summarize_update()` escribe `outputs/AAAAMMDDHHMM_resumen_actualizacion.xlsx` con las partidas por torneo, las personas nuevas y el rating, grado y posición antes y después. Marca los cambios según `z` = cambio de rating / desviación anterior (hasta 1, `normal`; hasta 2, `notable`; más, `inusual`) y los cambios de grado.
8. Para un torneo futuro: agregar su hoja al libro de torneos (y a `config/tournaments.csv`, si ese libro figura ahí) y repetir los pasos 1 a 7. Los `player_id` y las decisiones anteriores se conservan. Si después de reemplazar la Google Sheet se vuelve a ejecutar, no se agregan partidas duplicadas.

Ejemplo, con la carpeta de trabajo en `Tengen-Go`:

```r
library(Tengen)
update_player_index()
# revisar outputs/player_index.xlsx; repetir hasta que no queden pendientes
find_duplicate_games()
# anotar las decisiones en config/duplicates.csv
import_tournaments()
summarize_update()
```

### Personas nuevas

No hay un formulario aparte: las personas nuevas se registran con sus partidas en el formulario habitual.

1. Al registrar la partida, escribir **nombre y apellido**. Texto sugerido para la ayuda de las preguntas de nombres en el formulario: «Escribe nombre y apellido (p. ej. Ana Pérez). Si la persona ya está en la aplicación, escríbelo igual que ahí.»
2. De vez en cuando, descargar la planilla a `data/` y ejecutar `report_new_players()`. No escribe ningún archivo; muestra los nombres que no están en el índice (`not_in_index`, con `same_as` si se unirán solos con un jugador existente), los que no tienen apellido (`one_word`) y los excluidos (`excluded`).
3. Para formalizarlos, ejecutar `update_player_index()` y usar las hojas `decisions` (unir con una persona existente) y `renames` (agregar el apellido).

### Regla de los dos nombres (jugadores excluidos)

Todas las personas del índice y de los datos de rating deben tener **al menos dos nombres** (nombre y apellido). Un jugador cuyo nombre recomendado tiene una sola palabra y que tiene **menos de 5 partidas** (cuenta las partidas de la planilla más las partidas de torneo nuevas) se **excluye**:

- `update_player_index()` lo saca de la hoja `index` y lo lista en la hoja `excluded`; en `lookup` queda con `excluded = TRUE` para que su `player_id` no cambie.
- `import_tournaments()` quita de los datos de salida **todas las partidas en que participe** (históricas y de torneo; ambos jugadores tienen que estar en el sistema). Las filas históricas se guardan, con sus nombres originales, en `outputs/excluded_games.xlsx` (mismo formato que la hoja de partidas); las partidas de torneo excluidas aparecen con estado `excluded` en `tournament_import_report.csv`.
- La regla se evalúa en cada ejecución. **Para recuperar a un jugador**: agregar su apellido en `renames` (fila con su `player_id`, que figura en la hoja `excluded`; si no hay fila, agregarla a mano) y volver a ejecutar las dos funciones; o esperar a que llegue a 5 partidas. Sus partidas vuelven a los datos porque ambas funciones leen también `excluded_games.xlsx` además de la planilla (si ambas tienen una fila con el mismo `Timestamp`, vale la de la planilla).
- Los jugadores con una sola palabra pero 5 o más partidas permanecen (con aviso `needs_surname`): ponerles apellido en `renames`.

La regla se aplica a los datos consolidados, no directamente en la aplicación.

### Flujo de trabajo y consolidación de los datos

1. Descargar la Google Sheet a `data/` (copia de solo lectura). **Antes de subir nada**, guardar una copia con fecha (p. ej. `... 20261124 pre-consolidacion.xlsx`) y, en Google Sheets, nombrar la versión actual en *Archivo > Historial de versiones* ("pre-consolidación").
2. `update_player_index()`; revisar `decisions`, `renames` y `excluded`; repetir hasta que no queden pendientes (primero unir duplicados, después poner apellidos).
3. `find_duplicate_games()` e `import_tournaments()`; revisar `tournament_import_report.csv` y `consolidation_log.csv` (una línea por ejecución: filas de entrada, de salida, excluidas y agregadas).
4. Reemplazar los datos de la Google Sheet con `outputs/Club Tengen de Go - Registro de Partidas (Responses).xlsx`. Desde ese momento la Sheet es la fuente primaria: ya contiene los nombres recomendados y las partidas de torneo. Los nuevos torneos se agregan con las mismas funciones: los ya incorporados se detectan como `duplicate`, y los `player_id` se mantienen porque el índice reconoce también los nombres recomendados.
5. **Cómo evitar que se pisen datos viejos:**
   - `import_tournaments()` **se detiene sin escribir nada** si el archivo de salida anterior tiene filas (que no sean de torneos) que no están en los datos de entrada, por ejemplo si se descargó por error una versión vieja de la Sheet. `force = TRUE` lo omite.
   - No subir nunca a la Sheet una descarga vieja ni el contenido de una carpeta `outputs/` antigua.
   - **No borrar** `outputs/player_index.xlsx` (ids, decisiones y cambios de nombre) ni `outputs/excluded_games.xlsx` (únicas copias, fuera de la Sheet, de las partidas excluidas). Conviene guardarlos junto con la copia previa a la consolidación.

### Problemas frecuentes

- *tournament date not found*: la hoja no tiene la fecha bajo la celda `OpenGotha`; indicarla en `config/tournaments.csv`.
- *Unrecognised result cell*: hay una celda con un formato no previsto (p. ej. un empate `=` contra un jugador; no está soportado. `0=` es una ronda sin partida).
- *Tournament names missing from the player index*: ejecutar de nuevo `update_player_index()`.
- *No se encontró el archivo de correcciones de nombres*: revisar el argumento `root` y que exista `config/name_fixes.csv`.
- Advertencias de «inconsistent results» o «no reciprocal cell»: los resultados de los dos jugadores no coinciden; revisar la hoja.

# Desarrollo

El código está en `R/` (documentado con roxygen2), los archivos estáticos de la aplicación en `inst/app/` y las pruebas en `tests/testthat/`. Las pruebas usan solo datos inventados. En la carpeta del repositorio:

```r
devtools::document()   # actualiza man/ y NAMESPACE
devtools::test()
devtools::check()
```

La versión y su fecha (campos `Version` y `Date`, que la aplicación muestra al pie) se cambian solo en `DESCRIPTION`; los cambios se anotan en `NEWS.md`. **No incluir en este repositorio** datos, nombres de personas del club ni el enlace a la Google Sheet.

# Referencias

alemitrani, gennan, flovo, and Atorrante. 2023. "Ranking and Handicaps." <https://web.archive.org/web/20231014034254/https://forums.online-go.com/t/ranking-and-handicaps/17739/26?u=alemitrani>.

Glickman, Mark E. 2001. "Dynamic Paired Comparison Models with Stochastic Variances." *Journal of Applied Statistics* 28 (6): 673--89. <https://doi.org/10.1080/02664760120059219>.

Online-Go.com. 2023. *Rank_utils.ts*. <https://github.com/online-go/online-go.com/blob/2e9ccea12b16fefeba8fb86e0312875964e16857/src/lib/rank_utils.ts#L50C1-L51C17>.

Stephenson, Alec, and Jeff Sonas. 2020. *PlayerRatings: Dynamic Updating Methods for Player Ratings Estimation*. <https://cran.r-project.org/web/packages/PlayerRatings/index.html>.
