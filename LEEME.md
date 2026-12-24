# Índices comparativos en R

El proyecto lee los libros *Indices Calculation* que subes a la app y genera tablas y gráficas PNG para uno a cuatro periodos. La configuración está separada por canal; las sumas de canales se definen aparte. No utiliza el RData ni el CSV.

## Cómo usarlo

1. Abre `Indices_Comparativos_R.Rproj` en RStudio. Si falta `pacman`, instálalo una vez con `install.packages("pacman")`.
2. Abre `app.R` y pulsa **Run App**, o ejecuta `source("iniciar_app.R")` desde la consola de RStudio. Todo ocurre en una sola pantalla. Sube entre uno y cuatro Excel; la app detecta los valores no vacíos de `Quarter` de cada hoja, incluidos nombres como `2026 H1`. Si un libro contiene varios periodos, usa **Agregar periodo de un archivo subido** para compararlos. El analista elige el archivo, la hoja y el periodo en cada tarjeta; el orden de las tarjetas determina el orden de la tabla y la gráfica. Luego elige el tipo de reporte, el canal, los cortes y las tres métricas. Para el color, pulsa una muestra de la paleta o usa **Otro tono**; no necesitas escribir un código hexadecimal. La tabla y la gráfica se actualizan como vista previa mientras configuras. Escribe un nombre para el reporte y pulsa **Generar** para guardarlo; **Agregar a la corrida** sirve para reunir varios reportes en una misma exportación.
3. Para repetir una corrida sin interfaz, ejecuta `source("reproducir_indices.R")`. El script usa las copias de Excel y la configuración de la última corrida guardada por la app. Puedes elegir otra indicando la ruta de su `configuracion_corrida.rds` en la variable de entorno `INDICES_CONFIG`. Ambos caminos crean una carpeta nueva como `outputs/AAAAMMDD_HHMMSS/`.

**Vista previa y reportes guardados** muestra la tabla y la grafica a ancho completo mientras configuras. Debajo de cada una hay un desplegable **¿Necesitas editar algo?**, cerrado al entrar. Abre el que corresponda para cambiar valores o categorias con doble clic, quitar una fila seleccionada o restaurar esa vista. Las ediciones de tabla y grafica son independientes: quitar una fila de una no la quita de la otra. Al generar el reporte, los cambios se aplican a los PNG y CSV exportados. El reporte guardado sigue visible con sus descargas y editores; el constructor y la seleccion de la corrida se limpian para preparar el siguiente. Pulsa **Crear el siguiente reporte** para volver al constructor. Los reportes ya guardados siguen disponibles en el selector. Los Excel de origen permanecen intactos. Los totales del reporte provienen de la tabla.

La app comienza sin reportes ni cortes seleccionados. Solo ofrece los canales y cortes que encuentra en los Excel subidos. Para combinar canales, elige **Sumar canales**, selecciona dos o mas canales y define el corte de tabla y grafica de cada uno en sus tarjetas. Los cortes compuestos se muestran como **Dos niveles: Objective + Tactic** cuando existen en el Excel. La lista de canales se limita a los que comparten la misma actividad, para que la suma sea comparable. La tabla muestra solo la categoria y suma las categorias iguales entre canales; la grafica conserva el canal para distinguirlos. **Suma de reportes** sigue disponible si ya creaste reportes individuales y quieres combinarlos. Las definiciones nuevas viven en la sesión y quedan guardadas en `configuracion_corrida.rds` al generar.

Si cualquier canal no tiene valor en la columna del corte elegido para un Q, ese aporte queda vacio. Las otras columnas de desglose no invalidan una fila que si tiene valor en el corte elegido. No se reemplaza por un total sin desglose.

La app no tiene nombres de Excel ni periodos fijos. Cada corrida guarda los archivos subidos y la selección de `Quarter` que hiciste. Las etiquetas `AAAAQn` se muestran como `Qn AAAA`; cualquier otro texto se conserva como viene del Excel. No se impone un orden cronológico.

Los canales se toman de `MainModelVariableName`. La app muestra los cortes con valores de texto y las métricas numéricas que encuentra para el canal elegido; no exige que todos los Excel tengan las mismas columnas opcionales. Una vista nueva no hereda filtros ni categorías fijas de las referencias históricas. Para calcular la tabla sí necesita `MainModelVariableName`, `Quarter`, `Cost`, `Activity` y `Split_Incremental`. Si falta una de ellas, la app muestra el error debajo de las tarjetas de periodos.
Al subir un conjunto nuevo de libros, el constructor limpia las vistas pendientes de los archivos anteriores. Los reportes ya exportados permanecen en su carpeta de corrida.

En RStudio local, los botones **Guardar** copian los PNG, CSV y ZIP directamente a la carpeta **Descargas** de este equipo, incluso en Viewer. Si un nombre ya existe, el archivo nuevo recibe una marca de tiempo. En Posit Connect, los botones **Descargar** transfieren los archivos mediante el navegador. Usa **Abrir carpeta de archivos** en Resultados para acceder a una corrida local sin volver a generarla. Las corridas locales permanecen en `outputs/`; en Connect se guardan temporalmente durante la ejecución de la app.

## Publicar desde GitHub en Posit Connect

El repositorio público contiene el código, `www/` y `manifest.json`. Los Excel subidos, `data/`, `outputs/`, el historial y las credenciales locales quedan excluidos. Para comprobar el paquete ejecuta `source("verificar_despliegue.R")`. Si cambias código o dependencias, ejecuta `source("actualizar_manifest.R")` y sube el manifiesto actualizado junto con el código.

En Posit Connect, selecciona **Publish → Import from Git**, pega la URL del repositorio, elige la rama `main` y despliega el directorio raíz. Connect leerá `manifest.json`. El servidor debe tener una versión compatible de R y acceso a los repositorios de paquetes declarados en el manifiesto. No necesitas cargar los Excel en GitHub: cada usuario los sube en la app.

## Referencias históricas de cortes

Las definiciones de `configuracion.R` sirven como catálogo técnico de canales y como referencia de las vistas anteriores. La app no las agrega automáticamente a la corrida.

| Reporte | Tabla y gráfica |
| --- | --- |
| Paid Social por Objective | `Objective` |
| Paid Social por Format | `Format` |
| Paid Social por Brand Initiative | Tabla por `Initiative`, solo Paid Social; excluye Coco Gauff |
| Paid Search por Device | `Device` |
| Paid Search por Branding_Platform_Device | `Branding_Platform_Device`, agrupado en Generic, Competitive y Brand |
| Online Video por OLV_Feature | `OLV_Feature`, orden YouTube, PreRoll, Native |
| Digital Banner por EMA y Tactic | `Objective_Tactic` (EMA corresponde a Objective), con subtotal por objetivo; excluye `Unknown` y `Lead Gen` |
| Display Banner por Initiative | Tabla por `Initiative` |
| Display Banner And Native | `Tactic` |
| OLV | `Tactic` |
| Connected TV | `Initiative` para tabla y `Objective` para gráfica |
| CTV por Tactic | `Tactic` |
| Paid Social + Influencer | `Initiative` para tabla y `Objective` para gráfica; título distinto del reporte de Paid Social solo; omite Coco Gauff y dos filas históricas de Total Influencer en la tabla |
| Paid Social + Influencer por Initiative | `Initiative` para tabla y gráfica |
| Digital por Tactic | Suma OLV + CTV, separados por canal y táctica; color verde |
| Programatic | Suma Display Banner And Native + OLV + CTV; tabla resumida por canal |
| Programmatic + Social | Tabla por iniciativa de Paid Social + Display Banner And Native + OLV + CTV; excluye Coco Gauff y CSS + Ground Shipping; usa ajustes manuales para March Madness y Masters de Q2 2026 |

En `Digital por Tactic` y `Programatic`, los porcentajes de impresiones se
calculan sobre la suma de los canales del reporte para que cada Q cierre en 100 %.
Las variantes por Initiative de Display Banner normalizan `Performance` como
`Always On`, `Css` como `CSS` y `Yahoo Dsp` como `Yahoo DSP`.
La vista por EMA quita `Unknown` y `Lead Gen` antes de calcular tabla, gráfica,
porcentajes y totales. Las demás vistas conservan `Lead Gen`. Para otra vista
por EMA, usa `excluir_unknown = TRUE`, `excluir_lead_gen = TRUE` y
`porcentaje_conjunto = TRUE` en su definición.

Para Search por `Branding_Platform_Device`, la gráfica normaliza Bing/Bing Ads y Google/Google AdWords entre libros. Muestra los cuatro dispositivos/plataformas dentro de cada grupo y calcula un ROI subtotal por grupo. Los grupos sin datos en un Q quedan vacíos. El campo `CPMs` de Search se muestra con el título **CPC**, como en la referencia.

## Configuración por canal

Cada entrada de `canales` se puede generar sola. `canal()` aporta los valores
comunes: `actividad = "Impressions"` y las barras CPM, Effectiveness y Efficiency.
Paid Search cambia la actividad y el título del coste:

```r
"Paid Search" = canal(
  variable = "Paid Search",
  carpeta = "paid_search",
  tabla = "Platform", grafica = "Platform",
  actividad = "Clicks", nombre_costo = "CPC",
  color = colores[["search"]],
  titulo = "Results by Platform for Paid Search",
  etiqueta_fila = "Platform"
)
```

Para cambiar las barras de un solo canal, agrega
`metricas_grafica = c("CPMs", "Effectiveness_index", "Efficiency_index")`
en su entrada y sustituye los campos que necesites. Para crear otra vista de
un canal existente, usa `otra_vista("OLV", tabla = "OLV_Feature", grafica = "OLV_Feature", ...)`.

- `variable`: nombre del modelo en el Excel. Consulta `catalogo_variables.csv` en la carpeta de la última ejecución.
- `carpeta`: subcarpeta donde se guardan las tablas y gráficas del canal. Las vistas de un mismo canal comparten carpeta; las combinaciones pueden tener una propia.
- `tabla` y `grafica`: columnas de desglose (*breakouts*), como `Platform`, `Initiative` u `Objective`. Consulta `catalogo_granularidades.csv` en la carpeta de la última ejecución. Un valor vacío en `grafica` omite las barras de ese canal.
- `actividad`: nombre visible de la columna `Activity` del Excel, por ejemplo Impressions o Clicks.
- `metricas_grafica`: tres campos numéricos, en el orden de los tres paneles centrales. La app ofrece los que aparecen en los Excel cargados. Los campos habituales (`Cost`, `Activity`, `Split_Incremental`, `Split_ROI`, `CPMs`, `perc_activity`, `Effectiveness_index` y `Efficiency_index`) conservan sus formatos de presentación.
- `color`: tono base del canal. El código deriva tonos claros y oscuros según la cantidad de Q elegidos. El color base también aparece en los encabezados y totales de la tabla.
- `filas` y `categorias_grafica`: orden opcional de las categorías. `nombre_fijo` permite dar un nombre común cuando un corte produce una sola fila.

Para usar una variable con filas sin desglose, escribe `tabla = "(filas)"`. El script suma solo esas filas, sin mezclar otros cortes.

## Sumar canales

Una entrada de `combinaciones` indica cuáles canales sumar. Cada miembro mantiene su propia `variable` y sus cortes de tabla y gráfica:

```r
"Paid Social + Influencer" = combinacion(
  carpeta = "paid_social_influencer",
  sumar = c("Paid Social", "Total Influencer", "Influencer"),
  titulo = "Brand Initiative Results for Paid Social",
  etiqueta_fila = "Initiative",
  color = colores[["social"]]
)
```

La tabla combinada reúne las categorías de sus miembros. El total suma inversión, actividad e ingreso incremental; el ROI total se calcula como **ingreso incremental total / inversión total**. Solo se pueden sumar canales con el mismo tipo de actividad. Si dos canales producen el mismo nombre de categoría en un Q, el script pide resolver esa coincidencia antes de sumar.

En `reportes_a_generar` puedes mezclar canales individuales y combinaciones. Por ejemplo:

```r
reportes_a_generar <- c("Paid Search", "Paid Social + Influencer")
```

`Programmatic + Social` es una combinación adicional y no cambia el reporte
`Programatic`. Une las categorías con el mismo nombre entre canales y genera
solo tabla. En Q3 2025, las iniciativas de Online Video también tienen columnas
de objetivo completas; Initiative se selecciona por su propia columna y la
exclusión de Coco Gauff se aplica después. Influencer no entra en
este reporte: el libro Q2 2026 contiene `Business Trips` bajo `Total Influencer`,
pero no identifica esa fila como March Madness. Los valores de March Madness
($773K, 115.0M, $5.7M, ROI $7.4) y Masters ($416K, 102.2M, $3.7M,
ROI $9.0) para Q2 2026 se toman de la tabla de referencia y están escritos
en `ajustes_manuales` dentro de `configuracion.R`. Son cifras redondeadas:
el total se recalcula a partir de ellas y de las demás filas del Excel.
`ajustes_manuales.csv` en la carpeta de la corrida registra estas excepciones.
La fila `Css And Ground Shipping` existe en el Excel de
Display Banner como categoría propia, no es una suma creada por el script;
se excluye de esta tabla. Las exclusiones y equivalencias de esta tabla se
editan en `excluir_categorias` y `renombrar_categorias` dentro de
`configuracion.R`.

## Colores de referencia

`colores` reúne los tonos editables: Search `#A80D3C`, Social `#0070C0`, Banner `#355723`, CTV `#8B4513` y OLV `#00A6A6`. Incluye también Digital Video `#548235`, Digital Partnerships `#F20D46` y la tabla Programmatic + Social `#414141`. Al configurar un canal nuevo, usa `color = colores[["nombre"]]` o escribe su tono hexadecimal.

## Archivos del proyecto

- `configuracion.R`: canales, combinaciones y selección inicial de reportes; no contiene rutas de Excel.
- `reproducir_indices.R`: script principal. Usa `library(pacman)`, `p_load()`, `rm(list = ls())` y `source(here(...))`.
- `app.R`: interfaz Shiny para elegir inputs, configurar vistas, previsualizar y descargar.
- `R/ui/`: secciones de la única pantalla: períodos, constructor, generación y resultados.
- `R/app_preview.R`: cálculo de la vista previa sin escribir exportaciones.
- `R/app_server.R`: controles y reactividad de la app.
- `www/styles.css` y `www/img/logo.png`: estilo y logo locales de la interfaz, basados en la app Splits.
- `R/exportar.R`: corrida compartida por la app y el script.
- `R/configurar.R`: valida las opciones y las convierte a la estructura interna de los cálculos.
- `R/equivalencias.R`: nombres históricos de Update16 y equivalencias de categorías.
- `R/datos.R`: lectura de los Excel, filtro por Q y catálogos.
- `R/calculos.R`: selección de cortes, valores por categoría y totales.
- `R/graficos.R`: dibujo de tablas y gráficas.

Cada carpeta con timestamp dentro de `outputs/` contiene copias de los Excel usados, `fuentes.csv`, `configuracion_corrida.rds`, los CSV de la ejecución y una subcarpeta por canal o combinación. Las rutas de los Excel en el RDS son relativas a la carpeta de la corrida. Por ejemplo:

```text
outputs/20261222_115436/
  indice_salidas.csv
  resumen_totales.csv
  paid_social/
  paid_search/
  connected_tv/
  olv/
  display_banner/
  digital_video/
  paid_social_influencer/
  programatic/
```

Las rutas de los PNG en `indice_salidas.csv` son relativas a la carpeta con timestamp, por ejemplo `paid_search/grafica_...png`. La consola muestra la ruta de esa carpeta al terminar. Los PNG son de alta resolución: el ancho reserva espacio según las etiquetas, los Q y los valores; la altura crece con las categorías y los grupos. En todas las tablas y gráficas, los datos ausentes y los valores que se verían como cero quedan vacíos. Esto no altera los cálculos.

Una fila de tabla o gráfica se omite si todas sus cifras quedarían vacías
después de formatear los Q elegidos. Sus valores originales siguen incluidos en
el total.

Las gráficas con siete categorías o más usan un diseño compacto: lienzo más estrecho, filas de menor altura y nombres largos partidos en dos líneas. Los cortes más pequeños mantienen el diseño amplio de la referencia. El número de filas y las métricas no se reducen.

Los libros contienen índices ya calculados. El script no vuelve a estimar el modelo de ingreso incremental. Para cada variable y Q selecciona un solo corte antes de sumar; si encuentra datos inválidos o varias filas completas para la misma categoría, se detiene para evitar un total incorrecto.

Algunas filas de los cortes detallados no tienen `CPMs`, efectividad o eficiencia calculados. La fila se conserva y la barra del índice ausente queda vacía. Cuando el coste es cero y el ingreso viene vacío, se toma ingreso cero para esa fila y el ROI se muestra vacío. Los totales siguen basados en inversión e ingreso incremental, sin sumar cortes distintos de una misma variable.
