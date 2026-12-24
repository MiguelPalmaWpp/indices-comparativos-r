# Índices comparativos

App Shiny para comparar hasta cuatro periodos de libros *Indices Calculation*, configurar reportes por canal y exportar tablas, gráficas y datos. Los nombres de los periodos provienen de `Quarter` y su orden lo elige el analista. Los canales, cortes y métricas de las vistas nuevas se detectan en cada libro cargado.

- [Guía de uso y despliegue](LEEME.md)
- Ejecutar localmente: `source("iniciar_app.R")`
- Actualizar el manifiesto de Posit Connect: `source("actualizar_manifest.R")`
- Verificar el paquete: `source("verificar_despliegue.R")`

Los Excel se suben desde la app. El repositorio no contiene datos de entrada ni corridas generadas.

## Comparativo puntual de Search

`generar_search_referencias.R` crea las vistas por Device y por Branding, Platform y Device para Q3 2025, Q2 2026 y Q3 2026. Los dos períodos históricos usan las cifras redondeadas de las capturas de referencia. Q3 2026 usa `data/Search_2026Q3_Fixed.xlsx`, una copia local de *Indices Calculation Update20 - Only Search_Fixed.xlsx*.

Desde el proyecto, ejecute `source("generar_search_referencias.R")`. Los PNG y CSV se guardan en `outputs/search_referencias_<timestamp>/paid_search/`; la misma carpeta de corrida incluye un ZIP, `NOTAS.txt` y `fuentes_y_colores.csv`.
