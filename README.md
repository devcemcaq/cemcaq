
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CEMCAQ

<!-- badges: start -->

[![R-CMD-check](https://github.com/devcemcaq/cemcaq/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/devcemcaq/cemcaq/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

CEMCAQ calcula y publica los índices de calidad del aire (ICA) de las
estaciones de monitoreo de Querétaro. A partir de un `data.frame` de
mediciones de contaminantes, limpia los datos, calcula el índice de cada
parámetro, lo asigna a una categoría de riesgo y arma la estructura del
reporte (horario o diario) lista para publicarse en el sitio web.

## Installation

You can install the development version of CEMCAQ from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("devcemcaq/cemcaq")
```

## Example

Las tablas de configuración (estaciones, parámetros, intervalos,
categorías, etc.) se incluyen en el paquete bajo `inst/extdata`. El
paquete también trae un conjunto de mediciones de ejemplo
(`DatosCompletos.csv`) con una columna `Date_Time` y columnas
`<ESTACION>_<PARAMETRO>` (p. ej. `CAP_PM25`), que normalmente se extraen
de la base de datos institucional.

``` r
library(CEMCAQ)

read_ext <- function(f) read.csv(system.file("extdata", f, package = "CEMCAQ"))

control         <- read_ext("control.csv")
limits          <- read_ext("limits.csv")
intervals       <- read_ext("intervals.csv")
locations       <- read_ext("locations.csv")
parameters      <- read_ext("parameters.csv")
categories      <- read_ext("categories.csv")
indexes         <- read_ext("indexes.csv")
recommendations <- read_ext("recommendations.csv")

measurements_data <- read_ext("DatosCompletos.csv")

report <- generate_hourly_air_quality_index_report(
  date_time = as.POSIXct("2024-03-22 12:00:00"),
  measurements_data, control, limits, intervals,
  locations, parameters, categories, indexes, recommendations
)

# Índice de O3 calculado en cada estación para esa hora
sapply(report$Results$O3, function(x) x$Index)
#>   CAP   COR   EPG   FEO   JOV   SJR 
#> 0.057 0.039 0.044 0.053 0.037    NA

# Aplanar el reporte a un data.frame listo para publicar
frame <- convert_report_to_data_frame(report)
dim(frame)
#> [1] 6 7
```

Para el reporte diario se usa
`generate_daily_air_quality_index_report()` con las mismas tablas,
cargando `indexes_daily.csv` como `indexes`.

Recuerda volver a renderizar `README.Rmd` para mantener `README.md`
actualizado; `devtools::build_readme()` es útil para ello.
