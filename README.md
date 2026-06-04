
# BTC AED — Análisis Exploratorio de Precios de Bitcoin

Aplicación Shiny independiente para el análisis exploratorio de datos (EDA) de precios horarios de Bitcoin. Descarga datos desde [cryptodatadownload.com](https://www.cryptodatadownload.com) y los almacena localmente en RDS.

## Características

- **Descarga de datos**: Botón en el panel lateral para obtener el CSV histórico horario de Bitstamp (BTC/USD)
- **Almacenamiento local**: Los datos se guardan en `btc_aed_data.rds` y se sobreescriben en cada actualización
- **Tres pestañas de análisis**:
  - **Price Chart**: Gráfico interactivo dygraphs con selección de rango de fechas y series (OHLC/Price)
  - **EDA**: Estadísticas descriptivas, histogramas, descomposición temporal (año/mes/día/hora), volatilidad rodante, bandas de Bollinger, análisis de volumen
  - **Insights**: Hallazgos clave extraídos automáticamente de los datos
- **Exportación CSV**: Botón de descarga de los datos actuales en formato CSV

## Requisitos

### Paquetes R

```r
install.packages(c(
  "shiny", "shinydashboard", "dygraphs", "xts",
  "ggplot2", "dplyr", "lubridate", "readr", "tidyr"
))
```

Estos paquetes tienen dependencias adicionales (`zoo`, `scales`, `RColorBrewer`) que se instalan automáticamente al estar incluidas en las dependencias de `xts` y `ggplot2`.

## Ejecución

```bash
Rscript app.R
```

O desde RStudio abriendo `btc_aed.Rproj` y ejecutando el app.

## Flujo de Uso

1. La app se inicia sin datos
2. Click en **Download / Update Data** → descarga el CSV desde `https://www.cryptodatadownload.com/cdd/Bitstamp_BTCUSD_1h.csv`
3. Los datos se procesan (precio OHLC promedio, retornos) y se guardan en `btc_aed_data.rds`
4. Las tres pestañas se habilitan automáticamente con los datos cargados
5. Se puede actualizar los datos en cualquier momento con el mismo botón

## Especificaciones Técnicas

| Aspecto | Detalle |
|---|---|
| Fuente de datos | cryptodatadownload.com — Bitstamp BTC/USD hourly |
| Columnas del CSV | unix, date, symbol, open, high, low, close, VolumeBTC, VolumeUSD |
| Precio calculado | `(open + high + low + close) / 4` |
| Cache local | `btc_aed_data.rds` (se sobrescribe en cada actualización) |
| Framework UI | shinydashboard |
| Gráfico principal | dygraphs con range selector |
| Sin dependencia externa | No requiere MongoDB, API keys ni conexión a internet (excepto para descargar datos) |

## ¿Como ejecutar la aplicación?

Este programa esta disponible en línea a traves de josersosa.shinyapps.io/TestHipotesis. También se puede ejecutar localmente en Rstudio. A continuación una ejemplo de como ejecutarlo desde el repositorio de github.com:

```r
library(shiny)
shiny::runGitHub('TestHipotesis', 'josersosa')
```

Pero si desea descargarla y correrla localmente puede usar:

```r
library(shiny)
runApp('/ruta al directorio/TestHipotesis')
```

## Requisitos

La aplicación está desarrollada en R, por lo que se requiere para su ejecución, tener instalado (el lenguaje R) y RStudio. Adicionalmente se requiere la última versión del paquete Shiny . Un ejemplo de como instalar este paquete:

```r
install.packages("shiny",dependencies=TRUE)
```

## Sesión de Opencode
opencode -s ses_170fdc755ffesfhx52egHAdtRi
opencode -s ses_17123d696ffe2ysIA7QlF4fcAO
