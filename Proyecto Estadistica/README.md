# Análisis estadístico de precios de viviendas en Teherán

Proyecto de estadística aplicada que estudia la relación entre el precio de viviendas en Teherán y variables observables como superficie, número de habitaciones y disponibilidad de estacionamiento.

## Objetivo

Construir un flujo reproducible de análisis que vaya desde la exploración y depuración de los datos hasta la selección, diagnóstico e interpretación de un modelo de regresión lineal múltiple para explicar el precio de las viviendas.

## Metodología

1. Exploración de estructura, tipos, valores faltantes, duplicados y valores extremos.
2. Reconstrucción de filas del CSV con comas internas en `Area`.
3. Depuración documentada, conservando la trazabilidad de cada registro y excluyendo valores imposibles o faltantes en variables analíticas.
4. Análisis descriptivo con medidas resumen, frecuencias, correlaciones y gráficos.
5. Comparación de seis especificaciones de regresión.
6. Selección del modelo final y evaluación mediante ANOVA, pruebas de supuestos, pruebas complementarias y predicciones.

## Modelo y hallazgos principales

El modelo final utiliza `log(Price(USD))` como respuesta y `log(Area)`, `Room` y `Parking` como predictores. Se ajusta con 3.473 observaciones, alcanza un R² ajustado de 0,5397 y las tres variables resultan estadísticamente significativas en el análisis realizado.

Los resultados describen asociaciones estadísticas; no deben interpretarse como efectos causales. Las superficies extremas se conservaron para el análisis descriptivo, pero se excluyeron del modelado por su posible influencia desproporcionada.

## Tecnologías

- R / RStudio
- Regresión lineal múltiple
- ANOVA y diagnóstico de supuestos
- Pruebas de hipótesis y visualización estadística

## Estructura

- `Codigo Fuente/01_exploracion_calidad_tehran.R`: exploración y carga controlada.
- `Codigo Fuente/02_depuracion_tehran.R`: decisiones de calidad y conjunto depurado.
- `Codigo Fuente/03_analisis_descriptivo_tehran.R`: tablas y gráficos descriptivos.
- `Codigo Fuente/04_rlm_anova_pruebas_tehran.R`: modelos, pruebas y predicciones.
- `Codigo Fuente/resultados/`: resultados generados.
- `Reporte tecnico/`: informe técnico en PDF/DOCX.
- `Five_Minute_Pitch_Tehran_House_Prices.pptx`: presentación ejecutiva.

## Ejecución

Abrir R o RStudio en `Codigo Fuente` y ejecutar los scripts en orden, del `01` al `04`. Los scripts usan rutas relativas y guardan sus resultados en `Codigo Fuente/resultados/`.

El README original indica que, si el CSV no está presente, el primer script puede intentar obtener la versión pública del dataset. Para una publicación reproducible se recomienda conservar el archivo incluido y revisar sus condiciones de uso antes de subirlo.
