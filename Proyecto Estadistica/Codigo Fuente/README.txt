PAQUETE REPRODUCIBLE - PROYECTO ESTADISTICA II

Contenido
- TehranHouse.csv: conjunto de datos utilizado.
- 01_exploracion_calidad_tehran.R: revisa estructura, tipos, ausencias y valores extremos.
- 02_depuracion_tehran.R: reconstruye filas con comas internas, excluye cuatro areas monetarias imposibles y conserva las filas con Address ausente porque Address no participa en los analisis.
- 03_analisis_descriptivo_tehran.R: genera resumenes, frecuencias, correlaciones y graficos.
- 04_rlm_anova_pruebas_tehran.R: ajusta y diagnostica la RLM, realiza ANOVA, Bartlett, t de una media, Mann-Whitney, chi-cuadrado de Poisson y predicciones.
- resultados/: tablas y graficos producidos por los scripts.

Orden de ejecucion
1. Abrir R o RStudio en esta carpeta.
2. Ejecutar los scripts del 01 al 04 en orden.
3. Los resultados se guardan dentro de resultados/.

Decisiones principales
Se eliminaron solo cuatro registros con Area interpretada como monto monetario. Las 23 ausencias de Address y los 208 patrones repetidos se conservaron: no hay identificador administrativo y esas filas representan anuncios observados; ademas, Address no se usa en el modelo. Las areas 1000 y 3600 m2 se conservaron para describir la base, pero se excluyeron del modelado por su posible influencia desproporcionada.

Modelo final
log(Price(USD)) se explica mediante log(Area), Room y Parking. El modelo usa 3473 observaciones, alcanza R2 ajustado de 0.5397 y sus tres variables son estadisticamente significativas. Las asociaciones no deben interpretarse como efectos causales.

Requisitos
Instalar R y los paquetes indicados al inicio de cada script. Los scripts usan rutas relativas, por lo que deben ejecutarse desde la carpeta del paquete.
