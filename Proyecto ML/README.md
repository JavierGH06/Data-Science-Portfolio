# Patrones de consumo eléctrico del edificio SE-BIBLIOTECA-7A

Proyecto de análisis de datos y machine learning aplicado a mediciones eléctricas de un edificio. El trabajo convierte lecturas de energía y variables eléctricas en señales temporales útiles para detectar picos, resumir jornadas, segmentar comportamientos y formular un problema predictivo.

## Objetivo

Preparar datos reales de medición eléctrica para aprendizaje automático y descubrir patrones operativos que puedan apoyar la detección de alta demanda, la eficiencia energética, la planificación de horarios y la priorización de inspecciones.

## Flujo de análisis

1. Lectura por bloques del dataset y selección del medidor `SE-BIBLIOTECA-7A`.
2. Conversión de energía acumulada a consumo mediante diferencias consecutivas.
3. Limpieza de valores negativos, saltos extremos y datos faltantes.
4. Agregación a intervalos de 15 minutos.
5. Ingeniería de características de picos: percentiles, distancia al máximo diario, ranking horario y detección de picos locales.
6. Construcción de descriptores diarios: hora y valor pico, duración del pico, conteo de eventos extremos y relaciones día/noche.
7. Clustering por intervalos y por día usando K-Means y DBSCAN, con estandarización y selección basada en silhouette.
8. Creación de etiquetas interpretables para estados de consumo y tipos de jornada.
9. Formulación de una clasificación temporal del siguiente intervalo de 15 minutos, comparando baseline mayoritario, regresión logística y Random Forest mediante una división temporal 80/20.

## Resultado y aplicación

El proyecto genera perfiles como carga base, transición operativa, pico local y alta demanda, además de tipos de día con demanda diurna, picos prolongados o eventos extremos recurrentes. Estas etiquetas pueden utilizarse para anticipar el estado del siguiente intervalo, detectar eventos atípicos y apoyar decisiones operativas.

La evaluación prioriza métricas como recall, precisión, F1 y balanced accuracy. La división temporal evita mezclar aleatoriamente pasado y futuro, una decisión importante para este tipo de problema.

## Tecnologías

Python, Jupyter/Google Colab, Pandas, NumPy, Matplotlib, Seaborn y Scikit-learn.

## Archivos de datos

- `SE-BIBLIOTECA-7A.csv`: mediciones del medidor objetivo.
- `all_meters_data.csv`: mediciones de todos los medidores; ocupa aproximadamente 213 MB.
- `Proyecto_ML.ipynb`: notebook completo.

## Ejecución

Abrir `Proyecto_ML.ipynb` en Jupyter o Google Colab. El notebook usa inicialmente la ruta `/content/all_meters_data.csv` y procesa el archivo por bloques de 500.000 filas. Para ejecutarlo localmente hay que cambiar `CSV_PATH` a una ruta válida o montar/subir el dataset en Colab.

Por su tamaño, se recomienda no versionar `all_meters_data.csv` directamente en un repositorio público. Es preferible usar Git LFS, almacenamiento externo o instrucciones de descarga, y mantener una muestra pequeña para reproducir la demostración.
