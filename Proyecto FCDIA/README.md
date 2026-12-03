# Perfiles de divorcio en Ecuador

Proyecto de fundamentos de ciencia de datos e inteligencia artificial orientado a descubrir patrones en registros de matrimonios y divorcios, con énfasis en la calidad de los datos y la interpretación de preguntas de negocio.

## Objetivo

Transformar registros demográficos y legales en un conjunto analítico consistente para estudiar cómo se relacionan la duración del matrimonio, la edad, las causas del divorcio, el alfabetismo, la educación, la estructura familiar y la región.

## Preguntas analizadas

- ¿Qué causas de divorcio aparecen asociadas con matrimonios cortos, medios o largos?
- ¿Las parejas donde ambos saben leer presentan divorcios a edades diferentes de aquellas donde al menos uno no sabe leer?
- ¿Existen perfiles de divorcio según la etapa de vida y la duración del matrimonio?
- ¿Se observan perfiles asociados con educación, duración y estructura familiar?

## Metodología

1. Carga y revisión descriptiva del dataset `EDV_2021.csv`.
2. Conversión de meses textuales y fechas a formatos analizables.
3. Verificación de consistencia entre fechas completas y sus componentes de año, mes y día.
4. Eliminación de fechas incoherentes y valores imposibles en número de hijos.
5. Normalización de texto y agrupación de provincias por región.
6. Creación de variables derivadas: duración del matrimonio, edad promedio, total de hijos y grupos de duración.
7. Análisis visual de causas de divorcio y alfabetismo.
8. Segmentación mediante K-Means para identificar perfiles tempranos, intermedios y tardíos.

## Hallazgos comunicados en el notebook

- El mutuo consentimiento es la causa predominante en los grupos de duración analizados.
- La mayoría de los divorcios se concentra entre los 30 y 50 años.
- El clustering identifica perfiles de rupturas tempranas, intermedias y tardías según edad y duración del matrimonio.
- La duración aparece como el principal factor de diferenciación en el análisis de educación y estructura familiar.

Estos hallazgos son descriptivos y dependen de la calidad, cobertura y clasificación del dataset; no establecen relaciones causales.

## Tecnologías

Python, Jupyter/Google Colab, Pandas, NumPy, Matplotlib, Seaborn y Scikit-learn.

## Ejecución y estado actual

Abrir `ProyectoFCDIA.ipynb` en Jupyter o Google Colab. El notebook espera un archivo externo llamado `EDV_2021.csv`, con lectura configurada para la ruta `/content/EDV_2021.csv` y separador `;`.

El CSV no está incluido actualmente en esta carpeta. Para publicar el proyecto de forma reproducible se debe incorporar una copia autorizada o documentar claramente la fuente y el procedimiento de descarga. También conviene revisar las celdas de clustering antes de presentar el notebook como ejecución desde cero, ya que algunas secciones dependen de variables creadas en celdas anteriores.
