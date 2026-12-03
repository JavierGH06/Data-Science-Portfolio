# ============================================================
# ESTG1037 - Estadistica II
# Etapa 2: depuracion documentada del Tehran House Prices Dataset
# ============================================================

# Este script se ejecuta DESPUES de 01_exploracion_calidad_tehran.R.
# No modifica el CSV original ni el objeto datos_originales.

if (!exists("datos")) {
  stop(paste(
    "No existe el objeto 'datos'.",
    "Ejecute primero 01_exploracion_calidad_tehran.R y luego este script."
  ))
}

columnas_necesarias <- c(
  "Area", "Room", "Parking", "Warehouse", "Elevator",
  "Address", "Price", "Price(USD)", "id_fila_original"
)

if (!all(columnas_necesarias %in% names(datos))) {
  stop("El objeto 'datos' no contiene todas las variables esperadas.")
}

# 1. Copia de trabajo -----------------------------------------
datos_revision <- datos

# 2. Registro de decisiones ----------------------------------
# Los faltantes de Address se conservan porque esa variable no participa
# en la RLM, el ANOVA ni las pruebas complementarias.
es_address_ausente <- is.na(datos_revision$Address)
# Solo se excluirian faltantes en las variables usadas por los analisis.
variables_analiticas <- c("Area", "Room", "Parking", "Price(USD)")
es_faltante_analitico <- !complete.cases(datos_revision[variables_analiticas])
# Las areas claramente monetarias no pueden recuperarse con certeza.
es_area_imposible <- !is.na(datos_revision$Area) & datos_revision$Area > 1e6
ids_area_imposible <- datos_revision$id_fila_original[es_area_imposible]
es_excluir <- es_faltante_analitico | es_area_imposible

datos_revision$decision_calidad <- "Conservar"
datos_revision$motivo_decision <- NA_character_

datos_revision$decision_calidad[es_excluir] <-
  "Excluir del conjunto analitico"
datos_revision$motivo_decision[es_faltante_analitico] <-
  "Valor ausente en una variable analitica; fila eliminada sin imputacion"
datos_revision$motivo_decision[es_area_imposible] <- paste(
  "Area incompatible con metros cuadrados;",
  "el valor correcto no puede recuperarse del archivo fuente"
)

datos_revision$motivo_decision[
  es_address_ausente & !es_excluir
] <- paste(
  "Address ausente conservado;",
  "la variable no interviene en los analisis definidos"
)

# Las areas iguales o mayores a 1.000 m2 se conservan para describirlas y evaluar su
# influencia; se excluiran del modelado en la etapa inferencial.
es_area_extrema_conservada <- !es_excluir &
  !is.na(datos_revision$Area) & datos_revision$Area >= 1000
ids_area_extrema_conservada <- datos_revision$id_fila_original[
  es_area_extrema_conservada
]

datos_revision$motivo_decision[es_area_extrema_conservada] <- paste(
  "Area extrema conservada provisionalmente;",
  "se evaluara su influencia en la RLM"
)

# Los registros repetidos permanecen porque no existe un identificador unico
# que permita concluir que representan la misma vivienda. Pueden ser anuncios
# o propiedades distintas con iguales caracteristicas observadas.
es_repetida <- datos_revision$pertenece_grupo_duplicado
datos_revision$motivo_decision[
  es_repetida & is.na(datos_revision$motivo_decision)
] <- paste(
  "Registro repetido conservado;",
  "no existe identificador para confirmar duplicacion administrativa"
)

# 3. Conjunto analitico ---------------------------------------
datos_depurados <- datos_revision[!es_excluir, , drop = FALSE]
rownames(datos_depurados) <- NULL

# Factores para los analisis y una categoria de referencia explicita.
datos_depurados$Parking <- factor(
  datos_depurados$Parking,
  levels = c(FALSE, TRUE),
  labels = c("Sin estacionamiento", "Con estacionamiento")
)

datos_depurados$Warehouse <- factor(
  datos_depurados$Warehouse,
  levels = c(FALSE, TRUE),
  labels = c("Sin bodega", "Con bodega")
)

datos_depurados$Elevator <- factor(
  datos_depurados$Elevator,
  levels = c(FALSE, TRUE),
  labels = c("Sin ascensor", "Con ascensor")
)

# Indicador que se utilizara posteriormente en el diagnostico de influencia.
datos_depurados$area_extrema_conservada <-
  datos_depurados$id_fila_original %in% ids_area_extrema_conservada

# 4. Bitacora de exclusiones ----------------------------------
bitacora_exclusiones <- datos_revision[
  es_excluir,
  c(
    "id_fila_original", "Area", "Room", "Parking", "Warehouse",
    "Elevator", "Address", "Price", "Price(USD)",
    "decision_calidad", "motivo_decision"
  ),
  drop = FALSE
]

# 5. Comprobaciones posteriores -------------------------------
cat("\n--- RESULTADO DE LA DEPURACION ---\n")
cat("Filas originales:", nrow(datos_revision), "\n")
cat("Filas excluidas por ausentes o Area imposible:", nrow(bitacora_exclusiones), "\n")
cat("Filas del conjunto analitico:", nrow(datos_depurados), "\n")

cat("\n--- REGISTROS EXCLUIDOS ---\n")
print(bitacora_exclusiones)

cat("\n--- AREAS EXTREMAS CONSERVADAS ---\n")
print(datos_depurados[
  datos_depurados$area_extrema_conservada,
  c("id_fila_original", "Area", "Room", "Parking", "Address", "Price(USD)")
])

cat("\n--- FALTANTES EN EL CONJUNTO ANALITICO ---\n")
print(colSums(is.na(datos_depurados)))

cat("\n--- RESUMEN DE AREA DESPUES DE EXCLUIR ERRORES IMPOSIBLES ---\n")
print(summary(datos_depurados$Area))

cat("\n--- NIVELES Y CATEGORIA DE REFERENCIA ---\n")
cat("Parking:\n")
print(levels(datos_depurados$Parking))
cat("Warehouse:\n")
print(levels(datos_depurados$Warehouse))
cat("Elevator:\n")
print(levels(datos_depurados$Elevator))

# Validaciones que detienen el proceso si una regla no se cumplio.
stopifnot(nrow(datos_revision) > 0L)
stopifnot(nrow(bitacora_exclusiones) == sum(es_excluir))
stopifnot(nrow(datos_depurados) == nrow(datos_revision) - sum(es_excluir))
stopifnot(!any(datos_depurados$id_fila_original %in% ids_area_imposible))
stopifnot(all(ids_area_extrema_conservada %in%
              datos_depurados$id_fila_original))

# 6. Exportacion reproducible ---------------------------------
# Los archivos se guardan en una carpeta 'resultados' junto al CSV original.
if (!exists("ruta_csv")) {
  stop("No se encontro 'ruta_csv'; ejecute primero el script de la etapa 1.")
}

carpeta_salida <- file.path(dirname(ruta_csv), "resultados", "depuracion")
dir.create(carpeta_salida, recursive = TRUE, showWarnings = FALSE)

ruta_datos_depurados <- file.path(
  carpeta_salida, "tehran_datos_depurados.csv"
)
ruta_bitacora <- file.path(
  carpeta_salida, "tehran_bitacora_exclusiones.csv"
)

write.csv(
  datos_depurados,
  ruta_datos_depurados,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  bitacora_exclusiones,
  ruta_bitacora,
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n--- ARCHIVOS GENERADOS ---\n")
cat(normalizePath(ruta_datos_depurados, winslash = "/"), "\n")
cat(normalizePath(ruta_bitacora, winslash = "/"), "\n")
cat("\nLa depuracion documentada finalizo correctamente.\n")
