# 1. Archivo de datos -----------------------------------------
# Busca primero la copia incluida y descarga solo si no existe.
 nombres_csv <- c("TehranHouse.csv")
 ruta_csv <- file.path(getwd(), nombres_csv[which(file.exists(file.path(getwd(), nombres_csv)))[1]])
 if (is.na(ruta_csv) || length(ruta_csv) == 0) ruta_csv <- file.path(getwd(), nombres_csv[1])

# Si el archivo no esta en la carpeta de trabajo, se intenta descargar
# la version publica disponible en Kaggle.
if (!file.exists(ruta_csv)) {
  url_kaggle <- paste0(
    "https://www.kaggle.com/api/v1/datasets/download/",
    "valakhorasani/tehran-house-prices-dataset"
  )
  archivo_zip <- tempfile(fileext = ".zip")

  descarga_correcta <- tryCatch({
    download.file(url_kaggle, archivo_zip, mode = "wb", quiet = FALSE)
    file.exists(archivo_zip) && file.info(archivo_zip)$size > 0
  }, error = function(e) FALSE, warning = function(e) FALSE)

  if (descarga_correcta) {
    archivos_zip <- tryCatch(
      unzip(archivo_zip, list = TRUE)$Name,
      error = function(e) character(0)
    )
    csv_zip <- archivos_zip[grepl("\\.csv$", archivos_zip, ignore.case = TRUE)]

    if (length(csv_zip) > 0) {
      unzip(archivo_zip, files = csv_zip[1], exdir = getwd())
      ruta_descargada <- file.path(getwd(), csv_zip[1])
      if (file.exists(ruta_descargada)) {
        ruta_csv <- ruta_descargada
      }
    }
  }
}

# Seleccion manual si no fue posible encontrar o descargar el CSV.
if (!file.exists(ruta_csv)) {
  if (interactive()) {
    ruta_csv <- file.choose()
  } else {
    stop("No fue posible obtener el archivo CSV.")
  }
}

# 2. Importacion controlada ------------------------------------
# El CSV tiene seis filas con comas dentro del valor de Area.
# Como esas comas no estan entre comillas, una lectura directa puede
# desplazar las columnas. Se reconstruye cada fila tomando las siete
# ultimas columnas como Room, Parking, Warehouse, Elevator, Address,
# Price y Price(USD); los elementos iniciales pertenecen a Area.

lineas <- readLines(ruta_csv, encoding = "UTF-8", warn = FALSE)
encabezado <- trimws(strsplit(lineas[1], ",", fixed = TRUE)[[1]])
filas_raw <- strsplit(lineas[-1], ",", fixed = TRUE)
numero_campos_original <- lengths(filas_raw)

reparar_fila <- function(campos) {
  campos <- trimws(campos)
  # La version descargada de Kaggle encierra algunos valores entre comillas.
  campos <- gsub('^"|"$', "", campos)
  n <- length(campos)

  if (n < 8) {
    return(rep(NA_character_, 8))
  }

  # Todo lo anterior a las siete columnas finales corresponde a Area.
  area <- paste0(campos[seq_len(n - 7)], collapse = "")
  c(area, campos[(n - 6):n])
}

matriz <- t(vapply(filas_raw, reparar_fila, character(8)))
colnames(matriz) <- encabezado
datos_originales <- as.data.frame(matriz, stringsAsFactors = FALSE,
                                  check.names = FALSE)

# Identificador para mantener trazabilidad con el archivo fuente.
datos_originales$id_fila_original <- seq_len(nrow(datos_originales))

# Filas cuya estructura requirio reconstruccion durante la importacion.
filas_reconstruidas <- which(numero_campos_original != 8)

# 3. Conversion de tipos ---------------------------------------
datos <- datos_originales

variables_numericas <- c("Area", "Room", "Price", "Price(USD)")
datos[variables_numericas] <- lapply(
  datos[variables_numericas],
  function(x) suppressWarnings(as.numeric(trimws(x)))
)

convertir_logica <- function(x) {
  x <- trimws(x)
  resultado <- rep(NA, length(x))
  resultado[tolower(x) == "true"] <- TRUE
  resultado[tolower(x) == "false"] <- FALSE
  resultado
}

variables_logicas <- c("Parking", "Warehouse", "Elevator")
datos[variables_logicas] <- lapply(datos[variables_logicas], convertir_logica)

datos$Address <- trimws(datos$Address)
datos$Address[datos$Address == ""] <- NA_character_

# 4. Revision de estructura -----------------------------------
cat("\n--- DIMENSIONES ---\n")
cat("Observaciones:", nrow(datos), "\n")
cat("Variables originales:", length(encabezado), "\n")

cat("\n--- NOMBRES Y TIPOS ---\n")
str(datos)

cat("\n--- FILAS RECONSTRUIDAS AL IMPORTAR ---\n")
cat("Cantidad:", length(filas_reconstruidas), "\n")
print(filas_reconstruidas)
if (length(filas_reconstruidas) > 0) {
  print(datos[filas_reconstruidas,
              c("id_fila_original", "Area", "Room", "Address",
                "Price", "Price(USD)")])
}

# 5. Valores ausentes -----------------------------------------
faltantes <- data.frame(
  variable = names(datos),
  cantidad = vapply(datos, function(x) sum(is.na(x)), integer(1)),
  porcentaje = round(
    100 * vapply(datos, function(x) mean(is.na(x)), numeric(1)), 2
  ),
  row.names = NULL
)

cat("\n--- VALORES AUSENTES ---\n")
print(faltantes)

# 6. Registros duplicados -------------------------------------
# El identificador creado no participa en la comparacion.
columnas_originales <- encabezado
duplicada_adicional <- duplicated(datos[columnas_originales])
pertenece_grupo_duplicado <-
  duplicated(datos[columnas_originales]) |
  duplicated(datos[columnas_originales], fromLast = TRUE)

cat("\n--- DUPLICADOS ---\n")
cat("Filas duplicadas adicionales:", sum(duplicada_adicional), "\n")
cat("Filas que pertenecen a algun grupo repetido:",
    sum(pertenece_grupo_duplicado), "\n")

# No se eliminan automaticamente: viviendas diferentes pueden compartir
# exactamente las mismas caracteristicas observadas.
datos$duplicada_adicional <- duplicada_adicional
datos$pertenece_grupo_duplicado <- pertenece_grupo_duplicado

# 7. Categorias y posibles inconsistencias --------------------
cat("\n--- NIVELES DE VARIABLES CATEGORICAS ---\n")
for (v in variables_logicas) {
  cat("\n", v, ":\n", sep = "")
  print(table(datos[[v]], useNA = "ifany"))
}

cat("\n--- DIRECCIONES ---\n")
cat("Categorias distintas:", length(unique(na.omit(datos$Address))), "\n")
print(head(sort(table(datos$Address), decreasing = TRUE), 15))

# 8. Revision preliminar de variables numericas ----------------
cat("\n--- RESUMEN NUMERICO PRELIMINAR ---\n")
print(summary(datos[variables_numericas]))

# Estas reglas solo generan alertas; no modifican ni excluyen registros.
datos$alerta_area_no_positiva <- is.na(datos$Area) | datos$Area <= 0
datos$alerta_area_extrema <- !is.na(datos$Area) & datos$Area > 1000
datos$alerta_precio_no_positivo <-
  is.na(datos[["Price(USD)"]]) | datos[["Price(USD)"]] <= 0

cat("\n--- ALERTAS PARA REVISION MANUAL ---\n")
cat("Area no positiva o no numerica:", sum(datos$alerta_area_no_positiva), "\n")
cat("Area superior a 1.000 m2:", sum(datos$alerta_area_extrema), "\n")
cat("Price(USD) no positivo o no numerico:",
    sum(datos$alerta_precio_no_positivo), "\n")

print(datos[datos$alerta_area_no_positiva | datos$alerta_area_extrema,
            c("id_fila_original", "Area", "Room", "Parking", "Address",
              "Price", "Price(USD)")])

# 9. Relacion entre las dos variables de precio ----------------
# Esta comprobacion ayuda a documentar por que no deben incluirse juntas
# como predictores: representan el mismo precio en unidades diferentes.
cat("\n--- RELACION ENTRE PRICE Y PRICE(USD) ---\n")
print(cor(datos$Price, datos[["Price(USD)"]], use = "complete.obs"))
print(summary(datos$Price / datos[["Price(USD)"]]))

# 10. Objeto de trabajo ---------------------------------------
# 'datos' conserva todas las observaciones y agrega indicadores de calidad.
# No se han eliminado duplicados, imputado faltantes ni corregido valores
# extremos. Esas decisiones se tomaran despues de su revision y justificacion.

cat("\nLa importacion y la revision inicial finalizaron correctamente.\n")

# Exportacion opcional. Quite el simbolo # solo cuando se haya decidido
# guardar esta version de trabajo.
# write.csv(datos, "tehran_revision_inicial.csv", row.names = FALSE,
#           fileEncoding = "UTF-8")
