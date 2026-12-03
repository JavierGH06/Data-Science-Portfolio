# ============================================================
# ESTG1037 - Estadistica II
# Etapa 3: analisis descriptivo del Tehran House Prices Dataset
# ============================================================

# Este script se ejecuta despues de:
# 1) 01_exploracion_calidad_tehran.R
# 2) 02_depuracion_tehran.R

if (!exists("datos_depurados")) {
  stop(paste(
    "No existe el objeto 'datos_depurados'.",
    "Ejecute primero los scripts 01 y 02, en ese orden."
  ))
}

if (!exists("ruta_csv")) {
  stop("No se encontro 'ruta_csv'; ejecute primero el script 01.")
}

options(scipen = 999)

# 1. Carpetas de resultados -----------------------------------
carpeta_salida <- file.path(dirname(ruta_csv), "resultados")
carpeta_descriptivo <- file.path(carpeta_salida, "tablas_descriptivas")
carpeta_graficos <- file.path(carpeta_salida, "graficos_descriptivos")
dir.create(carpeta_descriptivo, recursive = TRUE, showWarnings = FALSE)
dir.create(carpeta_graficos, recursive = TRUE, showWarnings = FALSE)

# Copia para esta etapa. No se modifica datos_depurados.
datos_desc <- datos_depurados

# Variable auxiliar solo para facilitar la lectura de tablas y graficos.
datos_desc$Precio_miles_USD <- datos_desc[["Price(USD)"]] / 1000

# 2. Medidas descriptivas cuantitativas -----------------------
resumen_variable <- function(x, nombre, unidad) {
  x_valido <- x[!is.na(x)]
  media <- mean(x_valido)
  desviacion <- sd(x_valido)

  data.frame(
    Variable = nombre,
    Unidad = unidad,
    N_validos = length(x_valido),
    Faltantes = sum(is.na(x)),
    Media = media,
    Mediana = median(x_valido),
    Desviacion_estandar = desviacion,
    Coeficiente_variacion_porcentaje = 100 * desviacion / media,
    Q1 = unname(quantile(x_valido, 0.25)),
    Q3 = unname(quantile(x_valido, 0.75)),
    Minimo = min(x_valido),
    Maximo = max(x_valido),
    row.names = NULL,
    check.names = FALSE
  )
}

tabla_descriptiva <- rbind(
  resumen_variable(datos_desc[["Price(USD)"]], "Price(USD)", "USD"),
  resumen_variable(datos_desc$Area, "Area", "m2"),
  resumen_variable(datos_desc$Room, "Room", "habitaciones")
)

cat("\n--- MEDIDAS DESCRIPTIVAS CUANTITATIVAS ---\n")
print(tabla_descriptiva, digits = 6)

write.csv(
  tabla_descriptiva,
  file.path(carpeta_descriptivo, "tabla_descriptiva_cuantitativas.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 3. Frecuencias de Parking -----------------------------------
frecuencia_parking <- as.data.frame(table(datos_desc$Parking, useNA = "ifany"))
names(frecuencia_parking) <- c("Parking", "Frecuencia_absoluta")
frecuencia_parking$Frecuencia_relativa <-
  frecuencia_parking$Frecuencia_absoluta / sum(frecuencia_parking$Frecuencia_absoluta)
frecuencia_parking$Porcentaje <- 100 * frecuencia_parking$Frecuencia_relativa

cat("\n--- DISTRIBUCION DE PARKING ---\n")
print(frecuencia_parking, digits = 6)

write.csv(
  frecuencia_parking,
  file.path(carpeta_descriptivo, "frecuencias_parking.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 4. Correlaciones --------------------------------------------
cuantitativas <- datos_desc[c("Price(USD)", "Area", "Room")]
matriz_correlaciones <- cor(cuantitativas, use = "complete.obs", method = "pearson")

cat("\n--- MATRIZ DE CORRELACIONES DE PEARSON ---\n")
print(round(matriz_correlaciones, 4))

write.csv(
  matriz_correlaciones,
  file.path(carpeta_descriptivo, "matriz_correlaciones_pearson.csv"),
  row.names = TRUE,
  fileEncoding = "UTF-8"
)

# 5. Precio segun Parking -------------------------------------
resumen_por_grupo <- do.call(
  rbind,
  lapply(levels(datos_desc$Parking), function(nivel) {
    valores <- datos_desc[["Price(USD)"]][datos_desc$Parking == nivel]
    salida <- resumen_variable(valores, "Price(USD)", "USD")
    salida$Parking <- nivel
    salida
  })
)

resumen_por_grupo <- resumen_por_grupo[c(
  "Parking", "Variable", "Unidad", "N_validos", "Faltantes", "Media",
  "Mediana", "Desviacion_estandar", "Coeficiente_variacion_porcentaje",
  "Q1", "Q3", "Minimo", "Maximo"
)]
rownames(resumen_por_grupo) <- NULL

cat("\n--- PRICE(USD) SEGUN PARKING ---\n")
print(resumen_por_grupo, digits = 6)

write.csv(
  resumen_por_grupo,
  file.path(carpeta_descriptivo, "precio_segun_parking.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 6. Evaluacion de las areas extremas conservadas -------------
datos_sin_areas_extremas <- datos_desc[!datos_desc$area_extrema_conservada, ]

comparacion_extremos <- data.frame(
  Escenario = c(
    "Con areas extremas",
    "Sin areas extremas"
  ),
  N = c(nrow(datos_desc), nrow(datos_sin_areas_extremas)),
  Media_Area = c(mean(datos_desc$Area), mean(datos_sin_areas_extremas$Area)),
  Mediana_Area = c(median(datos_desc$Area), median(datos_sin_areas_extremas$Area)),
  DE_Area = c(sd(datos_desc$Area), sd(datos_sin_areas_extremas$Area)),
  Cor_Precio_Area = c(
    cor(datos_desc[["Price(USD)"]], datos_desc$Area),
    cor(datos_sin_areas_extremas[["Price(USD)"]],
        datos_sin_areas_extremas$Area)
  ),
  row.names = NULL
)

cat("\n--- INFLUENCIA DESCRIPTIVA DE AREA 1000 Y 3600 ---\n")
print(comparacion_extremos, digits = 6)

write.csv(
  comparacion_extremos,
  file.path(carpeta_descriptivo, "comparacion_areas_extremas.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 7. Funciones auxiliares para graficos -----------------------
abrir_png <- function(nombre, ancho = 1600, alto = 1000) {
  png(
    filename = file.path(carpeta_graficos, nombre),
    width = ancho,
    height = alto,
    res = 150
  )
  par(mar = c(5, 5, 4, 2) + 0.1, las = 1)
}

color_principal <- "#2F6690"
color_secundario <- "#D98C3F"
color_suave <- "#A9C5DA"

# 8. Graficos univariados -------------------------------------
abrir_png("01_histograma_precio_usd.png")
hist(
  datos_desc$Precio_miles_USD,
  breaks = "FD",
  col = color_suave,
  border = "white",
  main = "Distribucion del precio de las viviendas",
  xlab = "Precio (miles de USD)",
  ylab = "Frecuencia"
)
abline(v = median(datos_desc$Precio_miles_USD),
       col = color_secundario, lwd = 3, lty = 2)
legend("topright", "Mediana", col = color_secundario, lwd = 3, lty = 2,
       bty = "n")
dev.off()

abrir_png("02_caja_precio_usd.png")
boxplot(
  datos_desc$Precio_miles_USD,
  horizontal = TRUE,
  col = color_suave,
  main = "Diagrama de caja del precio",
  xlab = "Precio (miles de USD)"
)
dev.off()

abrir_png("03_histograma_area.png")
hist(
  datos_sin_areas_extremas$Area,
  breaks = "FD",
  col = color_suave,
  border = "white",
  main = "Distribucion de la superficie sin dos valores extremos",
  xlab = "Area (m2)",
  ylab = "Frecuencia"
)
abline(v = median(datos_sin_areas_extremas$Area),
       col = color_secundario, lwd = 3, lty = 2)
legend("topright", "Mediana", col = color_secundario, lwd = 3, lty = 2,
       bty = "n")
dev.off()

abrir_png("04_caja_area.png")
boxplot(
  datos_desc$Area,
  horizontal = TRUE,
  col = color_suave,
  main = "Diagrama de caja de la superficie",
  xlab = "Area (m2)"
)
dev.off()

abrir_png("05_frecuencias_room.png")
frecuencia_room <- table(datos_desc$Room)
barplot(
  frecuencia_room,
  col = color_principal,
  border = NA,
  main = "Numero de habitaciones",
  xlab = "Habitaciones",
  ylab = "Frecuencia"
)
dev.off()

abrir_png("06_frecuencias_parking.png")
barplot(
  table(datos_desc$Parking),
  col = c(color_secundario, color_principal),
  border = NA,
  main = "Disponibilidad de estacionamiento",
  xlab = "Categoria",
  ylab = "Frecuencia"
)
dev.off()

# 9. Graficos bivariados --------------------------------------
abrir_png("07_dispersion_precio_area.png")
plot(
  datos_desc$Area,
  datos_desc$Precio_miles_USD,
  pch = 16,
  col = grDevices::adjustcolor(color_principal, alpha.f = 0.35),
  main = "Precio y superficie de la vivienda",
  xlab = "Area (m2)",
  ylab = "Precio (miles de USD)"
)
abline(lm(Precio_miles_USD ~ Area, data = datos_desc),
       col = color_secundario, lwd = 3)
points(
  datos_desc$Area[datos_desc$area_extrema_conservada],
  datos_desc$Precio_miles_USD[datos_desc$area_extrema_conservada],
  pch = 19,
  col = "#B22222",
  cex = 1.3
)
legend(
  "topright",
  c("Observaciones", "Recta descriptiva", "Areas extremas conservadas"),
  col = c(color_principal, color_secundario, "#B22222"),
  pch = c(16, NA, 19),
  lty = c(NA, 1, NA),
  lwd = c(NA, 3, NA),
  bty = "n"
)
dev.off()

abrir_png("08_dispersion_precio_room.png")
stripchart(
  Precio_miles_USD ~ Room,
  data = datos_desc,
  vertical = TRUE,
  method = "jitter",
  jitter = 0.18,
  pch = 16,
  col = grDevices::adjustcolor(color_principal, alpha.f = 0.30),
  main = "Precio segun numero de habitaciones",
  xlab = "Habitaciones",
  ylab = "Precio (miles de USD)"
)
dev.off()

abrir_png("09_caja_precio_parking.png")
boxplot(
  Precio_miles_USD ~ Parking,
  data = datos_desc,
  col = c(color_secundario, color_principal),
  main = "Precio segun disponibilidad de estacionamiento",
  xlab = "Parking",
  ylab = "Precio (miles de USD)"
)
dev.off()

# Grafico adicional sin las dos areas extremas para visualizar la relacion
# central sin cambiar aun el conjunto analitico principal.
abrir_png("10_dispersion_precio_area_sin_extremos.png")
plot(
  datos_sin_areas_extremas$Area,
  datos_sin_areas_extremas$Precio_miles_USD,
  pch = 16,
  col = grDevices::adjustcolor(color_principal, alpha.f = 0.35),
  main = "Precio y superficie, vista sin Area 1000 y 3600",
  xlab = "Area (m2)",
  ylab = "Precio (miles de USD)"
)
abline(lm(Precio_miles_USD ~ Area, data = datos_sin_areas_extremas),
       col = color_secundario, lwd = 3)
dev.off()

# 10. Validaciones finales ------------------------------------
archivos_esperados <- c(
  "tabla_descriptiva_cuantitativas.csv",
  "frecuencias_parking.csv",
  "matriz_correlaciones_pearson.csv",
  "precio_segun_parking.csv",
  "comparacion_areas_extremas.csv",
  sprintf("%02d_%s.png", 1:10, c(
    "histograma_precio_usd", "caja_precio_usd", "histograma_area",
    "caja_area", "frecuencias_room", "frecuencias_parking",
    "dispersion_precio_area", "dispersion_precio_room",
    "caja_precio_parking", "dispersion_precio_area_sin_extremos"
  ))
)

rutas_esperadas <- c(
  file.path(carpeta_descriptivo, archivos_esperados[1:5]),
  file.path(carpeta_graficos, archivos_esperados[6:length(archivos_esperados)])
)
stopifnot(all(file.exists(rutas_esperadas)))

cat("\n--- ARCHIVOS DEL ANALISIS DESCRIPTIVO ---\n")
cat(normalizePath(carpeta_descriptivo, winslash = "/"), "\n")
cat("Tablas generadas: 5\n")
cat("Graficos generados: 10\n")
cat("\nEl analisis descriptivo finalizo correctamente.\n")

# 11. Visualizacion dentro de RStudio -------------------------
# Los PNG anteriores se conservan como evidencia reproducible. Ademas,
# cuando el script se ejecuta interactivamente, los graficos se muestran
# en tres paginas dentro del panel Plots de RStudio.
if (interactive()) {
  configuracion_original <- par(no.readonly = TRUE)

  # Pagina 1: distribuciones cuantitativas
  par(mfrow = c(2, 2), mar = c(4.2, 4.2, 3.2, 1.2), las = 1)
  hist(
    datos_desc$Precio_miles_USD,
    breaks = "FD", col = color_suave, border = "white",
    main = "Distribucion del precio",
    xlab = "Precio (miles de USD)", ylab = "Frecuencia"
  )
  boxplot(
    datos_desc$Precio_miles_USD,
    horizontal = TRUE, col = color_suave,
    main = "Caja del precio", xlab = "Precio (miles de USD)"
  )
  hist(
    datos_sin_areas_extremas$Area,
    breaks = "FD", col = color_suave, border = "white",
    main = "Area sin dos extremos",
    xlab = "Area (m2)", ylab = "Frecuencia"
  )
  boxplot(
    datos_desc$Area,
    horizontal = TRUE, col = color_suave,
    main = "Caja del area", xlab = "Area (m2)"
  )

  # Pagina 2: frecuencias y relaciones principales
  par(mfrow = c(2, 2), mar = c(4.2, 4.2, 3.2, 1.2), las = 1)
  barplot(
    table(datos_desc$Room),
    col = color_principal, border = NA,
    main = "Numero de habitaciones",
    xlab = "Habitaciones", ylab = "Frecuencia"
  )
  barplot(
    table(datos_desc$Parking),
    col = c(color_secundario, color_principal), border = NA,
    main = "Disponibilidad de estacionamiento",
    xlab = "Categoria", ylab = "Frecuencia",
    cex.names = 0.8
  )
  plot(
    datos_desc$Area, datos_desc$Precio_miles_USD,
    pch = 16,
    col = grDevices::adjustcolor(color_principal, alpha.f = 0.30),
    main = "Precio y superficie",
    xlab = "Area (m2)", ylab = "Precio (miles de USD)"
  )
  abline(lm(Precio_miles_USD ~ Area, data = datos_desc),
         col = color_secundario, lwd = 2)
  stripchart(
    Precio_miles_USD ~ Room,
    data = datos_desc, vertical = TRUE, method = "jitter",
    jitter = 0.18, pch = 16,
    col = grDevices::adjustcolor(color_principal, alpha.f = 0.25),
    main = "Precio y habitaciones",
    xlab = "Habitaciones", ylab = "Precio (miles de USD)"
  )

  # Pagina 3: Parking y vista de Area sin los dos extremos
  par(mfrow = c(1, 2), mar = c(5, 4.5, 3.2, 1.2), las = 1)
  boxplot(
    Precio_miles_USD ~ Parking,
    data = datos_desc,
    col = c(color_secundario, color_principal),
    main = "Precio segun estacionamiento",
    xlab = "Parking", ylab = "Precio (miles de USD)",
    cex.axis = 0.8
  )
  plot(
    datos_sin_areas_extremas$Area,
    datos_sin_areas_extremas$Precio_miles_USD,
    pch = 16,
    col = grDevices::adjustcolor(color_principal, alpha.f = 0.30),
    main = "Precio y area sin extremos",
    xlab = "Area (m2)", ylab = "Precio (miles de USD)"
  )
  abline(lm(Precio_miles_USD ~ Area, data = datos_sin_areas_extremas),
         col = color_secundario, lwd = 2)

  # Se restaura la configuracion para los siguientes analisis.
  par(configuracion_original)

  cat(paste(
    "\nLos graficos tambien estan disponibles en el panel Plots.",
    "Use las flechas Previous Plot y Next Plot para cambiar de pagina,",
    "o Zoom para ampliarlos.\n"
  ))
}
