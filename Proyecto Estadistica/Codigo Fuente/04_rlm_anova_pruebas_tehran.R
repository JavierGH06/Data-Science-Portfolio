# ============================================================
# ESTG1037 - Estadistica II
# Regresion multiple, ANOVA y pruebas complementarias
# ============================================================

options(scipen = 999)
alpha <- 0.05

# Requiere el conjunto preparado en el script 02.
if (!exists("datos_depurados")) {
  stop("Ejecute primero 01_exploracion_calidad_tehran.R y 02_depuracion_tehran.R")
}

datos <- datos_depurados
datos <- datos[complete.cases(datos[, c("Area", "Room", "Parking", "Price(USD)")]), ]
datos <- datos[datos$Area > 0 & datos[["Price(USD)"]] > 0, ]

# Se excluyen del modelado las superficies iguales o mayores a 1.000 m2.
datos_modelo <- datos[!is.na(datos$Area) & datos$Area < 1000, ]
datos_modelo$Parking <- factor(
  datos_modelo$Parking,
  levels = c("Sin estacionamiento", "Con estacionamiento")
)

carpeta_clase <- file.path(dirname(ruta_csv), "resultados", "tablas_inferenciales")
dir.create(carpeta_clase, recursive = TRUE, showWarnings = FALSE)

decision <- function(p) ifelse(p < alpha, "Rechazar H0", "No rechazar H0")

# ============================================================
# 1. REGRESION LINEAL MULTIPLE
# ============================================================

# Seis modelos usados durante la seleccion.
# Los modelos impares incluyen las dos superficies extremas; los pares usan
# el conjunto de modelado sin Area = 1000 y Area = 3600.
M1 <- lm(`Price(USD)` ~ Area + Room + Parking, data = datos)
M2 <- lm(`Price(USD)` ~ Area + Room + Parking, data = datos_modelo)
M3 <- lm(log(`Price(USD)`) ~ Area + Room + Parking, data = datos)
M4 <- lm(log(`Price(USD)`) ~ Area + Room + Parking, data = datos_modelo)
M5 <- lm(log(`Price(USD)`) ~ log(Area) + Room + Parking, data = datos)
M6 <- lm(log(`Price(USD)`) ~ log(Area) + Room + Parking, data = datos_modelo)

modelos_seleccion <- list(M1 = M1, M2 = M2, M3 = M3, M4 = M4, M5 = M5, M6 = M6)
descripcion_modelos <- c(
  "Precio y Area originales; con extremos",
  "Precio y Area originales; sin extremos",
  "log(Precio) y Area original; con extremos",
  "log(Precio) y Area original; sin extremos",
  "log(Precio) y log(Area); con extremos",
  "log(Precio) y log(Area); sin extremos"
)

comparacion_seis_modelos <- data.frame(
  Modelo = names(modelos_seleccion),
  Descripcion = descripcion_modelos,
  N = vapply(modelos_seleccion, nobs, numeric(1)),
  R2_ajustado = vapply(
    modelos_seleccion, function(m) summary(m)$adj.r.squared, numeric(1)
  )
)

# M6 se conserva por su R2 ajustado, su forma funcional y el diagnostico
# grafico de residuos, sin depender de las dos areas extremas.
modelo_final <- M6

# Modelos reducidos para evaluar la contribucion de cada predictor de M6.
M6_sin_area <- lm(log(`Price(USD)`) ~ Room + Parking, data = datos_modelo)
M6_sin_room <- lm(log(`Price(USD)`) ~ log(Area) + Parking, data = datos_modelo)
M6_sin_parking <- lm(log(`Price(USD)`) ~ log(Area) + Room, data = datos_modelo)

modelos_predictores <- list(
  "M6 completo" = M6,
  "Sin log(Area)" = M6_sin_area,
  "Sin Room" = M6_sin_room,
  "Sin Parking" = M6_sin_parking
)

comparacion_predictores <- data.frame(
  Modelo = names(modelos_predictores),
  R2_ajustado = vapply(
    modelos_predictores, function(m) summary(m)$adj.r.squared, numeric(1)
  )
)

prueba_parcial <- function(reducido, completo, predictor) {
  resultado <- anova(reducido, completo)
  data.frame(
    Predictor_retirado = predictor,
    Estadistico_F = resultado$F[2],
    Valor_p = resultado$`Pr(>F)`[2],
    Decision = decision(resultado$`Pr(>F)`[2])
  )
}

pruebas_aporte_predictores <- rbind(
  prueba_parcial(M6_sin_area, M6, "log(Area)"),
  prueba_parcial(M6_sin_room, M6, "Room"),
  prueba_parcial(M6_sin_parking, M6, "Parking")
)

# Diagnosticos graficos de los seis modelos del proceso de seleccion.
carpeta_diagnosticos <- file.path(dirname(carpeta_clase), "diagnosticos")
dir.create(carpeta_diagnosticos, recursive = TRUE, showWarnings = FALSE)

guardar_diagnostico <- function(modelo, nombre_modelo) {
  residuos <- rstandard(modelo)
  ajustados <- fitted(modelo)
  marco <- model.frame(modelo)
  predictor_principal <- marco[[2]]
  nombre_predictor <- names(marco)[2]

  ruta_grafico <- file.path(
    carpeta_diagnosticos,
    paste0("diagnostico_", nombre_modelo, ".png")
  )

  png(ruta_grafico, width = 1400, height = 1000, res = 150)
  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1), oma = c(0, 0, 2, 0))

  plot(
    ajustados, residuos,
    xlab = "Valores ajustados", ylab = "Residuos estudentizados",
    main = "Residuos vs. ajustados", pch = 1
  )
  abline(h = 0, col = "red", lty = 2)

  qqnorm(residuos, main = "Grafico de probabilidad normal", pch = 1)
  qqline(residuos, col = "red", lwd = 2)

  hist(
    residuos, breaks = "FD", col = "lightblue", border = "white",
    main = "Histograma de residuos", xlab = "Residuos estudentizados"
  )

  plot(
    predictor_principal, residuos,
    xlab = nombre_predictor, ylab = "Residuos estudentizados",
    main = paste("Residuos vs.", nombre_predictor), pch = 1
  )
  abline(h = 0, col = "red", lty = 2)

  mtext(paste("Diagnostico", nombre_modelo), outer = TRUE,
        cex = 1.15, font = 2)
  dev.off()
  ruta_grafico
}

rutas_diagnosticos <- mapply(
  guardar_diagnostico,
  modelo = modelos_seleccion,
  nombre_modelo = names(modelos_seleccion),
  SIMPLIFY = TRUE,
  USE.NAMES = TRUE
)

# Visualizacion de los diagnosticos en el panel Plots de RStudio.
mostrar_diagnostico <- function(modelo, nombre_modelo) {
  residuos <- rstandard(modelo)
  ajustados <- fitted(modelo)
  marco <- model.frame(modelo)
  predictor_principal <- marco[[2]]
  nombre_predictor <- names(marco)[2]

  par(mfrow = c(2, 2), mar = c(4.2, 4.2, 3, 1), oma = c(0, 0, 2, 0))
  plot(
    ajustados, residuos,
    xlab = "Valores ajustados", ylab = "Residuos estudentizados",
    main = "Residuos vs. ajustados", pch = 1
  )
  abline(h = 0, col = "red", lty = 2)
  qqnorm(residuos, main = "Grafico de probabilidad normal", pch = 1)
  qqline(residuos, col = "red", lwd = 2)
  hist(
    residuos, breaks = "FD", col = "lightblue", border = "white",
    main = "Histograma de residuos", xlab = "Residuos estudentizados"
  )
  plot(
    predictor_principal, residuos,
    xlab = nombre_predictor, ylab = "Residuos estudentizados",
    main = paste("Residuos vs.", nombre_predictor), pch = 1
  )
  abline(h = 0, col = "red", lty = 2)
  mtext(paste("Diagnostico", nombre_modelo), outer = TRUE,
        cex = 1.15, font = 2)
}

if (interactive()) {
  configuracion_grafica <- par(no.readonly = TRUE)
  for (nombre in names(modelos_seleccion)) {
    mostrar_diagnostico(modelos_seleccion[[nombre]], nombre)
  }
  par(configuracion_grafica)
  cat(paste(
    "\nLos diagnosticos M1-M6 estan disponibles en el panel Plots.",
    "Use Previous Plot y Next Plot para recorrerlos.\n"
  ))
}

coeficientes <- as.data.frame(coef(summary(modelo_final)))
coeficientes$Parametro <- rownames(coeficientes)
rownames(coeficientes) <- NULL
coeficientes <- coeficientes[, c(5, 1:4)]

resumen_modelo <- data.frame(
  N = nobs(modelo_final),
  R2 = summary(modelo_final)$r.squared,
  R2_ajustado = summary(modelo_final)$adj.r.squared,
  F = unname(summary(modelo_final)$fstatistic[1]),
  GL1 = unname(summary(modelo_final)$fstatistic[2]),
  GL2 = unname(summary(modelo_final)$fstatistic[3]),
  Valor_p_global = pf(summary(modelo_final)$fstatistic[1],
                      summary(modelo_final)$fstatistic[2],
                      summary(modelo_final)$fstatistic[3], lower.tail = FALSE)
)

# Predicciones para perfiles representativos del conjunto de datos.
perfiles_prediccion <- data.frame(
  Area = rep(c(70, 90, 120), each = 2),
  Room = rep(c(2, 2, 3), each = 2),
  Parking = factor(
    rep(c("Sin estacionamiento", "Con estacionamiento"), 3),
    levels = levels(datos_modelo$Parking)
  )
)

prediccion_log <- predict(
  modelo_final,
  newdata = perfiles_prediccion,
  interval = "prediction",
  level = 0.95
)

tabla_predicciones <- cbind(
  perfiles_prediccion,
  Prediccion_USD = exp(prediccion_log[, "fit"]),
  Limite_inferior_95_USD = exp(prediccion_log[, "lwr"]),
  Limite_superior_95_USD = exp(prediccion_log[, "upr"])
)

# Graficos de residuos del modelo final.
datos_usados_modelo <- model.frame(modelo_final)
log_area_usada <- datos_usados_modelo[["log(Area)"]]
residuos_estudentizados <- rstandard(modelo_final)

# Comprobacion de forma funcional para cada predictor.
png(file.path(carpeta_diagnosticos, "02_linealidad_features.png"),
    1400, 1000, res = 150)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
plot(fitted(modelo_final), residuos_estudentizados,
     xlab = "Valores ajustados", ylab = "Residuos estudentizados",
     main = "Residuos vs. ajustados")
abline(h = 0, col = "black", lty = 2)
plot(log(datos_modelo$Area), residuos_estudentizados,
     xlab = "log(Area)", ylab = "Residuos estudentizados",
     main = "Forma funcional de log(Area)")
abline(h = 0, col = "black", lty = 2)
plot(datos_modelo$Room, residuos_estudentizados,
     xlab = "Room", ylab = "Residuos estudentizados",
     main = "Forma funcional de Room")
abline(h = 0, col = "black", lty = 2)
boxplot(residuos_estudentizados ~ datos_modelo$Parking,
        xlab = "Parking", ylab = "Residuos estudentizados",
        main = "Residuos por Parking", col = "white")
abline(h = 0, col = "black", lty = 2)
dev.off()

png(file.path(carpeta_diagnosticos, "01_diagnostico_rlm.png"), 1400, 1000, res = 150)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1), oma = c(0, 0, 2, 0))
plot(fitted(modelo_final), residuos_estudentizados,
     xlab = "Valores ajustados", ylab = "Residuos estudentizados",
     main = "Residuos vs. ajustados")
abline(h = 0, col = "red", lty = 2)
plot(log_area_usada, residuos_estudentizados,
     xlab = "log(Area)", ylab = "Residuos estudentizados",
     main = "Residuos vs. log(Area)")
abline(h = 0, col = "red", lty = 2)
hist(residuos_estudentizados, main = "Histograma de residuos",
     xlab = "Residuos estudentizados", col = "lightblue")
qqnorm(residuos_estudentizados, main = "Grafico de probabilidad normal")
qqline(residuos_estudentizados, col = "red", lwd = 2)
mtext("Diagnostico del modelo final", outer = TRUE, cex = 1.15)
dev.off()

# ============================================================
# 2. ANOVA DE UN FACTOR CON EFECTOS FIJOS
# ============================================================

# Se usa la misma respuesta transformada y la misma categorica de la RLM.
modelo_anova <- aov(log(`Price(USD)`) ~ Parking, data = datos_modelo)
tabla_anova <- summary(modelo_anova)[[1]]

# Igualdad de varianzas.
bartlett <- bartlett.test(log(`Price(USD)`) ~ Parking, data = datos_modelo)

# Comparacion no parametrica entre los dos grupos.
mann_parking <- wilcox.test(log(`Price(USD)`) ~ Parking,
                            data = datos_modelo, exact = FALSE)

comparacion_no_ajustada <- aggregate(
  datos_modelo[["Price(USD)"]], list(Parking = datos_modelo$Parking), mean
)
names(comparacion_no_ajustada)[2] <- "Media_Price_USD"

beta_parking <- coef(modelo_final)["ParkingCon estacionamiento"]
efecto_ajustado_porcentaje <- 100 * (exp(beta_parking) - 1)
media_sin_parking <- comparacion_no_ajustada$Media_Price_USD[
  comparacion_no_ajustada$Parking == "Sin estacionamiento"
]
media_con_parking <- comparacion_no_ajustada$Media_Price_USD[
  comparacion_no_ajustada$Parking == "Con estacionamiento"
]
efecto_no_ajustado_porcentaje <- 100 *
  (media_con_parking / media_sin_parking - 1)

contraste_no_ajustado_ajustado <- data.frame(
  Comparacion = c("Diferencia no ajustada", "Efecto ajustado por Area y Room"),
  Porcentaje = unname(c(efecto_no_ajustado_porcentaje,
                        efecto_ajustado_porcentaje))
)

resumen_anova <- data.frame(
  Procedimiento = c("ANOVA clasico", "Bartlett", "Mann-Whitney"),
  Valor_p = c(tabla_anova$`Pr(>F)`[1], bartlett$p.value,
              mann_parking$p.value),
  Decision = decision(c(tabla_anova$`Pr(>F)`[1], bartlett$p.value,
                        mann_parking$p.value))
)

# ============================================================
# 3. PRUEBAS COMPLEMENTARIAS
# ============================================================

# 3.1 Media poblacional frente a un valor documentado.
# En julio de 2020 se reporto un precio promedio de 886 USD por m2 en
# Teheran, con base en cifras del Banco Central de Iran.
# Fuente: https://www.hic-mena.org/activitydetails.php?id=pnBnZg%3D%3D
precio_referencia_m2 <- 886
superficie_referencia <- 100
precio_referencia_100m2 <- precio_referencia_m2 * superficie_referencia
filas_100 <- which(
  !is.na(datos_modelo$Area) &
    datos_modelo$Area >= 95 & datos_modelo$Area <= 105 &
    !is.na(datos_modelo[["Price(USD)"]])
)
sub_100 <- datos_modelo[filas_100, , drop = FALSE]
prueba_una_media <- t.test(
  sub_100[["Price(USD)"]],
  mu = precio_referencia_100m2
)

comparacion_referencia <- data.frame(
  Periodo_referencia = "Julio de 2020",
  Precio_referencia_USD_m2 = precio_referencia_m2,
  Superficie_de_comparacion_m2 = superficie_referencia,
  Precio_referencia_USD = precio_referencia_100m2,
  N_dataset = nrow(sub_100),
  Precio_promedio_dataset_USD = mean(sub_100[["Price(USD)"]], na.rm = TRUE),
  Diferencia_USD = mean(sub_100[["Price(USD)"]], na.rm = TRUE) -
    precio_referencia_100m2,
  Valor_p = prueba_una_media$p.value,
  Fuente = "Housing and Land Rights Network; datos del Banco Central de Iran"
)

# 3.2 Comparacion de Area entre dos grupos independientes.
prueba_area_parking <- wilcox.test(Area ~ Parking, data = datos_modelo,
                                  exact = FALSE)

# 3.3 Bondad de ajuste chi-cuadrado: Room frente a Poisson.
# Se agrupa 5 o mas para mantener frecuencias esperadas suficientes.
room_valido <- datos_modelo$Room[!is.na(datos_modelo$Room)]
room_grupo <- ifelse(room_valido >= 5, "5+", as.character(room_valido))
n <- length(room_grupo)
lambda <- mean(room_valido)
categorias <- c("0", "1", "2", "3", "4", "5+")
observadas <- table(factor(room_grupo, levels = categorias))
probabilidades <- c(dpois(0:4, lambda), ppois(4, lambda, lower.tail = FALSE))
esperadas <- n * probabilidades
if (any(!is.finite(esperadas)) || any(esperadas < 5)) {
  stop("No se cumplen las frecuencias esperadas para la prueba chi-cuadrado.")
}
chi2 <- sum((observadas - esperadas)^2 / esperadas)
# k - m - 1: seis categorias y un parametro estimado.
gl_chi2 <- length(categorias) - 1 - 1
p_chi2 <- pchisq(chi2, df = gl_chi2, lower.tail = FALSE)
bondad_poisson <- data.frame(
  Categoria = categorias,
  Observada = as.numeric(observadas),
  Esperada = as.numeric(esperadas)
)

resumen_pruebas <- data.frame(
  Prueba = c("t de una media", "Mann-Whitney: Area por Parking",
             "Chi-cuadrado: Room frente a Poisson"),
  Estadistico = c(unname(prueba_una_media$statistic),
                  unname(prueba_area_parking$statistic), chi2),
  Valor_p = c(prueba_una_media$p.value, prueba_area_parking$p.value, p_chi2),
  Decision = decision(c(prueba_una_media$p.value,
                        prueba_area_parking$p.value, p_chi2))
)

# ============================================================
# 4. EXPORTACION Y RESULTADOS EN CONSOLA
# ============================================================

write.csv(comparacion_seis_modelos,
          file.path(carpeta_clase, "comparacion_seis_modelos.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(comparacion_predictores,
          file.path(carpeta_clase, "comparacion_modelos_reducidos.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(pruebas_aporte_predictores,
          file.path(carpeta_clase, "pruebas_aporte_predictores.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(resumen_modelo,
          file.path(carpeta_clase, "resumen_modelo_final.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(coeficientes, file.path(carpeta_clase, "coeficientes_modelo_final.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(tabla_predicciones,
          file.path(carpeta_clase, "tabla_predicciones.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(resumen_anova, file.path(carpeta_clase, "anova_y_supuestos.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(contraste_no_ajustado_ajustado,
          file.path(carpeta_clase, "parking_no_ajustado_vs_ajustado.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(resumen_pruebas, file.path(carpeta_clase, "pruebas_complementarias.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(comparacion_referencia,
          file.path(carpeta_clase, "comparacion_precio_referencia.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(bondad_poisson, file.path(carpeta_clase, "bondad_poisson.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

cat("\n--- PROCESO DE SELECCION: SEIS MODELOS ---\n")
print(comparacion_seis_modelos)
cat("\n--- GRAFICOS DE DIAGNOSTICO M1-M6 ---\n")
print(normalizePath(rutas_diagnosticos, winslash = "/"))
cat("\n--- COMPARACION DE PREDICTORES ---\n")
print(comparacion_predictores)
cat("\n--- APORTE PARCIAL DE CADA PREDICTOR ---\n")
print(pruebas_aporte_predictores)
cat("\n--- MODELO FINAL M6 ---\n")
print(summary(modelo_final))
cat("\n--- PREDICCIONES PARA PERFILES REPRESENTATIVOS ---\n")
print(tabla_predicciones)
cat("\n--- ANOVA ---\n"); print(tabla_anova)
cat("\n--- PRUEBAS DE VARIANZAS Y ALTERNATIVA NO PARAMETRICA ---\n")
print(resumen_anova)
cat("\n--- PARKING: RESULTADO NO AJUSTADO Y AJUSTADO ---\n")
print(contraste_no_ajustado_ajustado)
cat("\n--- TRES PRUEBAS COMPLEMENTARIAS ---\n"); print(resumen_pruebas)
cat("\n--- COMPARACION CON PRECIO EXTERNO ---\n")
print(comparacion_referencia)
cat("\nFrecuencia esperada minima en chi-cuadrado: ", min(esperadas), "\n")
cat("\nArchivos guardados en: ", carpeta_clase, "\n")
cat("\nEl analisis inferencial finalizo correctamente.\n")
