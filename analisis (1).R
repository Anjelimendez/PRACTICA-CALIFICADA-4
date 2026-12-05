# Practica calificada: horas semanales de practica con R y puntaje
# Ejecutar desde la raiz del proyecto: source("analisis.R")

options(stringsAsFactors = FALSE)

# 1. Importacion usando una ruta relativa a la raiz del repositorio
archivo <- file.path("datos", "practica.csv")
if (!file.exists(archivo)) {
  stop("No se encuentra datos/practica.csv. Abra RStudio en la raiz del proyecto.")
}
datos <- read.csv(archivo, na.strings = "NA", check.names = FALSE)

# 2. Validaciones de estructura, identificadores y rangos
columnas_esperadas <- c("id", "horas", "puntaje")
stopifnot(identical(names(datos), columnas_esperadas))
stopifnot(nrow(datos) > 0L, !anyNA(datos$id), all(nzchar(datos$id)))
stopifnot(!anyDuplicated(datos$id))
stopifnot(is.numeric(datos$horas), is.numeric(datos$puntaje))
stopifnot(all(datos$horas[!is.na(datos$horas)] >= 0))
stopifnot(all(datos$puntaje[!is.na(datos$puntaje)] >= 0 & datos$puntaje[!is.na(datos$puntaje)] <= 20))

# Para analizar una correlacion se requieren pares completos en ambas variables.
pares <- datos[complete.cases(datos[, c("horas", "puntaje")]), ]
excluidos <- datos[!complete.cases(datos[, c("horas", "puntaje")]), ]
n_recibidos <- nrow(datos)
n_analizados <- nrow(pares)
if (n_analizados < 3L) stop("Se requieren al menos tres pares completos.")

# 3. Descriptivos muestrales (sd() usa divisor n - 1)
resumen <- data.frame(
  variable = c("horas", "puntaje"),
  n = c(n_analizados, n_analizados),
  media = c(mean(pares$horas), mean(pares$puntaje)),
  desviacion_estandar_muestral = c(sd(pares$horas), sd(pares$puntaje))
)

# 4. Dispersogramа
if (!dir.exists("resultados")) dir.create("resultados", recursive = TRUE)
png(file.path("resultados", "dispersion.png"), width = 1200, height = 900, res = 150)
plot(pares$horas, pares$puntaje,
     xlab = "Horas semanales de practica con R",
     ylab = "Puntaje en evaluacion (0-20)",
     main = "Horas de practica y puntaje de estadistica",
     pch = 19, col = "#176B87")
abline(lm(puntaje ~ horas, data = pares), col = "#C44536", lwd = 2)
dev.off()

# 5. Prueba bilateral de correlacion de Pearson, alfa = 0.05
prueba <- cor.test(pares$horas, pares$puntaje,
                   method = "pearson", alternative = "two.sided",
                   conf.level = 0.95)
r <- unname(prueba$estimate)
p <- prueba$p.value
ic <- prueba$conf.int
alfa <- 0.05
decision <- if (p < alfa) "Se rechaza H0" else "No se rechaza H0"

# 6. Archivos de resultados solicitados
write.csv(resumen, file.path("resultados", "resumen.csv"), row.names = FALSE)

lineas_cor <- c(
  "Correlacion de Pearson bilateral",
  sprintf("Registros recibidos: %d", n_recibidos),
  sprintf("Pares completos analizados: %d", n_analizados),
  sprintf("Registro(s) excluido(s): %s", if (nrow(excluidos)) paste(excluidos$id, collapse = ", ") else "ninguno"),
  sprintf("H0: rho = 0; H1: rho != 0; alfa = %.2f", alfa),
  sprintf("n = %d", n_analizados),
  sprintf("r = %.6f", r),
  sprintf("p = %.8g", p),
  sprintf("IC del 95%% para rho: [%.6f, %.6f]", ic[1], ic[2]),
  decision,
  "Interpretacion: asociacion lineal positiva, muy fuerte y estadisticamente significativa en estos datos simulados.",
  "Alcance: el resultado describe asociacion, no demuestra causalidad ni permite generalizar mas alla de estos datos simulados."
)
writeLines(lineas_cor, file.path("resultados", "correlacion.txt"))

# Informacion de ejecucion para documentar versiones y reproducibilidad.
sink(file.path("resultados", "sesion.txt"))
cat("Ejecucion de analisis.R\n")
cat("Fecha/hora: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n", sep = "")
cat("Directorio de trabajo: ", normalizePath(getwd()), "\n\n", sep = "")
print(sessionInfo())
sink()

cat(sprintf("Listo: recibidos=%d, analizados=%d, excluido(s)=%s, n=%d, r=%.6f, p=%.8g\n",
            n_recibidos, n_analizados,
            if (nrow(excluidos)) paste(excluidos$id, collapse = ",") else "ninguno",
            n_analizados, r, p))
