# =============================================================================
# herramienta_E3.R - Herramienta de riesgo de cartera (FIN443, E3 Parte B)
# Autora: Maite Calvo (RUT 21494696-3)
# Uso:   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Une las piezas de los desafios 4 (riesgo y backtest del VaR), 5 (cobertura con opciones y riesgo
# de tasas) y 6 (habilidad o suerte, GARCH) y escribe <carpeta_salida>/resultados_E3.csv (30 metricas).
# No modifica la carpeta de datos: copia los archivos a una carpeta de trabajo temporal.
# =============================================================================
t0 <- Sys.time()
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
datos  <- normalizePath(a[1], mustWork = TRUE)
rut    <- trimws(a[2])
salida <- a[3]
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
salida <- normalizePath(salida, mustWork = TRUE)

# Carpeta donde esta este script (para encontrar las piezas en R/)
arg_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
base_dir <- if (length(arg_file)) dirname(normalizePath(sub("^--file=", "", arg_file[1]))) else getwd()
piezas <- file.path(base_dir, "R")

# 1. Cartera del RUT (acepta el RUT con o sin puntos y con o sin guion)
limpia <- function(x) toupper(gsub("[^0-9kK]", "", x))
carts <- read.csv(file.path(datos, "carteras_E3.csv"), colClasses = "character", strip.white = TRUE)
mia <- carts[limpia(carts[[1]]) == limpia(rut), ]
if (!nrow(mia)) stop("El RUT ", rut, " no esta en carteras_E3.csv")
cartera <- data.frame(id = trimws(mia[[2]]), peso = as.numeric(gsub(",", ".", mia[[3]])))

# 2. Carpeta de trabajo temporal con una copia de los datos y la cartera
trabajo <- file.path(tempdir(), paste0("trabajo_E3_", format(Sys.time(), "%H%M%OS3")))
dir.create(trabajo, recursive = TRUE)
archivos <- c("maestro_emisores.csv", "precios_SCL.csv", "precios_NYC.csv", "tipo_cambio.csv",
  "eventos_corporativos.csv", "salidas_de_bolsa.csv", "parametros_riesgo.csv", "tasas_mercado.csv",
  "bonos_fondo.csv", "parametros_D5.csv", "tbill_3m.csv", "parametros_D6.csv")
falta <- archivos[!file.exists(file.path(datos, archivos))]
if (length(falta)) stop("Faltan archivos en la carpeta de datos: ", paste(falta, collapse = ", "))
invisible(file.copy(file.path(datos, archivos), trabajo, overwrite = TRUE))
write.csv(cartera, file.path(trabajo, "cartera.csv"), row.names = FALSE)

# 3. Correr cada pieza en la carpeta de trabajo (cada una en su propio entorno)
correr <- function(script) {
  cat("\n==== ", basename(script), " ====\n", sep = "")
  dir_ant <- getwd(); on.exit(setwd(dir_ant))
  setwd(trabajo)
  sys.source(script, envir = new.env(parent = globalenv()))
}
correr(file.path(piezas, "d4_riesgo.R"))            # escribe riesgo.csv, backtest.csv, calidad_datos.csv
correr(file.path(piezas, "d5_cobertura_tasas.R"))   # escribe resultados_D5.csv, calidad_tasas.csv
correr(file.path(piezas, "d6_habilidad.R"))         # escribe resultados_D6.csv, calidad_D6.csv

# 4. Juntar las 30 metricas en el orden de metricas_E3.csv
lee <- function(f) { x <- read.csv(file.path(trabajo, f)); setNames(x[[2]], x[[1]]) }
todo <- c(lee("riesgo.csv"), lee("resultados_D5.csv"), lee("resultados_D6.csv"))
esp <- c("N_DIAS","RET_ACUM","VAR_HIST","ES_HIST","VAR_NORMAL","ES_NORMAL","BT_INCUMPL_HIST","KUPIEC_PVALOR",
  "CHRIST_PVALOR_CC","BETA_MERCADO","R_T","Q_DIVIDENDOS","SIGMA_HIST","BS_PUT","PUT_DELTA","COLLAR_K_CALL",
  "VALOR_BONOS","DURACION_MOD","CONVEXIDAD","CAMBIO_SHOCK_REAL","T_CLASICO","T_NW","ALFA_ANUAL","T_ALFA_NW",
  "GARCH_ALFA","GARCH_BETA","QLIKE_HIST","QLIKE_EWMA","QLIKE_GARCH","MEJOR_MODELO")
if (any(!esp %in% names(todo))) stop("Faltan metricas: ", paste(esp[!esp %in% names(todo)], collapse = ", "))
res <- data.frame(metrica = esp, valor = unname(todo[esp]))
write.csv(res, file.path(salida, "resultados_E3.csv"), row.names = FALSE)

# 5. Copiar tambien las salidas completas de cada pieza
otras <- c("riesgo.csv", "backtest.csv", "calidad_datos.csv", "resultados_D5.csv", "calidad_tasas.csv",
  "resultados_D6.csv", "calidad_D6.csv")
invisible(file.copy(file.path(trabajo, otras[file.exists(file.path(trabajo, otras))]), salida, overwrite = TRUE))
unlink(trabajo, recursive = TRUE)
cat("\n"); print(res, digits = 6)
cat(sprintf("\nListo en %.0f segundos. Resultados en: %s\n", as.numeric(difftime(Sys.time(), t0, units = "secs")), salida))
