# =============================================================================
# FIN443 - E3 Parte B | herramienta_E3.R
# Benjamin Allendes Torrealba
# Une las piezas del D4 (riesgo y backtest del VaR), D5 (cobertura con opciones y riesgo de tasas)
# y D6 (habilidad o suerte: Newey-West y GARCH) en un solo comando:
#   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Escribe <carpeta_salida>/resultados_E3.csv (30 métricas) y las salidas completas de cada pieza.
# Solo R base. No modifica la carpeta de datos: trabaja sobre una copia en una carpeta temporal.
# =============================================================================
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
datos  <- normalizePath(a[1], mustWork = TRUE)
rut    <- a[2]
salida <- a[3]
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
salida <- normalizePath(salida, mustWork = TRUE)

# Carpeta del propio script (para encontrar codigo/ sin rutas fijas)
arg_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
raiz <- if (length(arg_file)) dirname(normalizePath(sub("^--file=", "", arg_file[1]))) else getwd()
cod  <- if (file.exists(file.path(raiz, "desafio4.R"))) raiz else file.path(raiz, "codigo")   # desafio*.R junto al script o en codigo/
rscript <- file.path(R.home("bin"), "Rscript")

# ---- 1. Cartera del RUT -------------------------------------------------------
norm_rut <- function(x) toupper(gsub("[^0-9kK]", "", x))
ce <- read.csv(file.path(datos, "carteras_E3.csv"), colClasses = "character", strip.white = TRUE)
names(ce) <- tolower(trimws(names(ce)))
mia <- ce[norm_rut(ce$rut) == norm_rut(rut), ]
if (nrow(mia) == 0) stop("El RUT ", rut, " no está en carteras_E3.csv")
peso <- as.numeric(gsub(",", ".", mia$peso))
cart <- data.frame(id = trimws(mia$id), peso = peso)
cat(sprintf("Cartera de %s: %d emisores, pesos suman %.6f\n", rut, nrow(cart), sum(peso)))

# ---- 2. Carpeta de trabajo con una COPIA de los datos ------------------------------
trab <- file.path(tempdir(), paste0("trabajo_E3_", format(Sys.time(), "%H%M%S")))
dir.create(trab, recursive = TRUE)
archivos <- c("maestro_emisores.csv", "precios_SCL.csv", "precios_NYC.csv", "tipo_cambio.csv",
              "eventos_corporativos.csv", "salidas_de_bolsa.csv", "parametros_riesgo.csv",
              "tasas_mercado.csv", "bonos_fondo.csv", "parametros_D5.csv", "tbill_3m.csv", "parametros_D6.csv")
falta <- archivos[!file.exists(file.path(datos, archivos))]
if (length(falta)) stop("Faltan en la carpeta de datos: ", paste(falta, collapse = ", "))
invisible(file.copy(file.path(datos, archivos), trab, overwrite = TRUE))
write.csv(cart, file.path(trab, "cartera.csv"), row.names = FALSE)

# ---- 3. Ejecutar cada pieza en la carpeta de trabajo -------------------------------
corre <- function(prog) {
  cat("Ejecutando", prog, "...\n"); t0 <- Sys.time()
  old <- setwd(trab); on.exit(setwd(old))
  st <- system2(rscript, shQuote(file.path(cod, prog)))
  if (st != 0) stop(prog, " terminó con error")
  cat(sprintf("  listo en %.0f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
corre("desafio4.R"); corre("desafio5.R"); corre("desafio6.R")

# ---- 4. Juntar las 30 métricas ----------------------------------------------------
lee <- function(f) { x <- read.csv(file.path(trab, f), stringsAsFactors = FALSE); setNames(as.numeric(x[[2]]), x[[1]]) }
d4 <- lee("riesgo.csv"); d5 <- lee("resultados_D5.csv"); d6 <- lee("resultados_D6.csv")
M4 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST", "KUPIEC_PVALOR",
        "CHRIST_PVALOR_CC", "BETA_MERCADO")
M5 <- c("R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL", "VALOR_BONOS", "DURACION_MOD",
        "CONVEXIDAD", "CAMBIO_SHOCK_REAL")
M6 <- c("T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST", "QLIKE_EWMA",
        "QLIKE_GARCH", "MEJOR_MODELO")
res <- data.frame(metrica = c(M4, M5, M6), valor = c(d4[M4], d5[M5], d6[M6]))
write.csv(res, file.path(salida, "resultados_E3.csv"), row.names = FALSE, quote = FALSE)

# Salidas completas de cada pieza, para revisar
for (f in c("riesgo.csv", "calidad_datos.csv", "backtest.csv", "resultados_D5.csv", "calidad_tasas.csv",
            "resultados_D6.csv", "calidad_D6.csv"))
  if (file.exists(file.path(trab, f))) file.copy(file.path(trab, f), file.path(salida, f), overwrite = TRUE)
unlink(trab, recursive = TRUE)
cat("Listo:", file.path(salida, "resultados_E3.csv"), "\n")
