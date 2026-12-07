# =============================================================================
# herramienta_E3.R - Herramienta de riesgo del E3 (Parte B)
# Autor: Lucas Bennett Squella     RUT: 21556442-8
#
# Uso:  Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ej.:  Rscript herramienta_E3.R ../base_E3 21556442-8 salida
# En RStudio: abra el archivo y use Source; sin argumentos usa los 3 valores de la línea 'args <- c(...)'.
#
# Toma la cartera del RUT desde carteras_E3.csv y ejecuta, sobre una COPIA de los datos,
# mis tres programas de los desafios (src/desafio4.R, desafio5.R y desafio6.R, sin cambios).
# Junta las 30 metricas pedidas en <carpeta_salida>/resultados_E3.csv (metrica,valor).
# No modifica la carpeta de datos y no usa rutas fijas. Solo R base.
# =============================================================================
# --- carpeta de este programa (con Rscript, con Source de RStudio o con source()) ---
carpeta_script <- function() {
  f <- sub("^--file=", "", commandArgs(FALSE)[grepl("^--file=", commandArgs(FALSE))])
  if (length(f)) return(dirname(normalizePath(f[1])))
  of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(of)) return(dirname(normalizePath(of)))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
    return(dirname(rstudioapi::getSourceEditorContext()$path))
  getwd()
}
aqui <- carpeta_script()
args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) {      # al usar Source en RStudio (sin argumentos): edite estas 3 líneas
  setwd(aqui)
  args <- c("../base_E3",     # carpeta de datos
            "21556442-8",     # RUT
            "salida")         # carpeta de salida
}
if (length(args) != 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
datos <- normalizePath(args[1], mustWork = TRUE)
rut_in <- args[2]
dir.create(args[3], recursive = TRUE, showWarnings = FALSE)
salida <- normalizePath(args[3], mustWork = TRUE)

# --- carpeta donde estan mis tres programas (junto a esta herramienta, en src/) ---
src <- file.path(aqui, "src")
for (s in c("desafio4.R", "desafio5.R", "desafio6.R"))
  if (!file.exists(file.path(src, s))) stop("Falta ", file.path(src, s))

# --- RUT: se acepta con o sin puntos y guion, K en mayuscula o minuscula ---
norm_rut <- function(x) {
  x <- toupper(gsub("[^0-9Kk]", "", x))
  if (nchar(x) < 2) return(x)
  paste0(substr(x, 1, nchar(x) - 1), "-", substr(x, nchar(x), nchar(x)))
}
rut <- norm_rut(rut_in)

# --- cartera del RUT ---
cf <- file.path(datos, "carteras_E3.csv")
if (!file.exists(cf)) stop("No existe ", cf)
ca_ <- read.csv(cf, colClasses = c("character", "character", "numeric"), strip.white = TRUE)
ca_$rut <- vapply(ca_$rut, norm_rut, "")
cart <- ca_[ca_$rut == rut, c("id", "peso")]
if (nrow(cart) == 0) stop("El RUT ", rut, " no esta en carteras_E3.csv")
if (anyNA(cart$peso) || abs(sum(cart$peso) - 1) > 1e-6)
  warning("Los pesos de la cartera suman ", sum(cart$peso), " (no 1)")
cat(sprintf("RUT %s: cartera de %d emisores (suma de pesos %.4f)\n", rut, nrow(cart), sum(cart$peso)))

# --- carpeta de trabajo: copia de los datos + la cartera del RUT (no se toca <carpeta_datos>) ---
trab <- file.path(salida, "trabajo")
unlink(trab, recursive = TRUE); dir.create(trab, showWarnings = FALSE)
necesarios <- c("maestro_emisores.csv", "precios_SCL.csv", "precios_NYC.csv", "tipo_cambio.csv",
                "eventos_corporativos.csv", "salidas_de_bolsa.csv", "parametros_riesgo.csv",
                "tasas_mercado.csv", "bonos_fondo.csv", "parametros_D5.csv",
                "tbill_3m.csv", "parametros_D6.csv")
falta <- necesarios[!file.exists(file.path(datos, necesarios))]
if (length(falta)) stop("Faltan archivos de datos: ", paste(falta, collapse = ", "))
invisible(file.copy(file.path(datos, necesarios), trab))
write.csv(cart, file.path(trab, "cartera.csv"), row.names = FALSE, quote = FALSE)

# --- ejecutar los tres desafios en la carpeta de trabajo ---
rs <- file.path(R.home("bin"), "Rscript")
ant <- setwd(trab)   # (se vuelve a esta carpeta con setwd(ant) al terminar los tres programas)
for (s in c("desafio4.R", "desafio5.R", "desafio6.R")) {
  t0 <- Sys.time(); cat("Ejecutando", s, "...\n")
  # se copia el programa a la carpeta de trabajo y se llama con nombre relativo
  # (evita problemas con rutas que traen tildes o espacios)
  file.copy(file.path(src, s), s, overwrite = TRUE)
  st <- system2(rs, s, stdout = paste0(s, ".log"), stderr = paste0(s, ".log"))
  if (!identical(st, 0L)) stop(s, " termino con error; ver ", file.path(trab, paste0(s, ".log")))
  cat(sprintf("  listo en %.0f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
setwd(ant)

# --- juntar las 30 metricas, en el orden pedido ---
leer <- function(a) {
  x <- read.csv(file.path(trab, a), stringsAsFactors = FALSE)
  setNames(as.numeric(x$valor), x$metrica)
}
r4 <- leer("riesgo.csv"); r5 <- leer("resultados_D5.csv"); r6 <- leer("resultados_D6.csv")
m4 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL",
        "BT_INCUMPL_HIST", "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO")
m5 <- c("R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
        "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL")
m6 <- c("T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
        "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
tomar <- function(v, m, de) {
  if (!all(m %in% names(v))) stop("En ", de, " faltan: ", paste(setdiff(m, names(v)), collapse = ", "))
  v[m]
}
val <- c(tomar(r4, m4, "riesgo.csv"), tomar(r5, m5, "resultados_D5.csv"), tomar(r6, m6, "resultados_D6.csv"))
if (!all(is.finite(val))) stop("Hay metricas no numericas: ", paste(names(val)[!is.finite(val)], collapse = ", "))
res <- data.frame(metrica = names(val),
                  valor = vapply(unname(val), function(x) format(x, digits = 15, scientific = FALSE, trim = TRUE), ""))
write.csv(res, file.path(salida, "resultados_E3.csv"), row.names = FALSE, quote = FALSE)

# --- dejar las salidas completas de cada desafio y borrar la copia de los datos ---
dest <- file.path(salida, "desafios"); dir.create(dest, showWarnings = FALSE)
completas <- c("riesgo.csv", "backtest.csv", "calidad_datos.csv", "resultados_D5.csv", "calidad_tasas.csv",
               "resultados_D6.csv", "calidad_D6.csv", "cartera.csv")
invisible(file.copy(file.path(trab, completas[file.exists(file.path(trab, completas))]), dest, overwrite = TRUE))
unlink(trab, recursive = TRUE)
cat("\nListo: ", file.path(salida, "resultados_E3.csv"), " (", nrow(res), " metricas)\n", sep = "")
print(res, row.names = FALSE)
