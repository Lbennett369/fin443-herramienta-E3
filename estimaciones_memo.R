# =============================================================================
# estimaciones_memo.R - Cálculo de las dos estimaciones propias de la sección 2 del memo
# (pago esperado de la put y de la call del collar). NO forman parte de las 30 métricas.
#
# Uso:  Rscript estimaciones_memo.R <resultados_E3.csv> <carpeta_datos>
# Ej.:  Rscript estimaciones_memo.R salida/resultados_E3.csv ../base_E3
#
# Qué calcula: bajo el mundo REAL (no neutral al riesgo), el pago esperado a 6 meses de
#   - la put (K = 97):        E[ max(K - S_T, 0) ]
#   - la call del collar:     E[ max(S_T - Kc, 0) ]   (la que se vende y se cede)
# con S_T lognormal, S_0 = 100.
#
# Supuestos (míos, el enunciado no los fija):
#   1. Deriva: la mediana de S_T crece a la tasa histórica anual de la cartera,
#      g = (1 + RET_ACUM)^(252 / N_DIAS) - 1  (retorno compuesto, 252 días por año).
#      Por eso ln(S_T/S_0) ~ N(mu, sd^2) con mu = ln(1 + g) * T.
#   2. Volatilidad: la histórica del D5, SIGMA_HIST (anual), sd = SIGMA_HIST * sqrt(T).
#   3. T = 0,5 años (parametros_D5.csv). Sin descuento de los pagos esperados (sesgo pequeño).
#   4. La historia es del pasado: el resultado solo ilustra el orden de magnitud.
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
a <- commandArgs(TRUE)
if (length(a) == 0) {         # al usar Source en RStudio (sin argumentos): edite estas 2 líneas
  setwd(carpeta_script())
  a <- c("salida/resultados_E3.csv",   # salida de la herramienta
         "../base_E3")                  # carpeta de datos
}
if (length(a) < 2) stop("Uso: Rscript estimaciones_memo.R <resultados_E3.csv> <carpeta_datos>")
r <- read.csv(a[1], stringsAsFactors = FALSE); m <- setNames(as.numeric(r$valor), r$metrica)
p <- read.csv(file.path(a[2], "parametros_D5.csv"))
S0 <- p$S0; K <- p$k_put * S0; TT <- p$T; Kc <- m[["COLLAR_K_CALL"]]

g  <- (1 + m[["RET_ACUM"]])^(252 / m[["N_DIAS"]]) - 1
mu <- log(1 + g) * TT
sd <- m[["SIGMA_HIST"]] * sqrt(TT)
ES <- S0 * exp(mu + sd^2 / 2)                      # E[S_T]

d_put  <- (log(K  / S0) - mu) / sd
d_call <- (log(Kc / S0) - mu) / sd
pago_put  <- K * pnorm(d_put) - ES * pnorm(d_put - sd)
pago_call <- ES * pnorm(sd - d_call) - Kc * pnorm(-d_call)
prima <- m[["BS_PUT"]]

cat(sprintf("Deriva histórica anual g = %.4f ; sigma historica = %.4f ; T = %.1f\n", g, m[["SIGMA_HIST"]], TT))
cat(sprintf("Prima de la put (Black-Scholes)             : %.3f\n", prima))
cat(sprintf("Pago esperado de la put (K = %.0f)           : %.3f   (prob. real de ejercicio %.3f)\n", K, pago_put, pnorm(d_put)))
cat(sprintf("Costo neto esperado de la put (prima - pago): %.3f\n", prima - pago_put))
cat(sprintf("Pago esperado de la call cedida (Kc = %.2f): %.3f   (prob. real S_T > Kc: %.3f)\n", Kc, pago_call, 1 - pnorm(d_call)))
