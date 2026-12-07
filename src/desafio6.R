# =============================================================================
# Desafío 6 - Pieza 5 de la maqueta: ¿habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor?
# Nombre: Lucas Bennett Squella        RUT: 21556442-8
# Uso: Rscript desafio6.R   (en la carpeta con las 6 bases del D4, SU cartera.csv, tbill_3m.csv y parametros_D6.csv)
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
# No usa setwd() ni rutas de su computador: lee y escribe en la carpeta actual.
#
# Supuestos declarados (lo que el enunciado no fija):
#  S1. tbill_3m.csv: se leen las 2 primeras columnas por posición (fecha, tasa). Cualquier valor que no sea
#      número ("." de FRED, vacío, NA, ND) es faltante. Se aceptan punto o coma decimal y separador , ; o tab.
#  S2. Fechas del tbill: se prueban AAAA-MM-DD, MM/DD/AAAA (formato FRED), DD/MM/AAAA y DD-MM-AAAA; con
#      barras se usa DD/MM solo si algún primer campo es > 12. Filas en cualquier orden; si una fecha se
#      repite vale la última cotización válida del archivo.
#  S3. DTB3 se toma siempre en % anual, como dice el enunciado (no se adivina la unidad: tasas de 0,01-0,10%
#      son reales en 2011-2015). rf diaria = DTB3/100/252.
#  S4. Si un día del fondo no tiene ninguna cotización válida anterior, se usa la primera válida posterior
#      (no ocurre con los datos públicos; queda contado en DIAS_FONDO_SIN_TBILL).
#  S5. Varianza histórica = var() con n-1 de los últimos `ventana` retornos hasta t-1 (con media).
#  S6. t de la beta (clásico y NW) prueba beta = 0.
# =============================================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
  setwd(dirname(rstudioapi::getSourceEditorContext()$path))   # solo al correr desde RStudio
par  <- read.csv("parametros_D6.csv", colClasses = c(inicio = "character", fin_estimacion = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
alfa <- par$alfa; v <- par$ventana; lam <- par$lambda; ga4 <- par$garch_alfa_d4; gb4 <- par$garch_beta_d4
inicio <- as.numeric(as.Date(par$inicio)); fin_est <- as.numeric(as.Date(par$fin_estimacion))
z <- qnorm(alfa)
M <- 1e5                                        # para armar claves id*M + fecha

# ===== Lector del D4 (reglas 1 a 7), copiado sin cambios de mi desafio4.R entregado =====
# ---- 1. LEER: cada archivo tal como viene ------------------------------------
maestro <- read.csv("maestro_emisores.csv", colClasses = "character")
maestro$desde <- as.numeric(as.Date(maestro$desde)); maestro$hasta <- as.numeric(as.Date(maestro$hasta))
ids <- unique(maestro$id)                       # un número (código) por emisor
maestro$cod <- match(maestro$id, ids)

# Asigna a cada ticker/fecha el emisor cuyo ticker estaba vigente (desde <= fecha <= hasta)
# Un ticker puede tener varias filas en el maestro (otro emisor o fechas distintas): se prueban por turnos.
asignar_id <- function(tick, fecha, mae) {
  ut <- unique(mae$ticker); tk <- match(tick, ut)
  orden <- ave(seq_len(nrow(mae)), mae$ticker, FUN = seq_along)   # 1ª, 2ª... fila de cada ticker
  out <- rep(NA_integer_, length(tick))
  for (j in seq_len(max(orden))) {
    mj <- mae[orden == j, ]; pos <- match(mj$ticker, ut)
    d <- rep(NA_real_, length(ut)); h <- d; cc <- rep(NA_integer_, length(ut))
    d[pos] <- mj$desde; h[pos] <- mj$hasta; cc[pos] <- mj$cod
    ok <- which(!is.na(tk) & fecha >= d[tk] & fecha <= h[tk])
    out[ok] <- cc[tk[ok]]
  }
  out
}

leer_precios <- function(archivo, sep, dec, formato, bolsa) {
  x <- read.table(archivo, sep = sep, dec = dec, header = TRUE, quote = "", comment.char = "",
                  colClasses = c("character", "character", "numeric", "numeric", "numeric"))
  nfilas <- nrow(x)
  u <- unique(x[[1]]); fecha <- as.numeric(as.Date(u, format = formato))[match(x[[1]], u)]
  fechas_archivo <- sort(unique(fecha))
  ut <- unique(x[[2]]); key <- match(x[[2]], ut) * M + fecha
  # Regla 2: si un par fecha-ticker se repite, vale la fila con version mas alta
  o <- order(key, x[[5]]); k <- key[o]
  last <- o[c(k[-1] != k[-length(k)], TRUE)]
  dup <- nfilas - length(last)
  tick <- x[[2]][last]; fecha <- fecha[last]; px <- x[[3]][last]
  rm(x, key, o, k); invisible(gc(verbose = FALSE))
  id <- asignar_id(tick, fecha, maestro[maestro$bolsa == bolsa, ])   # Regla 3: ticker -> id
  list(nfilas = nfilas, dup = dup, fechas = fechas_archivo,
       id = id, fecha = fecha, px = px, bolsa = bolsa)
}
scl <- leer_precios("precios_SCL.csv", ";", ",", "%d/%m/%Y", "SCL")
nyc <- leer_precios("precios_NYC.csv", ",", ".", "%Y-%m-%d", "NYC")
fondo <- sort(unique(c(scl$fechas, nyc$fechas)))     # Regla 1: dias habiles del fondo
nf <- length(fondo)

tc <- read.table("tipo_cambio.csv", sep = ";", dec = ",", header = TRUE, colClasses = c("character", "numeric"))
tc$f <- as.numeric(as.Date(tc$fecha, format = "%d-%m-%Y"))
tc <- tc[order(tc$f), ]; tc <- tc[!duplicated(tc$f, fromLast = TRUE), ]
ix <- pmax(findInterval(fondo, tc$f), 1)            # Regla 5: ultimo valor disponible anterior
Xfondo <- tc[[2]][ix]
dias_sin_tc <- sum(!(fondo %in% tc$f))

sal <- read.csv("salidas_de_bolsa.csv", sep = ";", dec = ",", colClasses = c("character", "character", "character", "character"))
sal$ud <- as.numeric(as.Date(sal$ultimo_dia)); sal$rf <- as.numeric(sub(",", ".", sal$retorno_final))
sal$cod <- match(sal$id, ids); sal <- sal[!is.na(sal$cod), ]
ud <- rep(NA_real_, length(ids)); ud[sal$cod] <- sal$ud
rfin <- rep(NA_real_, length(ids)); rfin[sal$cod] <- sal$rf
dsal <- fondo[findInterval(ud, fondo) + 1]          # primer dia habil del fondo despues de ultimo_dia

# ---- 2. LIMPIAR: filas posteriores a la salida no cuentan --------------------
post <- 0
for (nm in c("scl", "nyc")) {
  p <- get(nm); u <- ud[p$id]
  mal <- which(!is.na(u) & p$fecha > u); post <- post + length(mal)   # pares fecha-ticker distintos
  if (length(mal)) { b <- -mal; p$id <- p$id[b]; p$fecha <- p$fecha[b]; p$px <- p$px[b] }
  p$X <- if (p$bolsa == "SCL") Xfondo[match(p$fecha, fondo)] else rep(1, length(p$fecha))
  assign(nm, p)
}

# ---- 3. CRUZAR: splits y dividendos, retorno total en USD --------------------
ev <- read.csv("eventos_corporativos.csv", colClasses = c("character", "character", "character", "numeric"))
ev$f <- as.numeric(as.Date(ev$fecha)); ev$cod <- asignar_id(ev$ticker, ev$f, maestro)
ev <- ev[!is.na(ev$cod), ]
cartcod <- match(cart$id, ids); w <- numeric(length(ids)); for (i in seq_along(cartcod)) w[cartcod[i]] <- w[cartcod[i]] + cart$peso[i]
n_splits <- sum(ev$tipo == "SPLIT" & ev$cod %in% cartcod)
n_divs   <- sum(ev$tipo == "DIVIDENDO" & ev$cod %in% cartcod)
mon <- maestro$moneda[match(ids, maestro$id)]            # moneda del emisor (CLP: se convierte)
ev$clave <- ev$cod * M + ev$f
sp <- ev[ev$tipo == "SPLIT", ]; dv <- ev[ev$tipo == "DIVIDENDO", ]
kclave <- sort(unique(sp$clave)); kval <- as.numeric(tapply(sp$valor, sp$clave, prod)[as.character(kclave)])
dclave <- sort(unique(dv$clave)); dval <- as.numeric(tapply(dv$valor, dv$clave, sum)[as.character(dclave)])

id <- c(scl$id, nyc$id); fecha <- c(scl$fecha, nyc$fecha); px <- c(scl$px, nyc$px); X <- c(scl$X, nyc$X)
filas_scl <- scl$nfilas; filas_nyc <- nyc$nfilas; pares_dup <- scl$dup + nyc$dup
rm(scl, nyc); invisible(gc(verbose = FALSE))
ok <- !is.na(id); id <- id[ok]; fecha <- fecha[ok]; px <- px[ok]; X <- X[ok]
key <- id * M + fecha; o <- order(key); id <- id[o]; fecha <- fecha[o]; px <- px[o]; X <- X[o]; key <- key[o]
mk <- match(key, kclave); kk <- ifelse(is.na(mk), 1, kval[mk])
md <- match(key, dclave); D <- ifelse(is.na(md), 0, dval[md])
n <- length(px)
ret <- (px * kk + D) / X / (c(NA, px[-n] / X[-n])) - 1       # Regla 6
ret[c(TRUE, id[-1] != id[-n])] <- NA                          # primera fila de cada emisor: sin retorno
fd <- match(fecha, fondo)
rm(key, kk, D, mk, md, px, X, o); invisible(gc(verbose = FALSE))

# Retorno final de los que salen de bolsa (Regla 4)
sl <- which(!is.na(dsal) & !is.na(rfin))
sl_fd <- match(dsal[sl], fondo); sl_r <- rfin[sl]

# ---- Indice de mercado (Regla 8) y cartera (Regla 7) --------------------------
sum_r <- numeric(nf); cnt <- numeric(nf)
v1 <- which(!is.na(ret))
a <- rowsum(ret[v1], fd[v1]); sum_r[as.integer(rownames(a))] <- a[, 1]
cnt <- cnt + tabulate(fd[v1], nbins = nf)
sum_r <- sum_r + as.numeric(tapply(sl_r, factor(sl_fd, levels = seq_len(nf)), sum, default = 0))
cnt <- cnt + tabulate(sl_fd, nbins = nf)
rm_all <- ifelse(cnt > 0, sum_r / cnt, 0)

rp_all <- numeric(nf)
cc <- which(w[id] != 0 & !is.na(ret))
a <- rowsum(w[id[cc]] * ret[cc], fd[cc]); rp_all[as.integer(rownames(a))] <- a[, 1]
rp_all <- rp_all + as.numeric(tapply(w[sl] * sl_r, factor(sl_fd, levels = seq_len(nf)), sum, default = 0))
# ===== fin del lector del D4 =====

dd <- which(fondo >= inicio)
r <- rp_all[dd]; rmk <- rm_all[dd]; fechas <- fondo[dd]; N <- length(r)
is <- fechas <= fin_est; n <- sum(is)
if (n < 30 || n == N) stop("La muestra dentro o fuera de muestra queda vacía o muy corta: revise inicio y fin_estimacion.")

# ---- 2. TASA LIBRE DE RIESGO (regla B) ----------------------------------------
lin <- readLines("tbill_3m.csv", warn = FALSE)
FILAS_TBILL <- length(lin) - 1
cab <- lin[1]
sep <- if (grepl(";", cab)) ";" else if (grepl("\t", cab)) "\t" else ","
tb <- read.table(text = lin, sep = sep, header = TRUE, colClasses = "character", quote = "\"",
                 comment.char = "", strip.white = TRUE, fill = TRUE, blank.lines.skip = FALSE)
tf <- tb[[1]]; tv <- gsub(",", ".", tb[[2]])
val <- suppressWarnings(as.numeric(tv))
val[!is.finite(val)] <- NA
TBILL_FALTANTES <- sum(is.na(val))
leer_fecha <- function(s) {
  s <- trimws(s); f <- rep(NA_real_, length(s))
  iso <- grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", s); f[iso] <- as.numeric(as.Date(s[iso], "%Y-%m-%d"))
  bar <- grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", s)
  if (any(bar)) {
    p1 <- as.integer(sub("/.*", "", s[bar]))
    fmt <- if (any(p1 > 12)) "%d/%m/%Y" else "%m/%d/%Y"            # FRED: mes/día/año
    f[bar] <- as.numeric(as.Date(s[bar], fmt))
  }
  gui <- grepl("^\\d{1,2}-\\d{1,2}-\\d{4}$", s); f[gui] <- as.numeric(as.Date(s[gui], "%d-%m-%Y"))
  f
}
tfe <- leer_fecha(tf)
okt <- !is.na(val) & !is.na(tfe)
if (!any(okt)) stop("tbill_3m.csv no tiene ninguna cotización válida.")
tq <- data.frame(f = tfe[okt], v = val[okt], o = which(okt))
tq <- tq[order(tq$f, tq$o), ]; tq <- tq[!duplicated(tq$f, fromLast = TRUE), ]   # S2: vale la última del archivo
ix <- findInterval(fechas, tq$f); ix[ix == 0] <- 1                              # S4
dtb3 <- tq$v[ix]
DIAS_FONDO_SIN_TBILL <- sum(!(fechas %in% tq$f))
rf <- dtb3 / 100 / 252
RF_PROMEDIO_PCT <- mean(dtb3[is])
e <- r - rf; em <- rmk - rf

# ---- 3. ¿HABILIDAD O SUERTE? (regla C, dentro de muestra) ---------------------
nw_var <- function(x, L) {                      # varianza de largo plazo de una serie (Bartlett, 1/n)
  m <- length(x); d <- x - mean(x); V <- sum(d * d) / m
  if (L > 0) for (j in 1:L) V <- V + 2 * (1 - j / (L + 1)) * sum(d[(j + 1):m] * d[1:(m - j)]) / m
  V
}
ei <- e[is]; emi <- em[is]
MEDIA_EXCESO <- mean(ei)
T_CLASICO <- MEDIA_EXCESO / (sd(ei) / sqrt(n))
NW_LAGS <- floor(4 * (n / 100)^(2 / 9))
T_NW <- MEDIA_EXCESO / sqrt(nw_var(ei, NW_LAGS) / n)

X <- cbind(1, emi); XtXi <- solve(crossprod(X)); b <- XtXi %*% crossprod(X, ei); u <- as.numeric(ei - X %*% b)
se_cl <- sqrt(diag(XtXi) * sum(u^2) / (n - 2))
hac_S <- function(X, u, L) {
  Xu <- X * u; S <- crossprod(Xu)
  if (L > 0) for (j in 1:L) {
    G <- crossprod(Xu[(j + 1):nrow(X), , drop = FALSE], Xu[1:(nrow(X) - j), , drop = FALSE])  # sum u_t u_t-j x_t x_t-j'
    S <- S + (1 - j / (L + 1)) * (G + t(G))
  }
  S
}
se_nw <- sqrt(diag(XtXi %*% hac_S(X, u, NW_LAGS) %*% XtXi))
ALFA_ANUAL <- 252 * b[1]; BETA <- b[2]
T_ALFA_CLASICO <- b[1] / se_cl[1]; T_ALFA_NW <- b[1] / se_nw[1]; T_BETA_NW <- b[2] / se_nw[2]

# ---- 4. GARCH(1,1) con varianza objetivo (regla D, dentro de muestra) ----------
ri <- r[is]; s0 <- var(ri); r2 <- r^2
rec_garch <- function(a, bb, x2, s0) {          # sigma2_1 = s0; sigma2_t = w + a x_{t-1}^2 + b sigma2_{t-1}
  w <- (1 - a - bb) * s0; m <- length(x2)
  if (m == 1) return(s0)
  c(s0, as.numeric(stats::filter(w + a * x2[-m], bb, method = "recursive", init = s0)))
}
loglik <- function(s2, x2) -0.5 * sum(log(2 * pi) + log(s2) + x2 / s2)
ri2 <- r2[is]; best <- -Inf
for (a100 in 1:30) for (b100 in 50:98) {
  if (a100 + b100 >= 99.5) next                  # alfa + beta >= 0,995 (grilla en centésimos)
  ll <- loglik(rec_garch(a100 / 100, b100 / 100, ri2, s0), ri2)
  if (ll > best) { best <- ll; GA <- a100 / 100; GB <- b100 / 100 }   # empate: se queda el primero
}
GARCH_LOGVER <- best
GARCH_PERSISTENCIA <- GA + GB
GARCH_VIDA_MEDIA <- log(0.5) / log(GARCH_PERSISTENCIA)
LOGVER_D4 <- loglik(rec_garch(ga4, gb4, ri2, s0), ri2)
rec_rm <- function(x2, s0, lam) {
  m <- length(x2); if (m == 1) return(s0)
  c(s0, as.numeric(stats::filter((1 - lam) * x2[-m], lam, method = "recursive", init = s0)))
}
LOGVER_RM <- loglik(rec_rm(ri2, s0, lam), ri2)

# ---- 5. VALIDACIÓN FUERA DE MUESTRA (regla E) ------------------------------------
# Recursiones desde el primer día de la muestra con s0 hasta N+1 (h_t solo usa retornos hasta t-1)
g2 <- rec_garch(GA, GB, c(r2, 0), s0)           # largo N+1: g2[N+1] es el pronóstico del día siguiente
s2rm <- rec_rm(c(r2, 0), s0, lam)
oos <- which(!is)
N_OOS <- length(oos)
hh <- sapply(oos, function(t) if (t > v) var(r[(t - v):(t - 1)]) else var(r[1:(t - 1)]))
qlike <- function(h, x2) mean(log(h) + x2 / h)
QLIKE_HIST <- qlike(hh, r2[oos]); QLIKE_EWMA <- qlike(s2rm[oos], r2[oos]); QLIKE_GARCH <- qlike(g2[oos], r2[oos])
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))
inc <- as.integer(-r[oos] > z * sqrt(g2[oos]))
xlogy <- function(a, b) if (a == 0) 0 else a * log(b)          # convención 0*ln0 = 0 (igual que el D4)
kupiec <- function(I, p = 1 - alfa) {
  Tn <- length(I); x <- sum(I); ph <- x / Tn
  LR <- -2 * (xlogy(Tn - x, 1 - p) + xlogy(x, p)) + 2 * (xlogy(Tn - x, 1 - ph) + xlogy(x, ph))
  c(LR, pchisq(LR, 1, lower.tail = FALSE))
}
INCUMPL_GARCH_OOS <- sum(inc); KUPIEC_PVALOR_GARCH_OOS <- kupiec(inc)[2]
VOL_GARCH_SIGUIENTE <- sqrt(252 * g2[N + 1])

# ---- 6. ESCRIBIR ------------------------------------------------------------------
res <- data.frame(metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW",
  "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW",
  "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM",
  "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS",
  "VOL_GARCH_SIGUIENTE"),
  valor = c(n, MEDIA_EXCESO, T_CLASICO, NW_LAGS, T_NW, ALFA_ANUAL, BETA, T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW,
    GA, GB, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA, GARCH_LOGVER, LOGVER_D4, LOGVER_RM,
    N_OOS, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO, INCUMPL_GARCH_OOS, KUPIEC_PVALOR_GARCH_OOS,
    VOL_GARCH_SIGUIENTE))
write.csv(res, "resultados_D6.csv", row.names = FALSE)
cal <- data.frame(indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"),
                  valor = c(FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT))
write.csv(cal, "calidad_D6.csv", row.names = FALSE)
print(res, digits = 8); print(cal, digits = 8)
