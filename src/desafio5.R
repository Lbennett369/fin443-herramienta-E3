# =============================================================================
# Desafío 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Lucas Bennett Squella       RUT: 21556442-8
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas: resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
# No usa setwd() ni rutas de su computador: lee y escribe en la carpeta actual.
#
# Supuestos declarados (el enunciado no los fija):
#  S1. Tasas: primero se deja la version mas alta de cada instrumento y despues se descartan las
#      que no estan en estado "ok" (orden del enunciado). FILAS_STALE cuenta las descartadas en ese paso.
#  S2. Una tasa esta en porcentaje si su valor absoluto es mayor que 0,25 (25% en fraccion no es
#      realista para el Tesoro de EE.UU.; 0,25% si lo es). Se ignora la nota del proveedor de que
#      "todo es continuo": manda la columna convencion.
#  S3. Fechas de cupon: se restan 12/frecuencia meses al vencimiento; si el dia no existe en ese mes
#      (p. ej. 31 de abril) se usa el ultimo dia del mes.
#  S4. Los cambios ante el shock se reportan como fraccion del valor de hoy de los bonos.
# =============================================================================
if (!file.exists("cartera.csv") && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
  setwd(dirname(rstudioapi::getSourceEditorContext()$path))   # solo si se abre desde RStudio fuera de la carpeta
par  <- read.csv("parametros_D5.csv", colClasses = c(fecha_valoracion = "character", inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
VAL  <- as.numeric(as.Date(par$fecha_valoracion)); inicio <- as.numeric(as.Date(par$inicio))
v <- par$ventana; lam <- par$lambda; ga <- par$garch_alfa; gb <- par$garch_beta
S0 <- par$S0; K <- par$k_put * S0; TT <- par$T; H <- par$horizonte_dias
NB <- par$N_binomial; NMC <- par$n_mc; SEM <- par$semilla_mc; SHOCK <- par$shock_pb / 1e4
M <- 1e5                                        # para armar claves id*M + fecha

# ---- 1. CURVA ---------------------------------------------------------------
lin <- readLines("tasas_mercado.csv", warn = FALSE)
lin <- lin[!grepl("^\\s*#", lin) & nzchar(trimws(lin))]       # fuera la "nota del proveedor" y lineas vacias
sep_t <- if (grepl(";", lin[1])) ";" else ","
tm <- read.csv(text = paste(lin, collapse = "\n"), sep = sep_t, dec = if (sep_t == ";") "," else ".",
               strip.white = TRUE, stringsAsFactors = FALSE)
names(tm) <- tolower(trimws(names(tm)))
tm$tasa <- as.numeric(gsub(",", ".", tm$tasa)); tm$plazo <- as.numeric(gsub(",", ".", tm$plazo))
tm$version <- as.numeric(tm$version)
FILAS_TASAS <- nrow(tm)
tm$inst <- toupper(trimws(tm$instrumento))
o <- order(tm$inst, -tm$version); tm <- tm[o, ]
vieja <- duplicated(tm$inst)                                     # S1: vale la version mas alta
FILAS_VERSION_ANTIGUA <- sum(vieja); tm <- tm[!vieja, ]
esok <- tolower(trimws(tm$estado)) == "ok"
FILAS_STALE <- sum(!esok); tm <- tm[esok, ]
TASAS_USADAS <- nrow(tm)
uni <- tolower(trimws(tm$unidad))   # "dias"/"días", "meses", "anos"/"años": basta la primera letra
es_dia <- grepl("^d", uni); es_mes <- grepl("^m", uni); es_ano <- grepl("^a", uni)
if (any(!(es_dia | es_mes | es_ano))) stop("Unidad de plazo desconocida: ", paste(unique(uni[!(es_dia | es_mes | es_ano)]), collapse = ", "))
tm$m <- ifelse(es_dia, tm$plazo / 365, ifelse(es_mes, tm$plazo / 12, tm$plazo))
en_pct <- abs(tm$tasa) > 0.25                                   # S2
y <- ifelse(en_pct, tm$tasa / 100, tm$tasa)
cv <- tolower(trimws(tm$convencion))
es_c <- grepl("cont", cv); es_e <- grepl("efec", cv); es_s <- grepl("semes", cv)
if (any(!(es_c | es_e | es_s))) stop("Convencion desconocida: ", paste(unique(cv[!(es_c | es_e | es_s)]), collapse = ", "))
tm$z <- ifelse(es_c, y, ifelse(es_e, log(1 + y), 2 * log(1 + y / 2)))   # todo a tasa cero continua

f1 <- function(m, tau) ifelse(m == 0, 1, (1 - exp(-m / tau)) / (m / tau))
base_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
mejor <- list(ssr = Inf)
for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {   # orden: tau1 y luego tau2 crecientes
  X <- base_nss(tm$m, t1, t2); b <- qr.coef(qr(X), tm$z); b[is.na(b)] <- 0
  ssr <- sum((tm$z - X %*% b)^2)
  if (ssr < mejor$ssr) mejor <- list(ssr = ssr, b = b, t1 = t1, t2 = t2)  # empate: queda el primero
}
zc <- function(m) as.numeric(base_nss(m, mejor$t1, mejor$t2) %*% mejor$b)
RMSE_PB <- sqrt(mejor$ssr / nrow(tm)) * 1e4
r <- zc(TT)

# ---- 2. SUBYACENTE: lector del D4 (reglas 1 a 7), solo hasta la fecha de valoracion -------------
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
  rm(x, key, o, k); gc(verbose = FALSE)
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
rm(scl, nyc); gc(verbose = FALSE)
ok <- !is.na(id); id <- id[ok]; fecha <- fecha[ok]; px <- px[ok]; X <- X[ok]
key <- id * M + fecha; o <- order(key); id <- id[o]; fecha <- fecha[o]; px <- px[o]; X <- X[o]; key <- key[o]
mk <- match(key, kclave); kk <- ifelse(is.na(mk), 1, kval[mk])
md <- match(key, dclave); D <- ifelse(is.na(md), 0, dval[md])
n <- length(px)
ret  <- (px * kk + D) / X / (c(NA, px[-n] / X[-n])) - 1      # Regla 6: retorno total
retp <- (px * kk) / X / (c(NA, px[-n] / X[-n])) - 1          # retorno de precio (cuota: sin dividendo)
pri <- c(TRUE, id[-1] != id[-n]); ret[pri] <- NA; retp[pri] <- NA   # primera fila de cada emisor: sin retorno
fd <- match(fecha, fondo)
rm(key, kk, D, mk, md, px, X, o); gc(verbose = FALSE)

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


rpp_all <- numeric(nf)                                  # cartera con retorno de precio (la cuota)
cc <- which(w[id] != 0 & !is.na(retp))
a <- rowsum(w[id[cc]] * retp[cc], fd[cc]); rpp_all[as.integer(rownames(a))] <- a[, 1]
rpp_all <- rpp_all + as.numeric(tapply(w[sl] * sl_r, factor(sl_fd, levels = seq_len(nf)), sum, default = 0))

dd <- which(fondo >= inicio & fondo <= VAL)             # sin look-ahead: nada despues de la fecha de valoracion
rt <- rp_all[dd]; rq <- rpp_all[dd]; N <- length(rq)
dv_t <- rt - rq                                         # parte del retorno diario que viene de dividendos
Q_DIV <- log(1 + sum(dv_t[max(1, N - 251):N]))          # ultimos 252 dias
SIG_H <- sd(rq[(N - v + 1):N]) * sqrt(252)
s2 <- g2 <- numeric(N + 1); s2[v + 1] <- var(rq[1:v]); g2[v + 1] <- s2[v + 1]   # arranque del D4
omega <- (1 - ga - gb) * s2[v + 1]
for (t in (v + 2):(N + 1)) {
  s2[t] <- lam * s2[t - 1] + (1 - lam) * rq[t - 1]^2
  g2[t] <- omega + ga * rq[t - 1]^2 + gb * g2[t - 1]
}
SIG_E <- sqrt(s2[N + 1] * 252)
VL <- omega / (1 - ga - gb)                             # varianza de largo plazo del GARCH
vk <- VL + (ga + gb)^(0:(H - 1)) * (g2[N + 1] - VL)     # dia siguiente (k = 0) ... dia H
SIG_G <- sqrt(mean(vk) * 252)
sig <- SIG_G; qd <- Q_DIV

# ---- 3. OPCIONES ---------------------------------------------------------------------------------
bs <- function(S, K, r, q, s, T, tipo = "put") {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  if (tipo == "put") K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1)
  else S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2)
}
BS_PUT <- bs(S0, K, r, qd, sig, TT); BS_CALL <- bs(S0, K, r, qd, sig, TT, "call")
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-qd * TT) - K * exp(-r * TT))
dt <- TT / NB; u <- exp(sig * sqrt(dt)); dn <- 1 / u; pu <- (exp((r - qd) * dt) - dn) / (u - dn)
ST <- S0 * u^(NB:0) * dn^(0:NB); val <- pmax(K - ST, 0)          # europea: se descuenta hacia atras
for (i in NB:1) val <- exp(-r * dt) * (pu * val[1:i] + (1 - pu) * val[2:(i + 1)])
BIN_PUT <- val[1]
set.seed(SEM); Z <- rnorm(NMC / 2)
dr <- (r - qd - sig^2 / 2) * TT; vo <- sig * sqrt(TT)
par_pago <- (pmax(K - S0 * exp(dr + vo * Z), 0) + pmax(K - S0 * exp(dr - vo * Z), 0)) / 2
MC_PUT <- exp(-r * TT) * mean(par_pago); MC_SE <- exp(-r * TT) * sd(par_pago) / sqrt(NMC / 2)
d1 <- (log(S0 / K) + (r - qd + sig^2 / 2) * TT) / (sig * sqrt(TT)); d2 <- d1 - sig * sqrt(TT)
DELTA <- -exp(-qd * TT) * pnorm(-d1)
GAMMA <- exp(-qd * TT) * dnorm(d1) / (S0 * sig * sqrt(TT))
VEGA  <- S0 * exp(-qd * TT) * dnorm(d1) * sqrt(TT) / 100      # por 1 punto porcentual de sigma
PROB  <- pnorm(-d2)
P_H <- bs(S0, K, r, qd, SIG_H, TT); P_E <- bs(S0, K, r, qd, SIG_E, TT)
PERD <- (S0 - K + BS_PUT * exp(r * TT)) / S0
KC <- uniroot(function(k) bs(S0, k, r, qd, sig, TT, "call") - BS_PUT, c(S0, 50 * S0), tol = 1e-12)$root

# ---- 4. BONOS ------------------------------------------------------------------------------------
lb <- readLines("bonos_fondo.csv", warn = FALSE); lb <- lb[!grepl("^\\s*#", lb) & nzchar(trimws(lb))]
sep_b <- if (grepl(";", lb[1])) ";" else ","
bo <- read.csv(text = paste(lb, collapse = "\n"), sep = sep_b, dec = if (sep_b == ";") "," else ".", strip.white = TRUE,
               colClasses = "character")
names(bo) <- tolower(trimws(names(bo)))
num <- function(x) as.numeric(gsub(",", ".", x))
bo$nom <- num(bo$nominal_usd_mm); bo$cup <- num(bo$cupon_anual_pct); bo$fr <- num(bo$frecuencia)
fv <- function(x) { d <- as.Date(x, "%Y-%m-%d"); i <- is.na(d); d[i] <- as.Date(x[i], "%d-%m-%Y"); i <- is.na(d); d[i] <- as.Date(x[i], "%d/%m/%Y"); d }
bo$venc <- as.numeric(fv(trimws(bo$vencimiento)))
vig <- bo$venc > VAL
BONOS_VENC <- sum(!vig); bv <- bo[vig, ]
restar_meses <- function(fecha, meses) {                # S3: mismo dia del mes, o el ultimo si no existe
  d <- as.POSIXlt(as.Date(fecha, origin = "1970-01-01")); a <- d$year + 1900; mo <- d$mon - meses
  a <- a + mo %/% 12; mo <- mo %% 12
  ult <- as.POSIXlt(seq(as.Date(sprintf("%04d-%02d-01", a, mo + 1)), by = "month", length.out = 2)[2] - 1)$mday
  as.numeric(as.Date(sprintf("%04d-%02d-%02d", a, mo + 1, min(d$mday, ult))))
}
flujos <- do.call(rbind, lapply(seq_len(nrow(bv)), function(i) {
  b <- bv[i, ]; paso <- 12 / b$fr; f <- b$venc; k <- 0; fechas <- c()
  repeat { fk <- if (k == 0) b$venc else restar_meses(b$venc, paso * k); if (fk <= VAL) break; fechas <- c(fechas, fk); k <- k + 1 }
  cf <- rep(b$nom * b$cup / 100 / b$fr, length(fechas)); cf[1] <- cf[1] + b$nom   # fechas[1] = vencimiento
  data.frame(t = (fechas - VAL) / 365, cf = cf)
}))
valor <- function(h) sum(flujos$cf * exp(-(zc(flujos$t) + h) * flujos$t))
V0 <- valor(0); h <- 1e-4; Vm <- valor(-h); Vp <- valor(h)
DUR <- (Vm - Vp) / (2 * V0 * h); CONV <- (Vp + Vm - 2 * V0) / (V0 * h^2); DV01 <- (Vm - Vp) / 2
CH_REAL <- valor(SHOCK) / V0 - 1; CH_D <- -DUR * SHOCK; CH_DC <- -DUR * SHOCK + 0.5 * CONV * SHOCK^2

# ---- 5. ESCRIBIR ---------------------------------------------------------------------------------
res <- data.frame(metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
  "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
  "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
  "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
  "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
  "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(mejor$b, mejor$t1, mejor$t2, RMSE_PB, r, N, Q_DIV, SIG_H, SIG_E, SIG_G,
  BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, DELTA, GAMMA, VEGA, PROB, P_H, P_E, PERD, KC,
  nrow(bv), V0, DUR, CONV, DV01, CH_REAL, CH_D, CH_DC))
cal <- data.frame(indicador = c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS", "TASAS_EN_PORCENTAJE",
  "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS"),
  valor = c(FILAS_TASAS, FILAS_VERSION_ANTIGUA, FILAS_STALE, TASAS_USADAS, sum(en_pct), sum(es_dia), sum(es_mes),
  sum(es_c), sum(es_e), sum(es_s), BONOS_VENC))
res$valor <- sprintf("%.15g", res$valor)                  # punto decimal, 15 cifras
write.csv(res, "resultados_D5.csv", row.names = FALSE, quote = FALSE)
write.csv(cal, "calidad_tasas.csv", row.names = FALSE, quote = FALSE)
cat("Listo: resultados_D5.csv y calidad_tasas.csv\n")
