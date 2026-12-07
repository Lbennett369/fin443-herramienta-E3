# =============================================================================
# Desafío 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: Lucas Bennett                RUT: 21556442-8
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y SU cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No usa setwd() ni rutas de su computador: lee y escribe en la carpeta actual.
# =============================================================================
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
  setwd(dirname(rstudioapi::getSourceEditorContext()$path))   # solo al correr desde RStudio
par  <- read.csv("parametros_riesgo.csv", colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
alfa <- par$alfa; v <- par$ventana; lam <- par$lambda; ga <- par$garch_alfa; gb <- par$garch_beta
inicio <- as.numeric(as.Date(par$inicio))      # todas las fechas se manejan como número de días
z <- qnorm(alfa)
M <- 1e5                                        # para armar claves id*M + fecha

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
ret <- (px * kk + D) / X / (c(NA, px[-n] / X[-n])) - 1       # Regla 6
ret[c(TRUE, id[-1] != id[-n])] <- NA                          # primera fila de cada emisor: sin retorno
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

dd <- which(fondo >= inicio)
r <- rp_all[dd]; rmk <- rm_all[dd]; fechas <- fondo[dd]; L <- -r; N <- length(L)

# ---- 4. RIESGO ----------------------------------------------------------------
# Toda la muestra
VAR_HIST <- as.numeric(quantile(L, alfa)); ES_HIST <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- mean(L) + sd(L) * z; ES_NORMAL <- mean(L) + sd(L) * dnorm(z) / (1 - alfa)

# Backtest: dias t = v+1..N, con las v perdidas anteriores
tt <- (v + 1):N; nb <- length(tt)
vh <- vn <- eh <- numeric(nb)
for (i in seq_len(nb)) {
  ww <- L[(tt[i] - v):(tt[i] - 1)]
  vh[i] <- quantile(ww, alfa, names = FALSE); eh[i] <- mean(ww[ww >= vh[i]])
  vn[i] <- mean(ww) + sd(ww) * z
}
# RiskMetrics y GARCH (parametros dados): varianza condicional hasta N+1
s2 <- g2 <- numeric(N + 1); s2[v + 1] <- var(r[1:v]); g2[v + 1] <- s2[v + 1]
omega <- (1 - ga - gb) * s2[v + 1]
for (t in (v + 2):(N + 1)) {
  s2[t] <- lam * s2[t - 1] + (1 - lam) * r[t - 1]^2
  g2[t] <- omega + ga * r[t - 1]^2 + gb * g2[t - 1]
}
vrm <- z * sqrt(s2[tt]); vga <- z * sqrt(g2[tt])
# FHS: perdidas estandarizadas con sigma de RiskMetrics
e <- rep(NA_real_, N); e[tt] <- L[tt] / sqrt(s2[tt])
vfh <- rep(NA_real_, nb); tf <- (2 * v + 1):N
for (t in tf) vfh[t - v] <- sqrt(s2[t]) * quantile(e[(t - v):(t - 1)], alfa, names = FALSE)
VAR_RM_SIG  <- z * sqrt(lam * s2[N] + (1 - lam) * r[N]^2)
VAR_GA_SIG  <- z * sqrt(omega + ga * r[N]^2 + gb * g2[N])
VAR_FHS_SIG <- sqrt(lam * s2[N] + (1 - lam) * r[N]^2) * quantile(e[(N - v + 1):N], alfa, names = FALSE)

Lb <- L[tt]
ih <- as.integer(Lb > vh); inn <- as.integer(Lb > vn); irm <- as.integer(Lb > vrm); iga <- as.integer(Lb > vga)
ifh <- as.integer(Lb > vfh)                                    # NA antes de 2v+1

xlogy <- function(a, b) if (a == 0) 0 else a * log(b)          # convencion 0*ln0 = 0
kupiec <- function(I, p = 1 - alfa) {
  Tn <- length(I); x <- sum(I); ph <- x / Tn
  LR <- -2 * (xlogy(Tn - x, 1 - p) + xlogy(x, p)) + 2 * (xlogy(Tn - x, 1 - ph) + xlogy(x, ph))
  c(LR, pchisq(LR, 1, lower.tail = FALSE))
}
christ <- function(I) {
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- n01 / (n00 + n01); p11 <- n11 / (n10 + n11); pp <- (n01 + n11) / (n00 + n01 + n10 + n11)
  LRi <- -2 * (xlogy(n00 + n10, 1 - pp) + xlogy(n01 + n11, pp)) +
          2 * (xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11))
  LRc <- kupiec(I)[1] + LRi
  c(LRi, pchisq(LRi, 1, lower.tail = FALSE), LRc, pchisq(LRc, 2, lower.tail = FALSE))
}
kh <- kupiec(ih); ch <- christ(ih); krm <- kupiec(irm); crm <- christ(irm)
kga <- kupiec(iga); cga <- christ(iga); ifh2 <- ifh[!is.na(ifh)]; kfh <- kupiec(ifh2)
Z2 <- sum(Lb * ih / eh) / (nb * (1 - alfa)) - 1

RET_ACUM <- prod(1 + r) - 1; RET_MERC <- prod(1 + rmk) - 1
BETA <- cov(r, rmk) / var(rmk); VAR_ACT <- as.numeric(quantile(rmk - r, alfa))

# ---- 5. ESCRIBIR ------------------------------------------------------------
riesgo <- data.frame(metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE",
  "VAR_GARCH_SIGUIENTE", "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST",
  "BT_INCUMPL_NORMAL", "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND",
  "CHRIST_PVALOR_IND", "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM",
  "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS",
  "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIG, VAR_GA_SIG, VAR_FHS_SIG, N, RET_ACUM, nb,
    sum(ih), sum(inn), sum(irm), sum(iga), kh[1], kh[2], ch[1], ch[2], ch[3], ch[4], krm[2], crm[4],
    kga[2], cga[4], length(ifh2), sum(ifh2), kfh[2], Z2, RET_MERC, BETA, VAR_ACT))
write.csv(riesgo, "riesgo.csv", row.names = FALSE)

calidad <- data.frame(indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS",
  "EMISORES_CON_CAMBIO_TICKER", "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
  valor = c(filas_scl, filas_nyc, nf, pares_dup, sum(tapply(maestro$ticker, maestro$id, function(x) length(unique(x))) > 1),
    dias_sin_tc, post, n_splits, n_divs))
write.csv(calidad, "calidad_datos.csv", row.names = FALSE)

bt <- data.frame(fecha = format(as.Date(fechas[tt], origin = "1970-01-01")), perdida = Lb,
  var_hist = vh, es_hist = eh, var_normal = vn, var_rm = vrm, var_garch = vga, var_fhs = vfh,
  incumpl_hist = ih, incumpl_normal = inn, incumpl_rm = irm, incumpl_garch = iga, incumpl_fhs = ifh)
write.csv(bt, "backtest.csv", row.names = FALSE, na = "")
print(riesgo, digits = 8); print(calidad)
