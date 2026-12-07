# =============================================================================
# Desafío 6 - Pieza 5 de la maqueta: ¿habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor?
# Nombre: Benjamin Allendes Torrealba   RUT: 21.589.005-8
# Uso: Rscript desafio6.R   (en la carpeta con las 6 bases del D4, SU cartera.csv, tbill_3m.csv y parametros_D6.csv)
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual. Solo R base.
# =============================================================================
par  <- read.csv("parametros_D6.csv", colClasses = c(inicio = "character", fin_estimacion = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
names(cart) <- c("id", "peso"); cart$id <- trimws(cart$id)
inicio <- as.Date(par$inicio); fin_est <- as.Date(par$fin_estimacion)
alfa <- par$alfa; v <- par$ventana; lambda <- par$lambda
ga4 <- par$garch_alfa_d4; gb4 <- par$garch_beta_d4
z <- qnorm(alfa)

# Fechas: se leen los valores únicos (rápido) y se prueban formatos hasta leerlos todos
fecha_de <- function(x, formatos) {
  u <- unique(x)
  for (f in formatos) {
    d <- as.Date(u, format = f)
    if (!anyNA(d) && all(as.numeric(format(d, "%Y")) > 1900)) return(d[match(x, u)])
  }
  stop("Formato de fecha no reconocido: ", u[1])
}
F_TODOS <- c("%d/%m/%Y", "%d-%m-%Y", "%Y-%m-%d", "%Y/%m/%d")
num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(x), fixed = TRUE)))

# ---- 1. RETORNOS: lector del D4 (reglas 1 a 7) -------------------------------------------------

# ---- 1.1 LEER -----------------------------------------------------------------
mae <- read.csv("maestro_emisores.csv", colClasses = "character", strip.white = TRUE)
mae$desde <- fecha_de(mae$desde, F_TODOS); mae$hasta <- fecha_de(mae$hasta, F_TODOS)

scl <- read.table("precios_SCL.csv", sep = ";", dec = ",", header = TRUE, quote = "", comment.char = "",
                  colClasses = c("character", "character", "character", "character", "character"))
nyc <- read.table("precios_NYC.csv", sep = ",", dec = ".", header = TRUE, quote = "", comment.char = "",
                  colClasses = c("character", "character", "character", "character", "character"))
FILAS_SCL <- nrow(scl); FILAS_NYC <- nrow(nyc)
pr <- data.frame(fecha  = c(fecha_de(trimws(scl[[1]]), F_TODOS), fecha_de(trimws(nyc[[1]]), F_TODOS)),
                 ticker = trimws(c(scl[[2]], nyc[[2]])),
                 close  = c(num(scl[[3]]), num(nyc[[3]])),
                 version = c(num(scl[[5]]), num(nyc[[5]])),
                 scl    = rep(c(TRUE, FALSE), c(nrow(scl), nrow(nyc))), stringsAsFactors = FALSE)
rm(scl, nyc); invisible(gc())

tc <- read.table("tipo_cambio.csv", sep = ";", dec = ",", header = TRUE, colClasses = "character")
tc <- data.frame(fecha = fecha_de(trimws(tc[[1]]), F_TODOS), x = num(tc[[2]]))
tc <- tc[!is.na(tc$x), ]; tc <- tc[order(tc$fecha), ]

ev <- read.csv("eventos_corporativos.csv", colClasses = "character", strip.white = TRUE)
ev$fecha <- fecha_de(ev$fecha, F_TODOS); ev$valor <- num(ev$valor); ev$tipo <- toupper(ev$tipo)

l1 <- readLines("salidas_de_bolsa.csv", n = 1, warn = FALSE)
sep_s <- if (lengths(regmatches(l1, gregexpr(";", l1))) > 0) ";" else ","
sal <- read.table("salidas_de_bolsa.csv", sep = sep_s, header = TRUE, colClasses = "character", strip.white = TRUE)
sal <- data.frame(id = sal$id, ultimo_dia = fecha_de(sal$ultimo_dia, F_TODOS),
                  ret = num(sal$retorno_final), stringsAsFactors = FALSE)
sal <- sal[!duplicated(sal$id), ]

# ---- 1.2 LIMPIAR ----------------------------------------------------------------
# Días hábiles del fondo: toda fecha que aparece en alguno de los dos archivos de precios
fechas <- sort(unique(pr$fecha)); DIAS_FONDO <- length(fechas)
DIAS_FONDO_SIN_TC <- sum(!fechas %in% tc$fecha)

# Filas corregidas: por par fecha-ticker vale la versión más alta
pr <- pr[!is.na(pr$fecha) & pr$ticker != "", ]
tk_all <- unique(pr$ticker); pr$tk <- match(pr$ticker, tk_all); fi <- as.integer(pr$fecha)
o <- order(pr$tk, fi, -pr$version, method = "radix"); pr <- pr[o, ]; fi <- fi[o]
rep_par <- c(FALSE, pr$tk[-1] == pr$tk[-nrow(pr)] & fi[-1] == fi[-length(fi)])
PARES_DUPLICADOS <- sum(rep_par)
pr <- pr[!rep_par & !is.na(pr$close), ]

# Ticker -> id según la fecha de vigencia (desde <= fecha <= hasta)
asignar_id <- function(ticker, fecha) {
  tk_all2 <- unique(c(mae$ticker, ticker)); mt <- match(mae$ticker, tk_all2)
  k_m <- mt * 1e7 + as.numeric(mae$desde); om <- order(k_m); k_m <- k_m[om]
  k_x <- match(ticker, tk_all2) * 1e7 + as.numeric(fecha)
  pos <- findInterval(k_x, k_m)                           # fila del maestro con mayor 'desde' <= fecha
  ok <- pos > 0
  ok[ok] <- mae$ticker[om][pos[ok]] == ticker[ok] & fecha[ok] <= mae$hasta[om][pos[ok]]
  out <- rep(NA_character_, length(ticker)); out[ok] <- mae$id[om][pos[ok]]; out
}
pr$id <- asignar_id(pr$ticker, pr$fecha)
pr <- pr[!is.na(pr$id), ]
EMISORES_CON_CAMBIO_TICKER <- sum(table(mae$id) > 1)

# Salidas de bolsa: las filas posteriores a ultimo_dia no cuentan
ud <- sal$ultimo_dia[match(pr$id, sal$id)]
post <- !is.na(ud) & pr$fecha > ud
FILAS_POST_SALIDA <- sum(post)        # pares fecha-ticker distintos (ya sin duplicados)
pr <- pr[!post, ]
sal$t_final <- findInterval(as.numeric(sal$ultimo_dia), as.numeric(fechas)) + 1  # 1er día hábil del fondo después
sal <- sal[sal$t_final <= length(fechas) & sal$id %in% mae$id, ]

# ---- 1.3 CRUZAR -----------------------------------------------------------------
ids <- sort(unique(mae$id)); pr$ii <- match(pr$id, ids)
o <- order(pr$ii, as.integer(pr$fecha), method = "radix"); pr <- pr[o, ]
nr <- nrow(pr)
# Tipo de cambio: último disponible en o antes de la fecha (Nueva York: 1)
pos_tc <- findInterval(as.numeric(pr$fecha), as.numeric(tc$fecha))
pr$X <- 1
pr$X[pr$scl] <- ifelse(pos_tc[pr$scl] > 0, tc$x[pmax(pos_tc[pr$scl], 1)], NA)

# Eventos: al id del ticker vigente; si cae en un día sin fila del emisor, va a su fila siguiente
ev$id <- asignar_id(ev$ticker, ev$fecha); ev <- ev[!is.na(ev$id), ]
key_r <- pr$ii * 1e7 + as.numeric(pr$fecha)
key_e <- match(ev$id, ids) * 1e7 + as.numeric(ev$fecha)
pe <- findInterval(key_e - 0.5, key_r) + 1                     # primera fila con fecha >= evento
okp <- pe <= nr; okp[okp] <- pr$ii[pe[okp]] == match(ev$id[okp], ids)
pr$k <- 1; pr$D <- 0
es_sp <- okp & ev$tipo == "SPLIT"; es_dv <- okp & ev$tipo == "DIVIDENDO"
if (any(es_sp)) { a <- tapply(ev$valor[es_sp], pe[es_sp], prod); pr$k[as.integer(names(a))] <- a }
if (any(es_dv)) { a <- tapply(ev$valor[es_dv], pe[es_dv], sum);  pr$D[as.integer(names(a))] <- a }
SPLITS_CARTERA     <- sum(ev$tipo == "SPLIT" & ev$id %in% cart$id)
DIVIDENDOS_CARTERA <- sum(ev$tipo == "DIVIDENDO" & ev$id %in% cart$id)

# Retorno total en USD entre filas consecutivas del mismo emisor
mismo <- c(FALSE, pr$ii[-1] == pr$ii[-nr])
prev_usd <- c(NA, (pr$close / pr$X)[-nr])
r <- ifelse(mismo, ((pr$close * pr$k + pr$D) / pr$X) / prev_usd - 1, NA)
pr$t <- match(pr$fecha, fechas)
tiene <- !is.na(r)

# Índice de mercado equiponderado: emisores con retorno ese día + retorno final de los que salen
nd <- length(fechas)
suma <- numeric(nd); cuenta <- numeric(nd)
a <- tapply(r[tiene], pr$t[tiene], sum);  suma[as.integer(names(a))] <- a
cuenta <- tabulate(pr$t[tiene], nd)
if (nrow(sal)) { a <- tapply(sal$ret, sal$t_final, sum); j <- as.integer(names(a)); suma[j] <- suma[j] + a
                 cuenta <- cuenta + tabulate(sal$t_final, nd) }
rm_dia <- ifelse(cuenta > 0, suma / cuenta, 0)

# Cartera: pesos fijos; días sin fila del emisor = 0; retorno final el día de salida, luego caja
R <- matrix(0, length(fechas), nrow(cart))
for (j in seq_len(nrow(cart))) {
  q <- tiene & pr$id == cart$id[j]
  R[pr$t[q], j] <- r[q]
  s <- match(cart$id[j], sal$id)
  if (!is.na(s)) R[sal$t_final[s], j] <- sal$ret[s]
}
muestra <- fechas >= inicio
rp <- as.vector(R[muestra, , drop = FALSE] %*% cart$peso)
rmk <- rm_dia[muestra]; fm <- fechas[muestra]
nT <- length(rp)                                   # días del fondo desde inicio hasta el final del panel
is <- fm <= fin_est; n <- sum(is)                  # dentro de muestra
oos <- which(!is)                                  # fuera de muestra

# ---- 2. TASA LIBRE DE RIESGO (tbill_3m.csv, como lo entrega el proveedor) ------------------------
lt <- readLines("tbill_3m.csv", warn = FALSE)
FILAS_TBILL <- length(lt) - 1                      # filas de datos del archivo
lt <- sub("^﻿", "", lt)                       # BOM, si viene
sep_t <- if (grepl(";", lt[1])) ";" else ","
cuerpo <- lt[-1]
pz <- strsplit(cuerpo, sep_t, fixed = TRUE)
f_txt <- trimws(gsub("\"", "", vapply(pz, function(p) if (length(p) >= 1) p[1] else "", "")))
v_txt <- trimws(gsub("\"", "", vapply(pz, function(p) if (length(p) >= 2) p[2] else "", "")))
tb_val <- num(v_txt)                               # "." , vacío, "ND", "NA" -> NA (sin dato)
TBILL_FALTANTES <- sum(is.na(tb_val))
# Fechas: el proveedor (FRED) las publica en formato EE.UU. mes/día/año; se aceptan otros formatos
F_TBILL <- c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y", "%Y/%m/%d", "%d-%m-%Y", "%m-%d-%Y")
okf <- nzchar(f_txt)
tb_f <- rep(as.Date(NA), length(f_txt)); tb_f[okf] <- fecha_de(f_txt[okf], F_TBILL)
tb <- data.frame(fecha = tb_f, x = tb_val)[!is.na(tb_f) & !is.na(tb_val), ]
if (nrow(tb) && median(tb$x) > 25) tb$x <- tb$x / 100   # en puntos base -> en % anual
tb <- tb[order(tb$fecha), ]
tb <- tb[!duplicated(tb$fecha, fromLast = TRUE), ]  # misma fecha repetida: vale la última
DIAS_FONDO_SIN_TBILL <- sum(!fm %in% tb$fecha)
pos <- findInterval(as.numeric(fm), as.numeric(tb$fecha))   # última cotización válida en o antes
dtb3 <- ifelse(pos > 0, tb$x[pmax(pos, 1)], NA)
if (anyNA(dtb3)) dtb3[is.na(dtb3)] <- tb$x[1]      # (días antes de la primera cotización: la primera)
rf <- dtb3 / 100 / 252
RF_PROMEDIO_PCT <- mean(dtb3[is])
e_all <- rp - rf; em_all <- rmk - rf

# ---- 3. ¿HABILIDAD O SUERTE? (dentro de muestra) ------------------------------------------------
e <- e_all[is]; em <- em_all[is]
MEDIA_EXCESO <- mean(e)
T_CLASICO <- MEDIA_EXCESO / (sd(e) / sqrt(n))
NW_LAGS <- floor(4 * (n / 100)^(2 / 9))
L <- NW_LAGS; w <- 1 - (1:L) / (L + 1)
ec <- e - MEDIA_EXCESO
gam <- function(j) sum(ec[(j + 1):n] * ec[1:(n - j)]) / n
V <- gam(0) + 2 * sum(w * vapply(seq_len(L), gam, 0))
T_NW <- MEDIA_EXCESO / sqrt(V / n)

X <- cbind(1, em); XtXi <- solve(crossprod(X))
b <- as.vector(XtXi %*% crossprod(X, e)); u <- as.vector(e - X %*% b)
ALFA_ANUAL <- 252 * b[1]; BETA <- b[2]
se_cl <- sqrt(diag(sum(u^2) / (n - 2) * XtXi))
Xu <- X * u
S <- crossprod(Xu)
for (j in seq_len(L)) {
  G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])  # sum u_t u_{t-j} x_t x_{t-j}'
  S <- S + w[j] * (G + t(G))
}
se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))
T_ALFA_CLASICO <- b[1] / se_cl[1]; T_ALFA_NW <- b[1] / se_nw[1]; T_BETA_NW <- b[2] / se_nw[2]

# ---- 4. GARCH(1,1) con varianza objetivo (dentro de muestra, sobre r) ---------------------------
ris <- rp[is]; s0 <- var(ris)
logver_g <- function(a, bb, r = ris) {
  om <- (1 - a - bb) * s0; s2 <- numeric(length(r)); s2[1] <- s0
  for (t in 2:length(r)) s2[t] <- om + a * r[t - 1]^2 + bb * s2[t - 1]
  -0.5 * sum(log(2 * pi) + log(s2) + r^2 / s2)
}
logver_rm <- function(r = ris) {
  s2 <- numeric(length(r)); s2[1] <- s0
  for (t in 2:length(r)) s2[t] <- lambda * s2[t - 1] + (1 - lambda) * r[t - 1]^2
  -0.5 * sum(log(2 * pi) + log(s2) + r^2 / s2)
}
best <- -Inf; GARCH_ALFA <- NA; GARCH_BETA <- NA
for (ai in 1:30) for (bi in 50:98) {
  if (ai + bi >= 99.5) next
  l <- logver_g(ai / 100, bi / 100)
  if (l > best) { best <- l; GARCH_ALFA <- ai / 100; GARCH_BETA <- bi / 100 }
}
GARCH_LOGVER <- best
GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA <- log(0.5) / log(GARCH_PERSISTENCIA)
LOGVER_D4 <- logver_g(ga4, gb4)
LOGVER_RM <- logver_rm()

# ---- 5. FUERA DE MUESTRA: pronósticos con información hasta t-1 ---------------------------------
om <- (1 - GARCH_ALFA - GARCH_BETA) * s0
h_g <- h_rm <- numeric(nT + 1); h_g[1] <- h_rm[1] <- s0   # h[t] = pronóstico para el día t
for (t in 2:(nT + 1)) {
  h_g[t]  <- om + GARCH_ALFA * rp[t - 1]^2 + GARCH_BETA * h_g[t - 1]
  h_rm[t] <- lambda * h_rm[t - 1] + (1 - lambda) * rp[t - 1]^2
}
h_h <- vapply(oos, function(t) var(rp[max(1, t - v):(t - 1)]), 0)
ro <- rp[oos]; N_OOS <- length(oos)
qlike <- function(h) mean(log(h) + ro^2 / h)
QLIKE_HIST <- qlike(h_h); QLIKE_EWMA <- qlike(h_rm[oos]); QLIKE_GARCH <- qlike(h_g[oos])
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))
I_g <- as.integer(-ro > z * sqrt(h_g[oos]))
INCUMPL_GARCH_OOS <- sum(I_g)
xlog <- function(k, p) if (k == 0) 0 else k * log(p)
kupiec <- function(I, p = 1 - alfa) {
  T <- length(I); N <- sum(I); ph <- N / T
  LR <- -2 * (xlog(T - N, 1 - p) + xlog(N, p) - xlog(T - N, 1 - ph) - xlog(N, ph))
  pchisq(LR, 1, lower.tail = FALSE)
}
KUPIEC_PVALOR_GARCH_OOS <- kupiec(I_g)
VOL_GARCH_SIGUIENTE <- sqrt(252 * h_g[nT + 1])

# ---- 6. ESCRIBIR ----------------------------------------------------------------------------
M <- c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW",
  "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW",
  "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM",
  "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS",
  "VOL_GARCH_SIGUIENTE")
N_IS <- n
res <- data.frame(metrica = M, valor = vapply(M, function(m) as.numeric(get(m)), 0))
write.csv(res, "resultados_D6.csv", row.names = FALSE, quote = FALSE)
Qn <- c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT")
cal <- data.frame(indicador = Qn, valor = vapply(Qn, function(m) as.numeric(get(m)), 0))
write.csv(cal, "calidad_D6.csv", row.names = FALSE, quote = FALSE)
