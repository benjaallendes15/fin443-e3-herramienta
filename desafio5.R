# =============================================================================
# Desafío 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Benjamin Allendes Torrealba   RUT: 21.589.005-8
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas: resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual. Solo R base.
# =============================================================================
par  <- read.csv("parametros_D5.csv", colClasses = c(fecha_valoracion = "character", inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
names(cart) <- c("id", "peso"); cart$id <- trimws(cart$id)
fval <- as.Date(par$fecha_valoracion); inicio <- as.Date(par$inicio); v <- par$ventana
lambda <- par$lambda; ga <- par$garch_alfa; gb <- par$garch_beta; H <- par$horizonte_dias
S0 <- par$S0; K <- par$k_put * par$S0; T <- par$T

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
num <- function(x) as.numeric(gsub(",", ".", trimws(x), fixed = TRUE))


# ---- 1. CURVA ---------------------------------------------------------------------
# El archivo trae líneas de comentario (#) del proveedor: se ignoran y se usan las columnas.
lt <- readLines("tasas_mercado.csv", warn = FALSE, encoding = "UTF-8")
lt <- lt[!grepl("^\\s*#", lt) & nzchar(trimws(lt))]
sep_t <- if (lengths(regmatches(lt[1], gregexpr(";", lt[1]))) > 0) ";" else ","
ta <- read.table(text = lt, sep = sep_t, header = TRUE, colClasses = "character", strip.white = TRUE, quote = "\"")
names(ta) <- tolower(trimws(names(ta)))
FILAS_TASAS <- nrow(ta)
ta$tasa <- num(ta$tasa); ta$plazo <- num(ta$plazo); ta$version <- num(ta$version)
ta$orden <- seq_len(nrow(ta))
# Regla 1: si un instrumento aparece más de una vez, vale la versión más alta
o <- order(ta$instrumento, -ta$version, ta$orden); ta <- ta[o, ]
antigua <- duplicated(ta$instrumento)
FILAS_VERSION_ANTIGUA <- sum(antigua); ta <- ta[!antigua, ]
# Regla 2: solo las cotizaciones en estado ok
okk <- tolower(ta$estado) == "ok"
FILAS_STALE <- sum(!okk); ta <- ta[okk, ]
ta <- ta[order(ta$orden), ]
TASAS_USADAS <- nrow(ta)
# Plazo en años
u <- tolower(ta$unidad)
es_dia <- grepl("^d", u); es_mes <- grepl("^m", u); es_sem <- grepl("^s", u)
ta$m <- ifelse(es_dia, ta$plazo / 365, ifelse(es_mes, ta$plazo / 12, ifelse(es_sem, ta$plazo * 7 / 365, ta$plazo)))
PLAZOS_EN_DIAS <- sum(es_dia); PLAZOS_EN_MESES <- sum(es_mes)
# Escala: algunas tasas vienen en % (4,34) y otras en fracción (0,0434). Se elige, para cada una,
# la lectura (x o x/100) más cercana (en escala log) al nivel típico de las tasas del archivo.
x <- ta$tasa
ref <- median(abs(ifelse(abs(x) >= 0.5, x / 100, x)))
en_pct <- abs(log(pmax(abs(x) / 100, 1e-12)) - log(ref)) < abs(log(pmax(abs(x), 1e-12)) - log(ref))
TASAS_EN_PORCENTAJE <- sum(en_pct)
i <- ifelse(en_pct, x / 100, x)
# Convención -> tasa cero continua (la nota del proveedor dice "todo continuo", pero la columna convencion manda)
cv <- tolower(gsub("[^a-z_]", "", tolower(ta$convencion)))
frec <- ifelse(grepl("semestral", cv), 2, ifelse(grepl("trimestral", cv), 4, ifelse(grepl("mensual", cv), 12, 1)))
es_cont <- grepl("contin", cv); es_efec <- grepl("efectiva", cv); es_nom <- grepl("nominal", cv)
ta$z <- ifelse(es_cont, i, ifelse(es_efec, log(1 + i), ifelse(es_nom, frec * log(1 + i / frec), NA)))
if (anyNA(ta$z)) stop("Convención de tasa no reconocida: ", paste(unique(ta$convencion[is.na(ta$z)]), collapse = ", "))
TASAS_CONTINUAS <- sum(es_cont); TASAS_EFECTIVAS <- sum(es_efec)
TASAS_NOMINAL_SEMESTRAL <- sum(es_nom & frec == 2)

# Nelson-Siegel-Svensson: grilla de tau y MCO para los beta
f1 <- function(m, tau) { m <- pmax(m, 1e-10); (1 - exp(-m / tau)) / (m / tau) }
X_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
mejor <- list(sse = Inf)
for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
  Xm <- X_nss(ta$m, t1, t2); fit <- lm.fit(Xm, ta$z)
  if (any(is.na(fit$coefficients))) next
  sse <- sum(fit$residuals^2)
  if (sse < mejor$sse - 1e-18) mejor <- list(sse = sse, b = fit$coefficients, t1 = t1, t2 = t2)
}
B <- unname(mejor$b); TAU1 <- mejor$t1; TAU2 <- mejor$t2
zc <- function(m, shift = 0) as.vector(X_nss(m, TAU1, TAU2) %*% B) + shift
RMSE_PB <- sqrt(mejor$sse / nrow(ta)) * 1e4

# ---- 2a. LEER LAS BASES DEL D4 -----------------------------------------------------------------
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
pr <- pr[pr$fecha <= fval, ]                       # solo datos hasta la fecha de valoración

tc <- read.table("tipo_cambio.csv", sep = ";", dec = ",", header = TRUE, colClasses = "character")
tc <- data.frame(fecha = fecha_de(trimws(tc[[1]]), F_TODOS), x = num(tc[[2]]))
tc <- tc[!is.na(tc$x) & tc$fecha <= fval, ]; tc <- tc[order(tc$fecha), ]

ev <- read.csv("eventos_corporativos.csv", colClasses = "character", strip.white = TRUE)
ev$fecha <- fecha_de(ev$fecha, F_TODOS); ev$valor <- num(ev$valor); ev$tipo <- toupper(ev$tipo)
ev <- ev[ev$fecha <= fval, ]

l1 <- readLines("salidas_de_bolsa.csv", n = 1, warn = FALSE)
sep_s <- if (lengths(regmatches(l1, gregexpr(";", l1))) > 0) ";" else ","
sal <- read.table("salidas_de_bolsa.csv", sep = sep_s, header = TRUE, colClasses = "character", strip.white = TRUE)
sal <- data.frame(id = sal$id, ultimo_dia = fecha_de(sal$ultimo_dia, F_TODOS),
                  ret = num(sal$retorno_final), stringsAsFactors = FALSE)
sal <- sal[!duplicated(sal$id) & sal$ultimo_dia < fval, ]   # salidas conocidas a la fecha de valoración

# ---- 2b. LIMPIAR (reglas del D4) ----------------------------------------------------------------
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

# ---- 2c. CRUZAR (reglas del D4) -----------------------------------------------------------------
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
r   <- ifelse(mismo, ((pr$close * pr$k) / pr$X) / prev_usd - 1, NA)   # cuota SIN dividendos
div <- ifelse(mismo, (pr$D / pr$X) / prev_usd, NA)                     # rendimiento por dividendo del día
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
R <- matrix(0, length(fechas), nrow(cart)); Dm <- R
for (j in seq_len(nrow(cart))) {
  q <- tiene & pr$id == cart$id[j]
  R[pr$t[q], j] <- r[q]; Dm[pr$t[q], j] <- div[q]
  s <- match(cart$id[j], sal$id)
  if (!is.na(s)) R[sal$t_final[s], j] <- sal$ret[s]
}
muestra <- fechas >= inicio
rp <- as.vector(R[muestra, , drop = FALSE] %*% cart$peso)
dp <- as.vector(Dm[muestra, , drop = FALSE] %*% cart$peso)
rmk <- rm_dia[muestra]; fm <- fechas[muestra]
L <- -rp; n <- length(L)



r <- zc(T)                                              # tasa libre de riesgo de la opción, continua

# ---- 2d. q y volatilidades (solo información a la fecha de valoración) -----------------------
n <- length(rp)                                          # retornos diarios desde inicio hasta fecha_valoracion
q <- log(1 + sum(dp[(max(1, n - 252 + 1)):n]))           # dividendos de los últimos 252 días, continuo
sig_hist <- sd(rp[(n - v + 1):n]) * sqrt(252)            # últimos 'ventana' retornos
s2_rm <- s2_g <- rep(NA_real_, n + 1)                    # arranque del D4: varianza de los primeros 'ventana'
s2_rm[v + 1] <- var(rp[1:v]); s2_g[v + 1] <- s2_rm[v + 1]
om <- (1 - ga - gb) * s2_rm[v + 1]
for (t in (v + 2):(n + 1)) {
  s2_rm[t] <- lambda * s2_rm[t - 1] + (1 - lambda) * rp[t - 1]^2
  s2_g[t]  <- om + ga * rp[t - 1]^2 + gb * s2_g[t - 1]
}
sig_ewma <- sqrt(252 * s2_rm[n + 1])                     # RiskMetrics del día siguiente, anualizada
s2L <- om / (1 - ga - gb)                                # varianza de largo plazo del GARCH
s2h <- s2L + (ga + gb)^(0:(H - 1)) * (s2_g[n + 1] - s2L) # pronóstico de varianza día 1..H (día 1 = siguiente)
sig_garch <- sqrt(252 * mean(s2h))                       # sigma de la valoración

# ---- 3. OPCIONES ----------------------------------------------------------------------------
bs <- function(S, K, T, r, q, s) {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  list(put = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2)
}
o <- bs(S0, K, T, r, q, sig_garch)
PUT <- o$put; CALL <- o$call
PARIDAD <- CALL - PUT - (S0 * exp(-q * T) - K * exp(-r * T))
# Binomial CRR europea
N <- par$N_binomial; dt <- T / N; uu <- exp(sig_garch * sqrt(dt)); dd <- 1 / uu
pp <- (exp((r - q) * dt) - dd) / (uu - dd)
ST <- S0 * uu^(N:0) * dd^(0:N); val <- pmax(K - ST, 0)
for (j in N:1) val <- exp(-r * dt) * (pp * val[1:j] + (1 - pp) * val[2:(j + 1)])
BIN_PUT <- val[1]
# Monte Carlo antitético
set.seed(par$semilla_mc); Z <- rnorm(par$n_mc / 2)
mu_T <- (r - q - sig_garch^2 / 2) * T; sT <- sig_garch * sqrt(T)
par_pago <- (pmax(K - S0 * exp(mu_T + sT * Z), 0) + pmax(K - S0 * exp(mu_T - sT * Z), 0)) / 2
MC_PUT <- exp(-r * T) * mean(par_pago); MC_SE <- exp(-r * T) * sd(par_pago) / sqrt(par$n_mc / 2)
# Griegas de la put (vega por 1 punto porcentual de sigma) y probabilidad de ejercicio
DELTA <- -exp(-q * T) * pnorm(-o$d1)
GAMMA <- exp(-q * T) * dnorm(o$d1) / (S0 * sig_garch * sqrt(T))
VEGA  <- S0 * exp(-q * T) * dnorm(o$d1) * sqrt(T) / 100
PROB  <- pnorm(-o$d2)
PUT_HIST <- bs(S0, K, T, r, q, sig_hist)$put; PUT_EWMA <- bs(S0, K, T, r, q, sig_ewma)$put
PERDIDA_MAX <- (S0 - K + PUT * exp(r * T)) / S0
KC <- uniroot(function(k) bs(S0, k, T, r, q, sig_garch)$call - PUT, c(S0 * (1 + 1e-9), S0 * 10), tol = 1e-12)$root

# ---- 4. BONOS ------------------------------------------------------------------------------
bo <- read.csv("bonos_fondo.csv", colClasses = "character", strip.white = TRUE)
names(bo) <- tolower(trimws(names(bo)))
bo$venc <- fecha_de(bo$vencimiento, F_TODOS)
bo$nominal <- num(bo$nominal_usd_mm); bo$cupon <- num(bo$cupon_anual_pct); bo$frec <- num(bo$frecuencia)
vig <- bo$venc > fval
BONOS_VENCIDOS <- sum(!vig); bo <- bo[vig, ]
sumar_meses <- function(d, k) {                          # resta/suma meses; día ajustado al fin de mes
  y <- as.integer(format(d, "%Y")); mo <- as.integer(format(d, "%m")) - 1 + k; dd <- as.integer(format(d, "%d"))
  y <- y + mo %/% 12; mo <- mo %% 12 + 1
  ult <- as.integer(format(as.Date(sprintf("%04d-%02d-01", y + (mo == 12), mo %% 12 + 1)) - 1, "%d"))
  as.Date(sprintf("%04d-%02d-%02d", y, mo, pmin(dd, ult)))
}
flujos <- do.call(rbind, lapply(seq_len(nrow(bo)), function(b) {
  paso <- 12 / bo$frec[b]; fechas_c <- bo$venc[b]; k <- 1
  repeat { f <- sumar_meses(bo$venc[b], -paso * k); if (f <= fval) break; fechas_c <- c(f, fechas_c); k <- k + 1 }
  cf <- rep(bo$nominal[b] * bo$cupon[b] / 100 / bo$frec[b], length(fechas_c))
  cf[length(cf)] <- cf[length(cf)] + bo$nominal[b]
  data.frame(t = as.numeric(fechas_c - fval) / 365, cf = cf)
}))
valor <- function(h = 0) sum(flujos$cf * exp(-zc(flujos$t, h) * flujos$t))
h <- 1e-4; V0 <- valor(); Vm <- valor(-h); Vp <- valor(h)
DUR <- (Vm - Vp) / (2 * V0 * h); CONV <- (Vp + Vm - 2 * V0) / (V0 * h^2); DV01 <- (Vm - Vp) / 2
dy <- par$shock_pb / 1e4
SHOCK_REAL <- valor(dy) / V0 - 1; SHOCK_DUR <- -DUR * dy; SHOCK_DC <- -DUR * dy + 0.5 * CONV * dy^2

# ---- 5. ESCRIBIR ---------------------------------------------------------------------------
res <- data.frame(metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
  "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
  "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
  "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
  "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
  "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(B, TAU1, TAU2, RMSE_PB, r, n, q, sig_hist, sig_ewma, sig_garch,
  PUT, CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, DELTA, GAMMA, VEGA, PROB, PUT_HIST, PUT_EWMA, PERDIDA_MAX, KC,
  nrow(bo), V0, DUR, CONV, DV01, SHOCK_REAL, SHOCK_DUR, SHOCK_DC))
cal <- data.frame(indicador = c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS", "TASAS_EN_PORCENTAJE",
  "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS"),
  valor = c(FILAS_TASAS, FILAS_VERSION_ANTIGUA, FILAS_STALE, TASAS_USADAS, TASAS_EN_PORCENTAJE,
  PLAZOS_EN_DIAS, PLAZOS_EN_MESES, TASAS_CONTINUAS, TASAS_EFECTIVAS, TASAS_NOMINAL_SEMESTRAL, BONOS_VENCIDOS))
write.csv(res, "resultados_D5.csv", row.names = FALSE)
write.csv(cal, "calidad_tasas.csv", row.names = FALSE)
