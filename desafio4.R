# =============================================================================
# Desafío 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: Benjamin Allendes Torrealba   RUT: 21.589.005-8
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y SU cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# Solo R base (no necesita paquetes).
# =============================================================================
par  <- read.csv("parametros_riesgo.csv", colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # sus 20 filas de carteras_D4.csv
names(cart) <- c("id", "peso"); cart$id <- trimws(cart$id)
alfa <- par$alfa; v <- par$ventana; inicio <- as.Date(par$inicio)
lambda <- par$lambda; ga <- par$garch_alfa; gb <- par$garch_beta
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
num <- function(x) as.numeric(gsub(",", ".", trimws(x), fixed = TRUE))

# ---- 1. LEER -----------------------------------------------------------------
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

# ---- 2. LIMPIAR ----------------------------------------------------------------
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

# ---- 3. CRUZAR -----------------------------------------------------------------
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
L <- -rp; n <- length(L)

# ---- 4. RIESGO -----------------------------------------------------------------
VAR_HIST <- unname(quantile(L, alfa)); ES_HIST <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(rp) + sd(rp) * z; ES_NORMAL <- -mean(rp) + sd(rp) * dnorm(z) / (1 - alfa)

tb <- (v + 1):n; Tn <- length(tb)
var_h <- es_h <- var_n <- numeric(Tn)
for (i in seq_along(tb)) {
  w <- L[(tb[i] - v):(tb[i] - 1)]
  var_h[i] <- unname(quantile(w, alfa)); es_h[i] <- mean(w[w >= var_h[i]])
  var_n[i] <- mean(w) + sd(w) * z                        # = -media(r) + s z
}
r_ <- -L
s2_rm <- s2_g <- rep(NA_real_, n + 1)
s2_rm[v + 1] <- var(r_[1:v]); s2_g[v + 1] <- s2_rm[v + 1]
om <- (1 - ga - gb) * s2_rm[v + 1]
for (t in (v + 2):(n + 1)) {
  s2_rm[t] <- lambda * s2_rm[t - 1] + (1 - lambda) * r_[t - 1]^2
  s2_g[t]  <- om + ga * r_[t - 1]^2 + gb * s2_g[t - 1]
}
var_rm <- z * sqrt(s2_rm[tb]); var_g <- z * sqrt(s2_g[tb])
e <- rep(NA_real_, n); e[(v + 1):n] <- L[(v + 1):n] / sqrt(s2_rm[(v + 1):n])
var_f <- rep(NA_real_, Tn)
tf <- if (n >= 2 * v + 1) (2 * v + 1):n else integer(0)
for (t in tf) var_f[t - v] <- sqrt(s2_rm[t]) * unname(quantile(e[(t - v):(t - 1)], alfa))
VAR_RM_SIGUIENTE    <- z * sqrt(s2_rm[n + 1])
VAR_GARCH_SIGUIENTE <- z * sqrt(s2_g[n + 1])
VAR_FHS_SIGUIENTE   <- sqrt(s2_rm[n + 1]) * unname(quantile(e[(n - v + 1):n], alfa))

Lb <- L[tb]
I_h <- as.integer(Lb > var_h); I_n <- as.integer(Lb > var_n)
I_rm <- as.integer(Lb > var_rm); I_g <- as.integer(Lb > var_g)
I_f <- ifelse(is.na(var_f), NA, as.integer(Lb > var_f))

xlog <- function(k, p) if (k == 0) 0 else k * log(p)
kupiec <- function(I, p = 1 - alfa) {
  I <- I[!is.na(I)]; T <- length(I); N <- sum(I); ph <- N / T
  LR <- -2 * (xlog(T - N, 1 - p) + xlog(N, p) - xlog(T - N, 1 - ph) - xlog(N, ph))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}
christ <- function(I) {
  I <- I[!is.na(I)]; a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0; p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  pi_ <- (n01 + n11) / (n00 + n01 + n10 + n11)
  LRind <- -2 * (xlog(n00 + n10, 1 - pi_) + xlog(n01 + n11, pi_) -
                 xlog(n00, 1 - p01) - xlog(n01, p01) - xlog(n10, 1 - p11) - xlog(n11, p11))
  LRcc <- kupiec(I)[["LR"]] + LRind
  c(LRind = LRind, p_ind = pchisq(LRind, 1, lower.tail = FALSE), LRcc = LRcc, p_cc = pchisq(LRcc, 2, lower.tail = FALSE))
}
k_h <- kupiec(I_h); c_h <- christ(I_h)
ES_BT_Z2 <- sum(Lb * I_h / es_h) / (Tn * (1 - alfa)) - 1

RET_ACUM <- prod(1 + rp) - 1
RET_ACUM_MERCADO <- prod(1 + rmk) - 1
BETA_MERCADO <- cov(rp, rmk) / var(rmk)
VAR_HIST_ACTIVO <- unname(quantile(rmk - rp, alfa))

# ---- 5. ESCRIBIR -----------------------------------------------------------------
riesgo <- data.frame(metrica = c(
  "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE", "VAR_FHS_SIGUIENTE",
  "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL", "BT_INCUMPL_RM", "BT_INCUMPL_GARCH",
  "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND", "CHRIST_PVALOR_IND", "CHRIST_LR_CC", "CHRIST_PVALOR_CC",
  "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM", "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH",
  "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS", "ES_BT_Z2",
  "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE, VAR_FHS_SIGUIENTE,
  n, RET_ACUM, Tn, sum(I_h), sum(I_n), sum(I_rm), sum(I_g),
  k_h[["LR"]], k_h[["p"]], c_h[["LRind"]], c_h[["p_ind"]], c_h[["LRcc"]], c_h[["p_cc"]],
  kupiec(I_rm)[["p"]], christ(I_rm)[["p_cc"]], kupiec(I_g)[["p"]], christ(I_g)[["p_cc"]],
  sum(!is.na(I_f)), sum(I_f, na.rm = TRUE), kupiec(I_f)[["p"]], ES_BT_Z2,
  RET_ACUM_MERCADO, BETA_MERCADO, VAR_HIST_ACTIVO))
calidad <- data.frame(indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS",
  "EMISORES_CON_CAMBIO_TICKER", "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
  valor = c(FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER,
            DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA, SPLITS_CARTERA, DIVIDENDOS_CARTERA))
backtest <- data.frame(fecha = format(fm[tb]), perdida = Lb, var_hist = var_h, es_hist = es_h, var_normal = var_n,
  var_rm = var_rm, var_garch = var_g, var_fhs = var_f, incumpl_hist = I_h, incumpl_normal = I_n,
  incumpl_rm = I_rm, incumpl_garch = I_g, incumpl_fhs = I_f)
write.csv(riesgo, "riesgo.csv", row.names = FALSE)
write.csv(calidad, "calidad_datos.csv", row.names = FALSE)
write.csv(backtest, "backtest.csv", row.names = FALSE, na = "")
