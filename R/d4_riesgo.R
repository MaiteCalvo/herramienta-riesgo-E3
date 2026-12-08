# =============================================================================
# Desafio 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: Maite Calvo   RUT: 21494696-3
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y SU cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No usa setwd() ni rutas propias: lee y escribe en la carpeta actual.
# Usa data.table::fread solo para LEER mas rapido si esta instalado; si no, read.table.
# =============================================================================
t_inicio <- Sys.time()
par  <- read.csv("parametros_riesgo.csv", colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # sus 20 filas de carteras_D4.csv
names(cart) <- c("id", "peso")
alfa <- par$alfa; v <- par$ventana; inicio <- as.integer(as.Date(par$inicio))
lam  <- par$lambda; ga <- par$garch_alfa; gb <- par$garch_beta
z    <- qnorm(alfa)

# Convierte texto a fecha (numero de dias) convirtiendo solo los valores distintos (rapido)
a_fecha <- function(x, formato) { u <- unique(x); as.integer(as.Date(u, formato))[match(x, u)] }
usa_dt <- requireNamespace("data.table", quietly = TRUE)
leer_precios <- function(archivo, sep, dec) {
  cl <- c("character", "character", "numeric", "numeric", "numeric")
  if (usa_dt) data.table::fread(archivo, sep = sep, dec = dec, header = TRUE, colClasses = cl, data.table = FALSE)
  else read.table(archivo, sep = sep, dec = dec, header = TRUE, colClasses = cl, quote = "", comment.char = "")
}

# =============================================================================
# 1. LEER
# =============================================================================
maestro <- read.csv("maestro_emisores.csv", colClasses = "character")
m_id <- maestro$id; m_tk <- maestro$ticker
m_desde <- as.integer(as.Date(maestro$desde)); m_hasta <- as.integer(as.Date(maestro$hasta))

scl <- leer_precios("precios_SCL.csv", ";", ",")   # fecha;ticker;cierre;volumen;version (dd/mm/aaaa, CLP)
nyc <- leer_precios("precios_NYC.csv", ",", ".")   # date,ticker,close,volume,version (aaaa-mm-dd, USD)
FILAS_SCL <- nrow(scl); FILAS_NYC <- nrow(nyc)
fecha   <- c(a_fecha(scl[[1]], "%d/%m/%Y"), a_fecha(nyc[[1]], "%Y-%m-%d"))
ticker  <- c(scl[[2]], nyc[[2]])
precio  <- c(scl[[3]], nyc[[3]])
version <- c(scl[[5]], nyc[[5]])
en_clp  <- c(rep(TRUE, FILAS_SCL), rep(FALSE, FILAS_NYC))   # Santiago cotiza en pesos
rm(scl, nyc); invisible(gc())

tc <- read.table("tipo_cambio.csv", sep = ";", dec = ",", header = TRUE, colClasses = c("character", "numeric"))
tc_f <- a_fecha(tc[[1]], "%d-%m-%Y"); tc_v <- tc[[2]]
ok_tc <- !is.na(tc_f) & !is.na(tc_v); tc_f <- tc_f[ok_tc]; tc_v <- tc_v[ok_tc]
o <- order(tc_f); tc_f <- tc_f[o]; tc_v <- tc_v[o]

ev <- read.csv("eventos_corporativos.csv", colClasses = c("character", "character", "character", "numeric"))
names(ev) <- c("ticker", "fecha", "tipo", "valor")
ev_f <- as.integer(as.Date(ev$fecha)); ev_tipo <- toupper(trimws(ev$tipo))

sal <- read.table("salidas_de_bolsa.csv", sep = ";", dec = ",", header = TRUE,
                  colClasses = c("character", "character", "character", "numeric"))
names(sal) <- c("id", "ultimo_dia", "evento", "retorno_final")
sal_ud <- as.integer(as.Date(sal$ultimo_dia))

# Regla 1. Dias habiles del fondo: todas las fechas de cualquiera de las dos bolsas
dias <- sort(unique(fecha)); DIAS_FONDO <- length(dias)

# =============================================================================
# 2. LIMPIAR
# =============================================================================
# Regla 2. Filas corregidas: por cada par fecha-ticker vale la version mas alta
tks <- unique(c(ticker, m_tk, ev$ticker))
ti  <- match(ticker, tks)
clave <- ti * 1e5 + fecha                         # identifica el par fecha-ticker
o <- order(clave, -version)
quedan <- o[!duplicated(clave[o])]
PARES_DUPLICADOS <- length(clave) - length(quedan)
fecha <- fecha[quedan]; ti <- ti[quedan]; precio <- precio[quedan]; en_clp <- en_clp[quedan]
rm(ticker, version, clave, o, quedan); invisible(gc())

# Regla 3. Ticker -> id: el id cuyo ticker estaba vigente en esa fecha (desde <= fecha <= hasta)
m_ti <- match(m_tk, tks)
om <- order(m_ti * 1e5 + m_desde); clave_m <- (m_ti * 1e5 + m_desde)[om]
asignar_id <- function(t_i, f) {
  j <- findInterval(t_i * 1e5 + f, clave_m)      # ultima fila del maestro con ese ticker y desde <= fecha
  j[j == 0] <- NA; jj <- om[j]
  ok <- !is.na(jj) & m_ti[jj] == t_i & f <= m_hasta[jj]
  res <- rep(NA_character_, length(f)); res[which(ok)] <- m_id[jj[which(ok)]]; res
}
id <- asignar_id(ti, fecha)
ok <- !is.na(id)
fecha <- fecha[ok]; precio <- precio[ok]; en_clp <- en_clp[ok]; id <- id[ok]; rm(ti, ok)
EMISORES_CON_CAMBIO_TICKER <- sum(tapply(m_tk, m_id, function(x) length(unique(x))) > 1)

# Regla 4. Salidas de bolsa: las filas posteriores a ultimo_dia no cuentan
ud <- sal_ud[match(id, sal$id)]
post <- !is.na(ud) & fecha > ud
FILAS_POST_SALIDA <- sum(post)                    # pares fecha-ticker (ya sin duplicados) despues de la salida
fecha <- fecha[!post]; precio <- precio[!post]; en_clp <- en_clp[!post]; id <- id[!post]; rm(ud, post)

# =============================================================================
# 3. CRUZAR
# =============================================================================
# Regla 5. Tipo de cambio: si falta la fecha, el ultimo valor disponible anterior
DIAS_FONDO_SIN_TC <- sum(!dias %in% tc_f)
tc_de <- function(f) { k <- findInterval(f, tc_f); k[k == 0] <- NA; tc_v[k] }
X <- rep(1, length(fecha)); X[en_clp] <- tc_de(fecha[en_clp])

# Eventos: se asignan al id con el ticker vigente en la fecha del evento
ev_id <- asignar_id(match(ev$ticker, tks), ev_f)
SPLITS_CARTERA     <- sum(ev_id %in% cart$id & ev_tipo == "SPLIT")
DIVIDENDOS_CARTERA <- sum(ev_id %in% cart$id & ev_tipo == "DIVIDENDO")
ids  <- sort(unique(c(id, sal$id, m_id)))
idi  <- match(id, ids)
clave_fila <- idi * 1e5 + fecha
k <- rep(1, length(fecha)); D <- rep(0, length(fecha))
es_sp <- !is.na(ev_id) & ev_tipo == "SPLIT"
if (any(es_sp)) {
  ksp <- tapply(ev$valor[es_sp], match(ev_id[es_sp], ids) * 1e5 + ev_f[es_sp], prod)
  pos <- match(as.numeric(names(ksp)), clave_fila); k[pos[!is.na(pos)]] <- ksp[!is.na(pos)]
}
es_dv <- !is.na(ev_id) & ev_tipo == "DIVIDENDO"
if (any(es_dv)) {
  dsum <- tapply(ev$valor[es_dv], match(ev_id[es_dv], ids) * 1e5 + ev_f[es_dv], sum)
  pos <- match(as.numeric(names(dsum)), clave_fila); D[pos[!is.na(pos)]] <- dsum[!is.na(pos)]
}

# Regla 6. Retorno total en USD entre filas consecutivas del mismo emisor:
#          r_t = ((P_t * k_t + D_t) / X_t) / (P_t' / X_t') - 1, asignado al dia t
o <- order(idi, fecha)
fecha <- fecha[o]; precio <- precio[o]; X <- X[o]; idi <- idi[o]; k <- k[o]; D <- D[o]
nf <- length(fecha)
mismo <- c(FALSE, idi[-1] == idi[-nf])            # la fila anterior es del mismo emisor
ret <- rep(NA_real_, nf)
ret[mismo] <- ((precio * k + D) / X)[mismo] / (precio / X)[which(mismo) - 1] - 1
di <- match(fecha, dias)                           # posicion del dia del fondo

# Retorno final de las salidas: primer dia habil del fondo despues de ultimo_dia
s_dia <- findInterval(sal_ud, dias) + 1
s_ok  <- s_dia <= length(dias) & sal$id %in% ids
s_dia <- s_dia[s_ok]; s_id <- sal$id[s_ok]; s_ret <- sal$retorno_final[s_ok]

# Regla 8. Indice de mercado: promedio simple de todos los emisores con retorno ese dia
v_ok <- !is.na(ret)
suma <- rowsum(c(ret[v_ok], s_ret), c(di[v_ok], s_dia))
cuenta <- rowsum(rep(1, sum(v_ok) + length(s_ret)), c(di[v_ok], s_dia))
rm_t <- rep(0, length(dias)); rm_t[as.integer(rownames(suma))] <- suma / cuenta

# Regla 7. Cartera con pesos fijos: dias sin fila del emisor -> retorno 0; desde 'inicio'
rp_t <- rep(0, length(dias))
for (q in seq_len(nrow(cart))) {
  r_i <- rep(0, length(dias))
  f_i <- which(ids[idi] == cart$id[q] & v_ok)
  r_i[di[f_i]] <- ret[f_i]
  s_q <- which(s_id == cart$id[q]); r_i[s_dia[s_q]] <- s_ret[s_q]
  rp_t <- rp_t + cart$peso[q] * r_i
}
muestra <- dias >= inicio
fechas <- dias[muestra]; r <- rp_t[muestra]; rmk <- rm_t[muestra]
L <- -r; n <- length(L)

# =============================================================================
# 4. RIESGO
# =============================================================================
# 4.1 Toda la muestra
VAR_HIST <- unname(quantile(L, alfa)); ES_HIST <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(r) + sd(r) * z;    ES_NORMAL <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)

# 4.2 Backtest t = v+1..n con las v perdidas anteriores
bt <- (v + 1):n; Tb <- length(bt)
var_h <- es_h <- var_n <- numeric(Tb)
for (j in seq_along(bt)) {
  w <- L[(bt[j] - v):(bt[j] - 1)]
  var_h[j] <- quantile(w, alfa); es_h[j] <- mean(w[w >= var_h[j]])
  var_n[j] <- mean(w) + sd(w) * z            # = -media(r) + s z
}
# 4.3 RiskMetrics y 4.4 GARCH(1,1) con parametros dados
s2_rm <- s2_g <- rep(NA_real_, n)
s2_rm[v + 1] <- s2_g[v + 1] <- var(r[1:v])
omega <- (1 - ga - gb) * s2_rm[v + 1]
if (n >= v + 2) for (t in (v + 2):n) {
  s2_rm[t] <- lam * s2_rm[t - 1] + (1 - lam) * r[t - 1]^2
  s2_g[t]  <- omega + ga * r[t - 1]^2 + gb * s2_g[t - 1]
}
var_rm <- z * sqrt(s2_rm[bt]); var_g <- z * sqrt(s2_g[bt])
# 4.5 FHS: perdidas estandarizadas con el sigma de RiskMetrics
e <- rep(NA_real_, n); e[bt] <- L[bt] / sqrt(s2_rm[bt])
var_f <- rep(NA_real_, n)
if (n >= 2 * v + 1) for (t in (2 * v + 1):n) var_f[t] <- sqrt(s2_rm[t]) * quantile(e[(t - v):(t - 1)], alfa)
var_f <- var_f[bt]
# 4.6 Siguiente dia (n + 1)
s2_rm_sig <- lam * s2_rm[n] + (1 - lam) * r[n]^2
VAR_RM_SIGUIENTE    <- z * sqrt(s2_rm_sig)
VAR_GARCH_SIGUIENTE <- z * sqrt(omega + ga * r[n]^2 + gb * s2_g[n])
VAR_FHS_SIGUIENTE   <- sqrt(s2_rm_sig) * unname(quantile(e[(n - v + 1):n], alfa))

# Incumplimientos: L_t > VaR_t
Lb <- L[bt]
I_h <- as.integer(Lb > var_h); I_n <- as.integer(Lb > var_n)
I_rm <- as.integer(Lb > var_rm); I_g <- as.integer(Lb > var_g); I_f <- as.integer(Lb > var_f)

# 4.7 Kupiec y Christoffersen (0 * ln 0 = 0)
xlog <- function(cnt, p) if (cnt == 0) 0 else cnt * log(p)
kupiec <- function(I) {
  I <- I[!is.na(I)]; Tn <- length(I); x <- sum(I); p <- 1 - alfa; ph <- x / Tn
  LR <- -2 * (xlog(Tn - x, 1 - p) + xlog(x, p) - xlog(Tn - x, 1 - ph) - xlog(x, ph))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}
christoffersen <- function(I) {
  I <- I[!is.na(I)]; a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  p2  <- (n01 + n11) / (n00 + n01 + n10 + n11)
  LRind <- -2 * (xlog(n00 + n10, 1 - p2) + xlog(n01 + n11, p2) -
                 xlog(n00, 1 - p01) - xlog(n01, p01) - xlog(n10, 1 - p11) - xlog(n11, p11))
  LRcc <- kupiec(I)[["LR"]] + LRind
  c(LRind = LRind, p_ind = pchisq(LRind, 1, lower.tail = FALSE), LRcc = LRcc, p_cc = pchisq(LRcc, 2, lower.tail = FALSE))
}
ku_h <- kupiec(I_h); ch_h <- christoffersen(I_h)

# 4.8 Backtest del ES (Acerbi y Szekely, 2014): Z2 sobre el backtest historico
ES_BT_Z2 <- sum(Lb * I_h / es_h) / (Tb * (1 - alfa)) - 1

# 4.9 Contra el mercado (en la muestra)
RET_ACUM_MERCADO <- prod(1 + rmk) - 1
BETA_MERCADO <- cov(r, rmk) / var(rmk)
VAR_HIST_ACTIVO <- unname(quantile(rmk - r, alfa))

# =============================================================================
# 5. ESCRIBIR
# =============================================================================
riesgo <- data.frame(metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE",
  "VAR_GARCH_SIGUIENTE", "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST",
  "BT_INCUMPL_NORMAL", "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND",
  "CHRIST_PVALOR_IND", "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM",
  "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS",
  "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE, VAR_FHS_SIGUIENTE,
  n, prod(1 + r) - 1, Tb, sum(I_h), sum(I_n), sum(I_rm), sum(I_g),
  ku_h[["LR"]], ku_h[["p"]], ch_h[["LRind"]], ch_h[["p_ind"]], ch_h[["LRcc"]], ch_h[["p_cc"]],
  kupiec(I_rm)[["p"]], christoffersen(I_rm)[["p_cc"]], kupiec(I_g)[["p"]], christoffersen(I_g)[["p_cc"]],
  sum(!is.na(I_f)), sum(I_f, na.rm = TRUE), kupiec(I_f)[["p"]],
  ES_BT_Z2, RET_ACUM_MERCADO, BETA_MERCADO, VAR_HIST_ACTIVO))
write.csv(riesgo, "riesgo.csv", row.names = FALSE)

calidad <- data.frame(indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS",
  "EMISORES_CON_CAMBIO_TICKER", "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
  valor = c(FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER,
  DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA, SPLITS_CARTERA, DIVIDENDOS_CARTERA))
write.csv(calidad, "calidad_datos.csv", row.names = FALSE)

backtest <- data.frame(fecha = format(as.Date(fechas[bt], origin = "1970-01-01")), perdida = Lb,
  var_hist = var_h, es_hist = es_h, var_normal = var_n, var_rm = var_rm, var_garch = var_g, var_fhs = var_f,
  incumpl_hist = I_h, incumpl_normal = I_n, incumpl_rm = I_rm, incumpl_garch = I_g, incumpl_fhs = I_f)
write.csv(backtest, "backtest.csv", row.names = FALSE, na = "")

print(riesgo, digits = 6); print(calidad)
cat(sprintf("Listo en %.0f segundos.\n", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))))
