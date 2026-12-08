# =============================================================================
# Desafio 6 - Pieza 5 de la maqueta: ¿habilidad o suerte? ¿Que modelo de volatilidad pronostica mejor?
# Nombre: Maite Calvo   RUT: 21494696-3
# Uso: Rscript desafio6.R   (en la carpeta con las 6 bases del D4, SU cartera.csv, tbill_3m.csv y parametros_D6.csv)
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
# No usa setwd() ni rutas propias: lee y escribe en la carpeta actual.
# Usa data.table::fread solo para LEER mas rapido si esta instalado; si no, read.table.
# =============================================================================
t_inicio <- Sys.time()

# Lee una fecha aceptando aaaa-mm-dd, mm/dd/aaaa (formato EE.UU.), aaaa/mm/dd y dd-mm-aaaa
leer_fecha <- function(x) {
  x <- trimws(gsub('"', "", as.character(x)))
  f <- as.Date(x, "%Y-%m-%d", optional = TRUE)
  for (fm in c("%m/%d/%Y", "%Y/%m/%d", "%d-%m-%Y", "%Y%m%d")) {
    i <- is.na(f); if (!any(i)) break
    f[i] <- as.Date(x[i], fm, optional = TRUE)
  }
  f
}
num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(gsub('"', "", as.character(x))))))

par  <- read.csv("parametros_D6.csv", colClasses = "character")
inicio <- as.integer(leer_fecha(par$inicio)); fin_est <- as.integer(leer_fecha(par$fin_estimacion))
alfa <- num(par$alfa); v <- as.integer(num(par$ventana)); lam <- num(par$lambda)
ga_d4 <- num(par$garch_alfa_d4); gb_d4 <- num(par$garch_beta_d4)
z <- qnorm(alfa)

cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # mis 20 filas de carteras_D4.csv
names(cart) <- c("id", "peso")

# =============================================================================
# 1. RETORNOS: lector del D4 (reglas 1 a 8), todo el panel
# =============================================================================
a_fecha <- function(x, formato) { u <- unique(x); as.integer(as.Date(u, formato))[match(x, u)] }
usa_dt <- requireNamespace("data.table", quietly = TRUE)
leer_precios <- function(archivo, sep, dec) {
  cl <- c("character", "character", "numeric", "numeric", "numeric")
  if (usa_dt) data.table::fread(archivo, sep = sep, dec = dec, header = TRUE, colClasses = cl, data.table = FALSE)
  else read.table(archivo, sep = sep, dec = dec, header = TRUE, colClasses = cl, quote = "", comment.char = "")
}
maestro <- read.csv("maestro_emisores.csv", colClasses = "character")
m_id <- maestro$id; m_tk <- maestro$ticker
m_desde <- as.integer(as.Date(maestro$desde)); m_hasta <- as.integer(as.Date(maestro$hasta))

scl <- leer_precios("precios_SCL.csv", ";", ",")   # fecha;ticker;cierre;volumen;version (dd/mm/aaaa, CLP)
nyc <- leer_precios("precios_NYC.csv", ",", ".")   # date,ticker,close,volume,version (aaaa-mm-dd, USD)
fecha   <- c(a_fecha(scl[[1]], "%d/%m/%Y"), a_fecha(nyc[[1]], "%Y-%m-%d"))
ticker  <- c(scl[[2]], nyc[[2]])
precio  <- c(scl[[3]], nyc[[3]])
version <- c(scl[[5]], nyc[[5]])
en_clp  <- c(rep(TRUE, nrow(scl)), rep(FALSE, nrow(nyc)))   # Santiago cotiza en pesos
rm(scl, nyc); invisible(gc())
ok <- !is.na(fecha)
fecha <- fecha[ok]; ticker <- ticker[ok]; precio <- precio[ok]; version <- version[ok]; en_clp <- en_clp[ok]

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
dias <- sort(unique(fecha))

# Regla 2. Filas corregidas: por cada par fecha-ticker vale la version mas alta
tks <- unique(c(ticker, m_tk, ev$ticker))
ti  <- match(ticker, tks)
clave <- ti * 1e5 + fecha
o <- order(clave, -version)
quedan <- o[!duplicated(clave[o])]
fecha <- fecha[quedan]; ti <- ti[quedan]; precio <- precio[quedan]; en_clp <- en_clp[quedan]
rm(ticker, version, clave, o, quedan); invisible(gc())

# Regla 3. Ticker -> id: el id cuyo ticker estaba vigente en esa fecha
m_ti <- match(m_tk, tks)
om <- order(m_ti * 1e5 + m_desde); clave_m <- (m_ti * 1e5 + m_desde)[om]
asignar_id <- function(t_i, f) {
  j <- findInterval(t_i * 1e5 + f, clave_m)
  j[j == 0] <- NA; jj <- om[j]
  ok <- !is.na(jj) & m_ti[jj] == t_i & f <= m_hasta[jj]
  res <- rep(NA_character_, length(f)); res[which(ok)] <- m_id[jj[which(ok)]]; res
}
id <- asignar_id(ti, fecha)
ok <- !is.na(id)
fecha <- fecha[ok]; precio <- precio[ok]; en_clp <- en_clp[ok]; id <- id[ok]; rm(ti, ok)

# Regla 4. Salidas de bolsa: las filas posteriores a ultimo_dia no cuentan
ud <- sal_ud[match(id, sal$id)]
post <- !is.na(ud) & fecha > ud
fecha <- fecha[!post]; precio <- precio[!post]; en_clp <- en_clp[!post]; id <- id[!post]; rm(ud, post)

# Regla 5. Tipo de cambio: si falta la fecha, el ultimo valor disponible anterior
tc_de <- function(f) { k <- findInterval(f, tc_f); k[k == 0] <- NA; tc_v[k] }
X <- rep(1, length(fecha)); X[en_clp] <- tc_de(fecha[en_clp])

# Eventos (splits y dividendos) al id con el ticker vigente en la fecha del evento
ev_id <- asignar_id(match(ev$ticker, tks), ev_f)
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

# Regla 6. Retorno total en USD entre filas consecutivas del mismo emisor
o <- order(idi, fecha)
fecha <- fecha[o]; precio <- precio[o]; X <- X[o]; idi <- idi[o]; k <- k[o]; D <- D[o]
nf <- length(fecha)
mismo <- c(FALSE, idi[-1] == idi[-nf])
ret <- rep(NA_real_, nf)
ret[mismo] <- ((precio * k + D) / X)[mismo] / (precio / X)[which(mismo) - 1] - 1
di <- match(fecha, dias)

# Retorno final de las salidas: primer dia habil del fondo despues de ultimo_dia
s_dia <- findInterval(sal_ud, dias) + 1
s_ok  <- s_dia <= length(dias) & sal$id %in% ids
s_dia <- s_dia[s_ok]; s_id <- sal$id[s_ok]; s_ret <- sal$retorno_final[s_ok]

# Regla 8 (D4). Indice de mercado: promedio simple de todos los emisores con retorno ese dia
v_ok <- !is.na(ret)
suma <- rowsum(c(ret[v_ok], s_ret), c(di[v_ok], s_dia))
cuenta <- rowsum(rep(1, sum(v_ok) + length(s_ret)), c(di[v_ok], s_dia))
rm_t <- rep(0, length(dias)); rm_t[as.integer(rownames(suma))] <- suma / cuenta

# Regla 7. Cartera con pesos fijos: dias sin fila del emisor -> retorno 0
rp_t <- rep(0, length(dias))
for (qq in seq_len(nrow(cart))) {
  r_i <- rep(0, length(dias))
  f_i <- which(ids[idi] == cart$id[qq] & v_ok)
  r_i[di[f_i]] <- ret[f_i]
  s_q <- which(s_id == cart$id[qq]); r_i[s_dia[s_q]] <- s_ret[s_q]
  rp_t <- rp_t + cart$peso[qq] * r_i
}
# Regla A. La muestra empieza en 'inicio'; DM hasta fin_estimacion; FM despues, hasta el ultimo dia del panel
muestra <- dias >= inicio
fechas <- dias[muestra]; r <- rp_t[muestra]; rmk <- rm_t[muestra]
N  <- length(r)
is <- fechas <= fin_est; n <- sum(is)
oos <- which(!is)

# =============================================================================
# 2. TASA LIBRE DE RIESGO (regla B): tbill_3m.csv tal como lo publica el proveedor
#    Problemas que se revisan: fechas en mm/dd/aaaa, "." = sin dato, tasa en % anual,
#    dias sin publicacion (feriados de EE.UU.), filas desordenadas o repetidas.
# =============================================================================
tb_raw <- read.csv("tbill_3m.csv", colClasses = "character", strip.white = TRUE, na.strings = character(0))
FILAS_TBILL <- nrow(tb_raw)
tb_f <- as.integer(leer_fecha(tb_raw[[1]]))
tb_v <- num(tb_raw[[2]])                        # "." , vacio o texto -> NA
TBILL_FALTANTES <- sum(is.na(tb_v))
ok_tb <- !is.na(tb_f) & !is.na(tb_v)
tb_f <- tb_f[ok_tb]; tb_v <- tb_v[ok_tb]
o <- order(tb_f); tb_f <- tb_f[o]; tb_v <- tb_v[o]
ult <- !duplicated(tb_f, fromLast = TRUE)        # si una fecha se repite, vale la ultima fila
tb_f <- tb_f[ult]; tb_v <- tb_v[ult]
# Ultima cotizacion valida en o antes de cada dia del fondo
kk <- findInterval(fechas, tb_f); kk[kk == 0] <- NA
dtb3 <- tb_v[kk]
DIAS_FONDO_SIN_TBILL <- sum(!(fechas %in% tb_f))
rf <- dtb3 / 100 / 252
RF_PROMEDIO_PCT <- mean(dtb3[is])

e  <- r - rf                                     # exceso de la cartera
em <- rmk - rf                                   # exceso del mercado

# =============================================================================
# 3. ¿HABILIDAD O SUERTE? (regla C), dentro de muestra
# =============================================================================
e_is <- e[is]; em_is <- em[is]
L <- floor(4 * (n / 100)^(2 / 9))
w <- 1 - (1:L) / (L + 1)                         # pesos de Bartlett
MEDIA_EXCESO <- mean(e_is)
T_CLASICO <- MEDIA_EXCESO / (sd(e_is) / sqrt(n))
dev <- e_is - MEDIA_EXCESO
gam <- function(j) sum(dev[(j + 1):n] * dev[1:(n - j)]) / n
V_nw <- gam(0) + 2 * sum(w * sapply(1:L, gam))
T_NW <- MEDIA_EXCESO / sqrt(V_nw / n)

Xr <- cbind(1, em_is)
XtXi <- solve(crossprod(Xr))
b <- XtXi %*% crossprod(Xr, e_is)
u <- as.vector(e_is - Xr %*% b)
ALFA_ANUAL <- 252 * b[1]; BETA <- b[2]
se_cl <- sqrt(diag(XtXi) * sum(u^2) / (n - 2))
Xu <- Xr * u
S <- crossprod(Xu)
for (j in 1:L) {
  G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])   # sum u_t u_{t-j} x_t x_{t-j}'
  S <- S + w[j] * (G + t(G))
}
se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))
T_ALFA_CLASICO <- b[1] / se_cl[1]
T_ALFA_NW <- b[1] / se_nw[1]
T_BETA_NW <- b[2] / se_nw[2]

# =============================================================================
# 4. GARCH(1,1) ESTIMADO (regla D), dentro de muestra, sobre r (no el exceso), media cero
# =============================================================================
r_is <- r[is]
s0 <- var(r_is)
# Recursion de varianzas sobre un vector de retornos: h_1 = s0, h_t = omega + a r_{t-1}^2 + b h_{t-1}
var_garch <- function(x, a, bb) {
  om <- (1 - a - bb) * s0
  h <- rep(s0, length(x))
  if (length(x) > 1) { h[-1] <- as.vector(stats::filter(om + a * x[-length(x)]^2, bb, method = "recursive", init = s0)) }
  h
}
var_rm <- function(x) {
  h <- rep(s0, length(x))
  if (length(x) > 1) h[-1] <- as.vector(stats::filter((1 - lam) * x[-length(x)]^2, lam, method = "recursive", init = s0))
  h
}
logver <- function(h, x) -0.5 * sum(log(2 * pi) + log(h) + x^2 / h)

mejor <- list(ll = -Inf)
for (ia in 1:30) for (ib in 50:98) {
  if (ia + ib >= 99.5) next                      # sin los pares con alfa + beta >= 0,995 (en enteros, sin error de redondeo)
  a <- ia / 100; bb <- ib / 100
  ll <- logver(var_garch(r_is, a, bb), r_is)
  if (ll > mejor$ll) mejor <- list(ll = ll, a = a, b = bb)   # si empatan, queda el primero
}
GARCH_ALFA <- mejor$a; GARCH_BETA <- mejor$b
GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA <- log(0.5) / log(GARCH_PERSISTENCIA)
GARCH_LOGVER <- mejor$ll
LOGVER_D4 <- logver(var_garch(r_is, ga_d4, gb_d4), r_is)
LOGVER_RM <- logver(var_rm(r_is), r_is)

# =============================================================================
# 5. VALIDACION FUERA DE MUESTRA (regla E): pronosticos con informacion hasta t-1
# =============================================================================
h_g  <- var_garch(r, GARCH_ALFA, GARCH_BETA)     # parte el primer dia de la muestra con s0 (h_t usa r hasta t-1)
h_rm <- var_rm(r)
h_hi <- sapply(oos, function(t) var(r[(t - v):(t - 1)]))   # ultimos 'ventana' retornos antes de t
r_o <- r[oos]
qlike <- function(h) mean(log(h) + r_o^2 / h)
N_OOS <- length(oos)
QLIKE_HIST <- qlike(h_hi); QLIKE_EWMA <- qlike(h_rm[oos]); QLIKE_GARCH <- qlike(h_g[oos])
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))
I_g <- as.integer(-r_o > z * sqrt(h_g[oos]))
INCUMPL_GARCH_OOS <- sum(I_g)
xlog <- function(cnt, p) if (cnt == 0) 0 else cnt * log(p)
kupiec <- function(I) {
  Tn <- length(I); x <- sum(I); p <- 1 - alfa; ph <- x / Tn
  LR <- -2 * (xlog(Tn - x, 1 - p) + xlog(x, p) - xlog(Tn - x, 1 - ph) - xlog(x, ph))
  pchisq(LR, 1, lower.tail = FALSE)
}
KUPIEC_PVALOR_GARCH_OOS <- kupiec(I_g)
om_g <- (1 - GARCH_ALFA - GARCH_BETA) * s0
VOL_GARCH_SIGUIENTE <- sqrt(252 * (om_g + GARCH_ALFA * r[N]^2 + GARCH_BETA * h_g[N]))

# =============================================================================
# 6. ESCRIBIR
# =============================================================================
res <- data.frame(metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW",
  "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW",
  "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM",
  "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS",
  "VOL_GARCH_SIGUIENTE"),
  valor = c(n, MEDIA_EXCESO, T_CLASICO, L, T_NW, ALFA_ANUAL, BETA, T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW,
  GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA, GARCH_LOGVER, LOGVER_D4, LOGVER_RM,
  N_OOS, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO, INCUMPL_GARCH_OOS, KUPIEC_PVALOR_GARCH_OOS,
  VOL_GARCH_SIGUIENTE))
write.csv(res, "resultados_D6.csv", row.names = FALSE)
cal <- data.frame(indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"),
  valor = c(FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT))
write.csv(cal, "calidad_D6.csv", row.names = FALSE)
print(res, digits = 7); print(cal)
cat(sprintf("Listo en %.0f segundos.\n", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))))
