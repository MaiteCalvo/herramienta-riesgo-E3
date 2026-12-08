# =============================================================================
# Desafio 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Maite Calvo   RUT: 21494696-3
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas: resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
# No usa setwd() ni rutas propias: lee y escribe en la carpeta actual.
# Usa data.table::fread solo para LEER mas rapido si esta instalado; si no, read.table.
# =============================================================================
t_inicio <- Sys.time()

# Lee una fecha aceptando aaaa-mm-dd, dd-mm-aaaa o dd/mm/aaaa
leer_fecha <- function(x) {
  x <- trimws(as.character(x))
  f <- as.Date(x, "%Y-%m-%d")
  f[is.na(f)] <- as.Date(x[is.na(f)], "%d-%m-%Y")
  f[is.na(f)] <- as.Date(x[is.na(f)], "%d/%m/%Y")
  f
}
par  <- read.csv("parametros_D5.csv", colClasses = "character")
num  <- function(x) as.numeric(gsub(",", ".", x))
f_val  <- as.integer(leer_fecha(par$fecha_valoracion))   # fecha de valoracion (numero de dias)
inicio <- as.integer(leer_fecha(par$inicio))
v   <- as.integer(num(par$ventana)); lam <- num(par$lambda)
ga  <- num(par$garch_alfa); gb <- num(par$garch_beta)
S0  <- num(par$S0); k_put <- num(par$k_put); TT <- num(par$T)
H   <- as.integer(num(par$horizonte_dias)); NB <- as.integer(num(par$N_binomial))
n_mc <- as.integer(num(par$n_mc)); semilla <- as.integer(num(par$semilla_mc)); shock_pb <- num(par$shock_pb)

cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # mis 20 filas de carteras_D4.csv
names(cart) <- c("id", "peso")

# =============================================================================
# 1. CURVA DE TASAS (regla A)
# =============================================================================
tasas <- read.csv("tasas_mercado.csv", comment.char = "#", colClasses = "character", strip.white = TRUE)
names(tasas) <- tolower(trimws(names(tasas)))
FILAS_TASAS <- nrow(tasas)
tasas$version <- num(tasas$version)
tasas$tasa    <- num(tasas$tasa)
tasas$plazo   <- num(tasas$plazo)
inst <- toupper(trimws(tasas$instrumento))

# Regla de version: por instrumento vale la version mas alta
v_max <- ave(tasas$version, inst, FUN = max)
antigua <- tasas$version < v_max
FILAS_VERSION_ANTIGUA <- sum(antigua)
# Regla de estado: solo se usan las cotizaciones en estado "ok"
estado <- tolower(trimws(tasas$estado))
stale <- !antigua & estado != "ok"
FILAS_STALE <- sum(stale)
usa <- tasas[!antigua & !stale, ]
TASAS_USADAS <- nrow(usa)

# Escala: un bono del Tesoro no rinde 20% o mas; un numero mayor a 0,2 viene en porcentaje
en_pct <- usa$tasa > 0.2
TASAS_EN_PORCENTAJE <- sum(en_pct)
y <- ifelse(en_pct, usa$tasa / 100, usa$tasa)

# Plazo en anos: dias / 365, meses / 12, anos tal cual
unidad <- tolower(trimws(usa$unidad))
es_dia <- grepl("^d", unidad); es_mes <- grepl("^m", unidad)
PLAZOS_EN_DIAS <- sum(es_dia); PLAZOS_EN_MESES <- sum(es_mes)
m <- ifelse(es_dia, usa$plazo / 365, ifelse(es_mes, usa$plazo / 12, usa$plazo))

# Convencion -> tasa cero continua
conv <- tolower(trimws(usa$convencion))
es_cont <- grepl("contin", conv); es_efec <- grepl("efect", conv); es_sem <- grepl("semest", conv)
TASAS_CONTINUAS <- sum(es_cont); TASAS_EFECTIVAS <- sum(es_efec); TASAS_NOMINAL_SEMESTRAL <- sum(es_sem)
if (any(!(es_cont | es_efec | es_sem))) stop("Convencion desconocida en tasas_mercado.csv: ", paste(unique(conv[!(es_cont | es_efec | es_sem)]), collapse = ", "))
zc <- ifelse(es_cont, y, ifelse(es_efec, log(1 + y), 2 * log(1 + y / 2)))

# Nelson-Siegel-Svensson: dados tau1 y tau2 los beta salen por MCO; se recorre la grilla
f1 <- function(m, tau) ifelse(m == 0, 1, (1 - exp(-m / tau)) / (m / tau))   # limite m -> 0 es 1
X_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
mejor <- list(sse = Inf)
for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
  Xm <- X_nss(m, t1, t2)
  b  <- qr.coef(qr(Xm), zc)
  if (anyNA(b)) next
  sse <- sum((zc - Xm %*% b)^2)
  if (sse < mejor$sse) mejor <- list(sse = sse, b = b, t1 = t1, t2 = t2)   # si empatan, queda el primero
}
B <- unname(mejor$b); TAU1 <- mejor$t1; TAU2 <- mejor$t2
RMSE_PB <- sqrt(mejor$sse / length(zc)) * 1e4
z_curva <- function(mm) as.vector(X_nss(mm, TAU1, TAU2) %*% B)
r <- z_curva(TT)                                  # tasa libre de riesgo continua de la opcion

# =============================================================================
# 2. SUBYACENTE: lector del D4 (reglas 1 a 7), solo hasta la fecha de valoracion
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
hasta_val <- !is.na(fecha) & fecha <= f_val                 # SOLO informacion disponible a la fecha de valoracion
fecha <- fecha[hasta_val]; ticker <- ticker[hasta_val]; precio <- precio[hasta_val]
version <- version[hasta_val]; en_clp <- en_clp[hasta_val]; rm(hasta_val); invisible(gc())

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

# Regla 6. Retorno en USD entre filas consecutivas del mismo emisor
#   total:  r_t = ((P_t k_t + D_t)/X_t) / (P_t'/X_t') - 1
#   precio (cuota SIN dividendos): lo mismo con D_t = 0
o <- order(idi, fecha)
fecha <- fecha[o]; precio <- precio[o]; X <- X[o]; idi <- idi[o]; k <- k[o]; D <- D[o]
nf <- length(fecha)
mismo <- c(FALSE, idi[-1] == idi[-nf])
ret <- ret_p <- rep(NA_real_, nf)
ant <- (precio / X)[which(mismo) - 1]
ret[mismo]   <- ((precio * k + D) / X)[mismo] / ant - 1
ret_p[mismo] <- ((precio * k) / X)[mismo] / ant - 1
di <- match(fecha, dias)

# Retorno final de las salidas: primer dia habil del fondo despues de ultimo_dia (si es <= fecha de valoracion)
s_dia <- findInterval(sal_ud, dias) + 1
s_ok  <- s_dia <= length(dias) & sal$id %in% ids
s_dia <- s_dia[s_ok]; s_id <- sal$id[s_ok]; s_ret <- sal$retorno_final[s_ok]

# Regla 7. Cartera con pesos fijos: dias sin fila del emisor -> retorno 0; desde 'inicio'
v_ok <- !is.na(ret)
rp_t <- rpp_t <- rep(0, length(dias))
for (qq in seq_len(nrow(cart))) {
  r_i <- rp_i <- rep(0, length(dias))
  f_i <- which(ids[idi] == cart$id[qq] & v_ok)
  r_i[di[f_i]] <- ret[f_i]; rp_i[di[f_i]] <- ret_p[f_i]
  s_q <- which(s_id == cart$id[qq]); r_i[s_dia[s_q]] <- s_ret[s_q]; rp_i[s_dia[s_q]] <- s_ret[s_q]
  rp_t  <- rp_t  + cart$peso[qq] * r_i
  rpp_t <- rpp_t + cart$peso[qq] * rp_i
}
muestra <- dias >= inicio & dias <= f_val
r_tot <- rp_t[muestra]                    # retorno total de la cartera (con dividendos)
rc    <- rpp_t[muestra]                   # retorno de precio = retorno de la cuota (sin dividendos)
n <- length(rc)

# q: d_t = parte del retorno que viene de dividendos; suma de los ultimos 252 dias; q = ln(1 + suma)
d_t <- r_tot - rc
q <- log(1 + sum(tail(d_t, 252)))
# sigma historica: desv. estandar muestral de los ultimos 'ventana' retornos x raiz(252)
sig_hist <- sd(tail(rc, v)) * sqrt(252)
# sigma EWMA (RiskMetrics del D4) para el dia siguiente, anualizada
s2e <- rep(NA_real_, n); s2e[v + 1] <- var(rc[1:v])
for (t in (v + 2):n) s2e[t] <- lam * s2e[t - 1] + (1 - lam) * rc[t - 1]^2
sig_ewma <- sqrt(252 * (lam * s2e[n] + (1 - lam) * rc[n]^2))
# sigma GARCH(1,1) del horizonte: promedio de la varianza diaria pronosticada para los H dias siguientes
s2g <- rep(NA_real_, n); s2g[v + 1] <- var(rc[1:v]); sbar <- s2g[v + 1]
omega <- (1 - ga - gb) * sbar                     # varianza de largo plazo = sbar
for (t in (v + 2):n) s2g[t] <- omega + ga * rc[t - 1]^2 + gb * s2g[t - 1]
s2_sig <- omega + ga * rc[n]^2 + gb * s2g[n]                  # dia n+1 (el primero del horizonte)
s2_h <- sbar + (ga + gb)^(0:(H - 1)) * (s2_sig - sbar)         # dias n+1 ... n+H
sig_garch <- sqrt(252 * mean(s2_h))

# =============================================================================
# 3. OPCIONES (regla C): europeas, K = k_put x S0, plazo T, sigma = GARCH del horizonte
# =============================================================================
K <- k_put * S0
bs <- function(S, K, r, q, sig, T) {
  d1 <- (log(S / K) + (r - q + sig^2 / 2) * T) / (sig * sqrt(T)); d2 <- d1 - sig * sqrt(T)
  list(put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2)
}
o_bs <- bs(S0, K, r, q, sig_garch, TT)
BS_PUT <- o_bs$put; BS_CALL <- o_bs$call
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-q * TT) - K * exp(-r * TT))
# Griegas de la put
PUT_DELTA <- -exp(-q * TT) * pnorm(-o_bs$d1)
PUT_GAMMA <- exp(-q * TT) * dnorm(o_bs$d1) / (S0 * sig_garch * sqrt(TT))
PUT_VEGA  <- S0 * exp(-q * TT) * dnorm(o_bs$d1) * sqrt(TT) / 100     # por 1 punto porcentual de sigma
PROB_EJERCICIO <- pnorm(-o_bs$d2)

# Binomial CRR de N pasos (europea)
dt <- TT / NB; u <- exp(sig_garch * sqrt(dt)); dd <- 1 / u
p <- (exp((r - q) * dt) - dd) / (u - dd)
ST <- S0 * u^(NB:0) * dd^(0:NB)
V <- pmax(K - ST, 0)
for (j in NB:1) V <- exp(-r * dt) * (p * V[1:j] + (1 - p) * V[2:(j + 1)])
BIN_PUT <- V[1]

# Monte Carlo con variables antiteticas
set.seed(semilla)
Z <- rnorm(n_mc / 2)
deriva <- (r - q - sig_garch^2 / 2) * TT; difu <- sig_garch * sqrt(TT)
pago_par <- (pmax(K - S0 * exp(deriva + difu * Z), 0) + pmax(K - S0 * exp(deriva - difu * Z), 0)) / 2
MC_PUT <- exp(-r * TT) * mean(pago_par)
MC_SE  <- exp(-r * TT) * sd(pago_par) / sqrt(n_mc / 2)

# Sensibilidad a sigma
BS_PUT_SIGMA_HIST <- bs(S0, K, r, q, sig_hist, TT)$put
BS_PUT_SIGMA_EWMA <- bs(S0, K, r, q, sig_ewma, TT)$put
# Perdida maxima cubierta (la prima se financia al plazo)
PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(r * TT)) / S0
# Collar de costo cero: Kc > S0 tal que call(Kc) = put
dif_collar <- function(Kc) bs(S0, Kc, r, q, sig_garch, TT)$call - BS_PUT
COLLAR_K_CALL <- if (dif_collar(S0) > 0) uniroot(dif_collar, c(S0, S0 * 20), tol = 1e-12)$root else NA_real_

# =============================================================================
# 4. BONOS (regla D)
# =============================================================================
bonos <- read.csv("bonos_fondo.csv", colClasses = "character", strip.white = TRUE)
names(bonos) <- tolower(trimws(names(bonos)))
venc <- leer_fecha(bonos$vencimiento)
vig <- !is.na(venc) & as.integer(venc) > f_val
BONOS_VENCIDOS <- sum(!vig); N_BONOS_VIGENTES <- sum(vig)

# Resta 'meses' a una fecha; si el dia no existe en ese mes, usa el ultimo dia del mes
restar_meses <- function(f, meses) {
  a <- as.integer(format(f, "%Y")); mm <- as.integer(format(f, "%m")); d <- as.integer(format(f, "%d"))
  tot <- a * 12 + (mm - 1) - meses; a2 <- tot %/% 12; m2 <- tot %% 12 + 1
  primero_sig <- as.Date(sprintf("%04d-%02d-01", a2 + (m2 == 12), m2 %% 12 + 1))
  ult <- as.integer(format(primero_sig - 1, "%d"))
  as.Date(sprintf("%04d-%02d-%02d", a2, m2, pmin(d, ult)))
}
t_cf <- c(); cf <- c()
for (b in which(vig)) {
  nom <- num(bonos$nominal_usd_mm[b]); cup <- num(bonos$cupon_anual_pct[b]) / 100
  fr <- num(bonos$frecuencia[b]); paso <- 12 / fr
  fechas_cup <- c(); j <- 0
  repeat {
    fc <- restar_meses(venc[b], j * paso)
    if (as.integer(fc) <= f_val) break
    fechas_cup <- c(fechas_cup, as.integer(fc)); j <- j + 1
  }
  flujo <- rep(nom * cup / fr, length(fechas_cup))
  flujo[1] <- flujo[1] + nom                       # el primero de la lista es el vencimiento
  t_cf <- c(t_cf, (fechas_cup - f_val) / 365); cf <- c(cf, flujo)
}
valor <- function(h) sum(cf * exp(-(z_curva(t_cf) + h) * t_cf))
h <- 1e-4
V0 <- valor(0); Vmas <- valor(h); Vmen <- valor(-h)
DURACION_MOD <- (Vmen - Vmas) / (2 * V0 * h)
CONVEXIDAD   <- (Vmas + Vmen - 2 * V0) / (V0 * h^2)
DV01 <- (Vmen - Vmas) / 2
dy <- shock_pb / 1e4
CAMBIO_SHOCK_REAL     <- valor(dy) / V0 - 1
CAMBIO_SHOCK_DURACION <- -DURACION_MOD * dy
CAMBIO_SHOCK_DUR_CONV <- -DURACION_MOD * dy + 0.5 * CONVEXIDAD * dy^2

# =============================================================================
# 5. ESCRIBIR
# =============================================================================
res <- data.frame(metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
  "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
  "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
  "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
  "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
  "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(B, TAU1, TAU2, RMSE_PB, r, n, q, sig_hist, sig_ewma, sig_garch,
  BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, PUT_DELTA, PUT_GAMMA, PUT_VEGA, PROB_EJERCICIO,
  BS_PUT_SIGMA_HIST, BS_PUT_SIGMA_EWMA, PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL,
  N_BONOS_VIGENTES, V0, DURACION_MOD, CONVEXIDAD, DV01,
  CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION, CAMBIO_SHOCK_DUR_CONV))
res$valor <- sprintf("%.15g", res$valor)          # punto decimal, 15 cifras significativas
write.csv(res, "resultados_D5.csv", row.names = FALSE, quote = FALSE)

cal <- data.frame(indicador = c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS",
  "TASAS_EN_PORCENTAJE", "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS",
  "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS"),
  valor = c(FILAS_TASAS, FILAS_VERSION_ANTIGUA, FILAS_STALE, TASAS_USADAS, TASAS_EN_PORCENTAJE,
  PLAZOS_EN_DIAS, PLAZOS_EN_MESES, TASAS_CONTINUAS, TASAS_EFECTIVAS, TASAS_NOMINAL_SEMESTRAL, BONOS_VENCIDOS))
write.csv(cal, "calidad_tasas.csv", row.names = FALSE, quote = FALSE)

cat("Ultimo dia usado:", format(as.Date(max(dias[muestra]), origin = "1970-01-01")), "\n")
print(res); print(cal)
cat(sprintf("Listo en %.0f segundos.\n", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))))
