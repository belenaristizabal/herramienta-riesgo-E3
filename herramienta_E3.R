# =============================================================================
# FIN443 - Examen E3, Parte B: herramienta de riesgo de una cartera regional
# Autora: Belén Aristizábal
#
# Uso (un solo comando):
#   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
#   ej.: Rscript herramienta_E3.R ../base_E3 21534458-4 salida
#
# Une las piezas de los desafíos en un solo recorrido:
#   datos crudos -> retornos (lector del D4) -> riesgo y backtest del VaR (D4)
#   -> cobertura con opciones y riesgo de tasas (D5) -> habilidad o suerte y
#   validación de modelos de volatilidad (D6).
#
# Escribe en <carpeta_salida>:
#   resultados_E3.csv  (metrica,valor: las 30 métricas del examen, en orden)
#   riesgo_D4.csv, calidad_datos_D4.csv, backtest_D4.csv   (salida completa del D4)
#   resultados_D5.csv, calidad_tasas_D5.csv                 (salida completa del D5)
#   resultados_D6.csv, calidad_D6.csv                       (salida completa del D6)
#   cartera_usada.csv                                       (la cartera del RUT)
#
# Solo usa R base (stats). Si el paquete data.table está instalado, lo usa para
# leer los precios más rápido; si no, usa read.csv. No modifica la carpeta de
# datos y no usa rutas fijas.
# =============================================================================

t_inicio <- Sys.time()
args <- commandArgs(trailingOnly = TRUE)
# Para probarla en RStudio con Source (sin argumentos): usa la carpeta del script,
# la base descomprimida en ../base_E3, mi RUT y la carpeta "salida".
# Con Rscript y 3 argumentos (como la ejecuta el profesor) esto no se usa.
if (length(args) < 3 && interactive()) {
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    setwd(dirname(rstudioapi::getSourceEditorContext()$path))
  }
  args <- c("../base_E3", "21534458-4", "salida")
}
if (length(args) < 3) {
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
}
DATOS  <- args[1]
RUT    <- args[2]
SALIDA <- args[3]
if (!dir.exists(DATOS)) stop("No existe la carpeta de datos: ", DATOS, call. = FALSE)
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
ruta <- function(f) {
  p <- file.path(DATOS, f)
  if (!file.exists(p)) stop("Falta el archivo ", f, " en ", DATOS, call. = FALSE)
  p
}
salida <- function(f) file.path(SALIDA, f)
msg <- function(...) cat(sprintf("[%5.1f s] ", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))), ..., "\n", sep = "")

OFFSET <- 200000   # para que la clave id*1e6 + (día + OFFSET) sea siempre positiva

# =============================================================================
# 0. UTILIDADES (lectura robusta de los archivos del curso)
# =============================================================================
detectar_sep <- function(path_o_linea, es_linea = FALSE) {
  h <- if (es_linea) path_o_linea else readLines(path_o_linea, n = 1, warn = FALSE)
  if (grepl(";", h, fixed = TRUE)) ";" else ","
}
a_num <- function(x, sep) {            # texto -> número (coma decimal si el archivo usa ';')
  x <- trimws(x)
  as.numeric(if (sep == ";") chartr(",", ".", x) else x)
}
a_dias <- function(x) {                # texto de fecha -> días desde 1970; formato elemento a elemento
  x <- substr(trimws(as.character(x)), 1, 10)
  out <- rep(NA_integer_, length(x))
  f1 <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
  f2 <- grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", x)
  f3 <- grepl("^[0-9]{2}-[0-9]{2}-[0-9]{4}$", x)
  if (any(f1)) out[f1] <- as.integer(as.Date(x[f1], format = "%Y-%m-%d"))
  if (any(f2)) out[f2] <- as.integer(as.Date(x[f2], format = "%d/%m/%Y"))
  if (any(f3)) out[f3] <- as.integer(as.Date(x[f3], format = "%d-%m-%Y"))
  malo <- !(f1 | f2 | f3) & nzchar(x)
  if (any(malo)) stop("Formato de fecha no reconocido: ", x[malo][1], call. = FALSE)
  out
}
leer_chr <- function(path) {           # archivo chico: todo como texto, separador autodetectado
  sep <- detectar_sep(path)
  df <- read.csv(path, sep = sep, colClasses = "character", strip.white = TRUE,
                 fileEncoding = "UTF-8-BOM", check.names = FALSE)
  names(df) <- tolower(trimws(names(df)))
  list(df = df, sep = sep)
}
leer_param <- function(f) {
  p <- leer_chr(ruta(f))
  list(get = function(nm) {
    nm <- tolower(nm)
    if (!nm %in% names(p$df)) stop("Falta el parámetro ", nm, " en ", f, call. = FALSE)
    p$df[[nm]][1]
  }, num = function(nm) {
    nm <- tolower(nm)
    if (!nm %in% names(p$df)) stop("Falta el parámetro ", nm, " en ", f, call. = FALSE)
    a_num(p$df[[nm]][1], p$sep)
  })
}
fmt <- function(x) sprintf("%.15g", as.numeric(x))
escribir_metricas <- function(lst, archivo, col1 = "metrica") {
  writeLines(c(paste0(col1, ",valor"), paste0(names(lst), ",", vapply(lst, fmt, ""))), archivo)
}

# pruebas de backtest (clase 4): 0 * ln 0 = 0 y p-valores P(chi2_k > LR)
xlogy <- function(x, y) if (x == 0) 0 else x * log(y)
kupiec <- function(I, alfa) {
  T <- length(I); x <- sum(I); p <- 1 - alfa
  -2 * ((xlogy(T - x, 1 - p) + xlogy(x, p)) - (xlogy(T - x, 1 - x / T) + xlogy(x, x / T)))
}
christ_ind <- function(I) {
  I <- as.integer(I); a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1)
  n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  pi_  <- (n01 + n11) / (n00 + n01 + n10 + n11)
  pi01 <- if ((n00 + n01) > 0) n01 / (n00 + n01) else 0
  pi11 <- if ((n10 + n11) > 0) n11 / (n10 + n11) else 0
  ll0 <- xlogy(n00 + n10, 1 - pi_) + xlogy(n01 + n11, pi_)
  ll1 <- xlogy(n00, 1 - pi01) + xlogy(n01, pi01) + xlogy(n10, 1 - pi11) + xlogy(n11, pi11)
  -2 * (ll0 - ll1)
}
pruebas <- function(I, alfa) {
  lk <- kupiec(I, alfa); li <- christ_ind(I)
  c(lk, pchisq(lk, 1, lower.tail = FALSE), li, pchisq(li, 1, lower.tail = FALSE),
    lk + li, pchisq(lk + li, 2, lower.tail = FALSE))
}

# =============================================================================
# 1. LA CARTERA DEL RUT (carteras_E3.csv: rut,id,peso)
# =============================================================================
norm_rut <- function(x) toupper(gsub("[^0-9Kk]", "", x))   # 21.534.458-4 = 21534458-4 = 215344584
tmp <- leer_chr(ruta("carteras_E3.csv")); cars <- tmp$df
cars$peso_n <- a_num(cars$peso, tmp$sep)
cart <- cars[norm_rut(cars$rut) == norm_rut(RUT), c("id", "peso_n")]
names(cart) <- c("id", "peso")
cart$id <- trimws(cart$id)
if (nrow(cart) == 0) stop("El RUT ", RUT, " no está en carteras_E3.csv", call. = FALSE)
if (anyDuplicated(cart$id)) {                                # por si un emisor viniera repetido
  cart <- aggregate(peso ~ id, data = cart, FUN = sum)
}
if (abs(sum(cart$peso) - 1) > 1e-6) warning("Los pesos del RUT suman ", sum(cart$peso), " (no 1)")
write.csv(cart, salida("cartera_usada.csv"), row.names = FALSE)
msg("Cartera de ", RUT, ": ", nrow(cart), " emisores")

# =============================================================================
# 2. LECTOR DE DATOS CRUDOS (pieza del D4): retorno diario en USD de cada emisor
#    Reglas 1 a 8 del D4: días del fondo, versiones, ticker -> id, salidas de bolsa,
#    tipo de cambio, splits y dividendos, índice de mercado equiponderado.
# =============================================================================
mae <- leer_chr(ruta("maestro_emisores.csv"))$df
names(mae)[1:6] <- c("id", "ticker", "bolsa", "moneda", "desde", "hasta")
mae$id <- trimws(mae$id); mae$ticker <- trimws(mae$ticker)
mae$bolsa <- toupper(trimws(mae$bolsa)); mae$moneda <- toupper(trimws(mae$moneda))
ids_unicos <- unique(mae$id)
mae$idx <- match(mae$id, ids_unicos)
mae$d0 <- a_dias(mae$desde); mae$d1 <- a_dias(mae$hasta)
mae$clp <- mae$moneda == "CLP"
n_emisores <- length(ids_unicos)
EMISORES_CON_CAMBIO_TICKER <- sum(tapply(mae$ticker, mae$id, function(x) length(unique(x))) > 1)
ids_cart <- match(cart$id, ids_unicos)
if (anyNA(ids_cart)) stop("Hay ids de la cartera que no están en el maestro: ",
                          paste(cart$id[is.na(ids_cart)], collapse = ", "), call. = FALSE)

leer_precios <- function(path, bolsa) {
  sep <- detectar_sep(path)
  if (requireNamespace("data.table", quietly = TRUE)) {
    df <- data.table::fread(path, sep = sep, select = c(1, 2, 3, 5), colClasses = "character",
                            header = TRUE, data.table = FALSE, showProgress = FALSE)
  } else {
    df <- read.csv(path, sep = sep, colClasses = c("character", "character", "character", "NULL", "character"),
                   fileEncoding = "UTF-8-BOM")
  }
  names(df) <- c("fecha", "ticker", "cierre", "version")
  n_filas <- nrow(df)
  uf <- unique(df$fecha); dias_u <- a_dias(uf); d <- dias_u[match(df$fecha, uf)]
  ut <- unique(trimws(df$ticker)); tcode <- match(trimws(df$ticker), ut)
  cierre <- a_num(df$cierre, sep); ver <- as.numeric(df$version)
  rm(df); invisible(gc())
  # filas corregidas: vale la versión más alta de cada par fecha-ticker
  key <- tcode * 1e7 + (d + OFFSET)
  o <- order(key, ver)
  ks <- key[o]
  ultimo <- c(ks[-1] != ks[-length(ks)], TRUE)
  sel <- o[ultimo]
  n_dup <- n_filas - length(sel)
  tcode <- tcode[sel]; d <- d[sel]; cierre <- cierre[sel]
  # ticker -> id según la fecha de vigencia (desde <= fecha <= hasta)
  mb <- mae[mae$bolsa == bolsa, ]
  rk <- ave(seq_len(nrow(mb)), mb$ticker, FUN = seq_along)
  idx <- rep(NA_integer_, length(d)); clp <- rep(NA, length(d))
  for (j in seq_len(max(c(rk, 0)))) {
    sub <- which(rk == j)
    mm <- sub[match(ut, mb$ticker[sub])]
    mr <- mm[tcode]
    ok <- !is.na(mr) & is.na(idx)
    ok[ok] <- d[ok] >= mb$d0[mr[ok]] & d[ok] <= mb$d1[mr[ok]]
    idx[ok] <- mb$idx[mr[ok]]; clp[ok] <- mb$clp[mr[ok]]
  }
  v <- !is.na(idx) & is.finite(cierre)
  list(n_filas = n_filas, n_dup = n_dup, fechas = unique(dias_u),
       idx = idx[v], d = d[v], P = cierre[v], clp = clp[v])
}

# salidas de bolsa
tmp <- leer_chr(ruta("salidas_de_bolsa.csv")); sal <- tmp$df
names(sal)[1:4] <- c("id", "ultimo_dia", "evento", "retorno_final")
sal$retorno_final <- a_num(sal$retorno_final, tmp$sep)
sal$idx <- match(trimws(sal$id), ids_unicos)
sal <- sal[!is.na(sal$idx), ]
sal$ud <- a_dias(sal$ultimo_dia)
ud_por_id <- rep(Inf, n_emisores)
ud_por_id[sal$idx] <- sal$ud

msg("Leyendo precios...")
ps <- leer_precios(ruta("precios_SCL.csv"), "SCL")
pn <- leer_precios(ruta("precios_NYC.csv"), "NYC")
FILAS_SCL <- ps$n_filas; FILAS_NYC <- pn$n_filas; PARES_DUPLICADOS <- ps$n_dup + pn$n_dup
fondo <- sort(unique(c(ps$fechas, pn$fechas)))          # días hábiles del fondo (regla 1)
nd <- length(fondo)
idx <- c(ps$idx, pn$idx); dd <- c(ps$d, pn$d); P <- c(ps$P, pn$P); clp <- c(ps$clp, pn$clp)
rm(ps, pn); invisible(gc())

post <- dd > ud_por_id[idx]                              # regla 4: después de la salida no cuentan
FILAS_POST_SALIDA <- sum(post)
idx <- idx[!post]; dd <- dd[!post]; P <- P[!post]; clp <- clp[!post]

# tipo de cambio (regla 5): último valor disponible anterior
tmp <- leer_chr(ruta("tipo_cambio.csv")); tc <- tmp$df
names(tc)[1:2] <- c("fecha", "x")
tc$d <- a_dias(tc$fecha); tc$x <- a_num(tc$x, tmp$sep)
tc <- tc[is.finite(tc$x) & !is.na(tc$d), ]
tc <- tc[order(tc$d), ]
tc <- tc[!duplicated(tc$d, fromLast = TRUE), ]
DIAS_FONDO_SIN_TC <- sum(!(fondo %in% tc$d))
pos_tc <- findInterval(fondo, tc$d); pos_tc[pos_tc == 0] <- 1
X_fondo <- tc$x[pos_tc]

# eventos corporativos (ticker vigente en la fecha)
tmp <- leer_chr(ruta("eventos_corporativos.csv")); ev <- tmp$df
names(ev)[1:4] <- c("ticker", "fecha", "tipo", "valor")
ev$ticker <- trimws(ev$ticker)
ev$tipo <- toupper(trimws(ev$tipo)); ev$valor <- a_num(ev$valor, tmp$sep)
ev$d <- a_dias(ev$fecha)
ev <- merge(ev, mae[, c("ticker", "idx", "d0", "d1")], by = "ticker")
ev <- ev[ev$d >= ev$d0 & ev$d <= ev$d1, ]
en_cart <- ev$idx %in% ids_cart
SPLITS_CARTERA <- sum(en_cart & ev$tipo == "SPLIT")
DIVIDENDOS_CARTERA <- sum(en_cart & ev$tipo == "DIVIDENDO")
ev$key <- ev$idx * 1e6 + (ev$d + OFFSET)
evs <- ev[ev$tipo == "SPLIT", ]; evd <- ev[ev$tipo == "DIVIDENDO", ]
keys_all <- sort(unique(ev$key[ev$tipo %in% c("SPLIT", "DIVIDENDO")]))
k_all <- rep(1, length(keys_all)); D_all <- rep(0, length(keys_all))
if (nrow(evs) > 0) {
  g <- match(evs$key, unique(evs$key))
  k_all[match(unique(evs$key), keys_all)] <- exp(rowsum(log(evs$valor), g, reorder = FALSE)[, 1])
}
if (nrow(evd) > 0) {
  g <- match(evd$key, unique(evd$key))
  D_all[match(unique(evd$key), keys_all)] <- rowsum(evd$valor, g, reorder = FALSE)[, 1]
}

# retorno total en USD entre filas consecutivas del mismo emisor (regla 6)
key <- idx * 1e6 + (dd + OFFSET)
o <- order(key)
idx <- idx[o]; dd <- dd[o]; P <- P[o]; clp <- clp[o]; key <- key[o]
pe <- match(key, keys_all)
k <- ifelse(is.na(pe), 1, k_all[pe])
D <- ifelse(is.na(pe), 0, D_all[pe])
day <- match(dd, fondo)
X <- ifelse(clp, X_fondo[day], 1)
N <- length(idx)
mismo <- c(FALSE, idx[-1] == idx[-N])
base_prev <- c(NA, (P / X)[-N])
r_tot    <- ((P * k + D) / X) / base_prev - 1     # retorno total (D4 y D6)
r_precio <- ((P * k) / X) / base_prev - 1         # retorno de la cuota, sin dividendo (D5)
r_div    <- (D / X) / base_prev                   # parte del retorno que viene del dividendo (D5)
r_tot[!mismo] <- 0; r_precio[!mismo] <- 0; r_div[!mismo] <- 0

# retorno final de las salidas: primer día hábil del fondo después de ultimo_dia
sal_day <- findInterval(sal$ud, fondo) + 1
sal_ok <- sal_day <= nd

# índice de mercado equiponderado con todos los emisores (regla 8)
suma <- numeric(nd)
s_ <- rowsum(r_tot[mismo], day[mismo]); suma[as.integer(rownames(s_))] <- s_[, 1]
cuenta <- as.numeric(tabulate(day[mismo], nd))
for (j in which(sal_ok)) {
  suma[sal_day[j]] <- suma[sal_day[j]] + sal$retorno_final[j]
  cuenta[sal_day[j]] <- cuenta[sal_day[j]] + 1
}
rm_all <- ifelse(cuenta > 0, suma / pmax(cuenta, 1), 0)

# cartera: matrices días x emisores (total, precio, dividendo)
Rt <- Rp <- Rd <- matrix(0, nrow = nd, ncol = length(ids_cart))
sel <- mismo & (idx %in% ids_cart)
pos <- cbind(day[sel], match(idx[sel], ids_cart))
Rt[pos] <- r_tot[sel]; Rp[pos] <- r_precio[sel]; Rd[pos] <- r_div[sel]
for (j in which(sal_ok)) {
  cj <- match(sal$idx[j], ids_cart)
  if (!is.na(cj)) {
    Rt[sal_day[j], cj] <- sal$retorno_final[j]
    Rp[sal_day[j], cj] <- sal$retorno_final[j]; Rd[sal_day[j], cj] <- 0
  }
}
rp_tot_all  <- as.vector(Rt %*% cart$peso)   # retorno total diario de la cartera (USD)
rp_prec_all <- as.vector(Rp %*% cart$peso)   # retorno de precio (cuota sin dividendos)
rp_div_all  <- as.vector(Rd %*% cart$peso)   # aporte de dividendos
rm(r_tot, r_precio, r_div, base_prev, P, k, D, X, key, pe); invisible(gc())
msg("Panel listo: ", nd, " días del fondo, ", n_emisores, " emisores")

# =============================================================================
# 3. PIEZA D4: riesgo y backtest del VaR
# =============================================================================
p4 <- leer_param("parametros_riesgo.csv")
alfa <- p4$num("alfa"); v <- as.integer(p4$num("ventana")); inicio_d <- a_dias(p4$get("inicio"))
lam <- p4$num("lambda"); ga <- p4$num("garch_alfa"); gb <- p4$num("garch_beta")

m_ <- fondo >= inicio_d
fechas <- fondo[m_]; rp <- rp_tot_all[m_]; rmk <- rm_all[m_]
n <- length(rp); L <- -rp
if (n <= 2 * v) stop("Muestra D4 demasiado corta (", n, " días) para la ventana ", v, call. = FALSE)
z <- qnorm(alfa); phi <- dnorm(z)

VAR_HIST <- quantile(L, alfa, names = FALSE)
ES_HIST <- mean(L[L >= VAR_HIST])
VAR_NORMAL <- -mean(rp) + sd(rp) * z
ES_NORMAL <- -mean(rp) + sd(rp) * phi / (1 - alfa)

s2 <- rep(NA_real_, n + 1); s2[v + 1] <- var(rp[1:v])            # RiskMetrics
for (t in (v + 2):(n + 1)) s2[t] <- lam * s2[t - 1] + (1 - lam) * rp[t - 1]^2
g2 <- rep(NA_real_, n + 1); g2[v + 1] <- s2[v + 1]                # GARCH con parámetros dados
omega <- (1 - ga - gb) * s2[v + 1]
for (t in (v + 2):(n + 1)) g2[t] <- omega + ga * rp[t - 1]^2 + gb * g2[t - 1]
e <- rep(NA_real_, n); e[(v + 1):n] <- L[(v + 1):n] / sqrt(s2[(v + 1):n])

ts <- (v + 1):n; Tn <- length(ts)
var_h <- es_h <- var_n <- numeric(Tn); var_fhs <- rep(NA_real_, Tn)
for (j in seq_len(Tn)) {
  t <- ts[j]; w <- L[(t - v):(t - 1)]
  q <- quantile(w, alfa, names = FALSE)
  var_h[j] <- q; es_h[j] <- mean(w[w >= q]); var_n[j] <- mean(w) + sd(w) * z
  if (t >= 2 * v + 1) var_fhs[j] <- sqrt(s2[t]) * quantile(e[(t - v):(t - 1)], alfa, names = FALSE)
}
var_rm <- z * sqrt(s2[ts]); var_g <- z * sqrt(g2[ts])
Lb <- L[ts]
inc_h <- as.integer(Lb > var_h); inc_n <- as.integer(Lb > var_n)
inc_rm <- as.integer(Lb > var_rm); inc_g <- as.integer(Lb > var_g)
ok_f <- !is.na(var_fhs); inc_f <- as.integer(Lb[ok_f] > var_fhs[ok_f])

ph <- pruebas(inc_h, alfa); pr <- pruebas(inc_rm, alfa); pg <- pruebas(inc_g, alfa)
riesgo <- list(VAR_HIST = VAR_HIST, ES_HIST = ES_HIST, VAR_NORMAL = VAR_NORMAL, ES_NORMAL = ES_NORMAL,
  VAR_RM_SIGUIENTE = z * sqrt(s2[n + 1]), VAR_GARCH_SIGUIENTE = z * sqrt(g2[n + 1]),
  VAR_FHS_SIGUIENTE = sqrt(s2[n + 1]) * quantile(e[(n - v + 1):n], alfa, names = FALSE),
  N_DIAS = n, RET_ACUM = prod(1 + rp) - 1, BT_N_OBS = Tn,
  BT_INCUMPL_HIST = sum(inc_h), BT_INCUMPL_NORMAL = sum(inc_n), BT_INCUMPL_RM = sum(inc_rm),
  BT_INCUMPL_GARCH = sum(inc_g),
  KUPIEC_LR = ph[1], KUPIEC_PVALOR = ph[2], CHRIST_LR_IND = ph[3], CHRIST_PVALOR_IND = ph[4],
  CHRIST_LR_CC = ph[5], CHRIST_PVALOR_CC = ph[6],
  KUPIEC_PVALOR_RM = pr[2], CHRIST_PVALOR_CC_RM = pr[6],
  KUPIEC_PVALOR_GARCH = pg[2], CHRIST_PVALOR_CC_GARCH = pg[6],
  BT_N_OBS_FHS = sum(ok_f), BT_INCUMPL_FHS = sum(inc_f),
  KUPIEC_PVALOR_FHS = pchisq(kupiec(inc_f, alfa), 1, lower.tail = FALSE),
  ES_BT_Z2 = sum(Lb * inc_h / es_h) / (Tn * (1 - alfa)) - 1,
  RET_ACUM_MERCADO = prod(1 + rmk) - 1, BETA_MERCADO = cov(rp, rmk) / var(rmk),
  VAR_HIST_ACTIVO = quantile(rmk - rp, alfa, names = FALSE))
calidad <- list(FILAS_SCL = FILAS_SCL, FILAS_NYC = FILAS_NYC, DIAS_FONDO = nd,
  PARES_DUPLICADOS = PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER = EMISORES_CON_CAMBIO_TICKER,
  DIAS_FONDO_SIN_TC = DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA = FILAS_POST_SALIDA,
  SPLITS_CARTERA = SPLITS_CARTERA, DIVIDENDOS_CARTERA = DIVIDENDOS_CARTERA)
escribir_metricas(riesgo, salida("riesgo_D4.csv"))
escribir_metricas(calidad, salida("calidad_datos_D4.csv"), "indicador")
inc_fhs_full <- rep(NA_integer_, Tn); inc_fhs_full[ok_f] <- inc_f
write.csv(data.frame(fecha = format(as.Date(fechas[ts], origin = "1970-01-01")), perdida = Lb,
                     var_hist = var_h, es_hist = es_h, var_normal = var_n, var_rm = var_rm,
                     var_garch = var_g, var_fhs = var_fhs, incumpl_hist = inc_h, incumpl_normal = inc_n,
                     incumpl_rm = inc_rm, incumpl_garch = inc_g, incumpl_fhs = inc_fhs_full),
          salida("backtest_D4.csv"), row.names = FALSE, na = "")
msg("D4 listo")

# =============================================================================
# 4. PIEZA D5: curva NSS, opciones sobre la cartera y riesgo de tasas de los bonos
# =============================================================================
p5 <- leer_param("parametros_D5.csv")
val_d  <- a_dias(p5$get("fecha_valoracion")); inicio5 <- a_dias(p5$get("inicio"))
v5 <- as.integer(p5$num("ventana")); lam5 <- p5$num("lambda")
ga5 <- p5$num("garch_alfa"); gb5 <- p5$num("garch_beta")
S0 <- p5$num("S0"); k_put <- p5$num("k_put"); Tm <- p5$num("T")   # nombres sin distinguir mayúsculas
H <- as.integer(p5$num("horizonte_dias")); NB <- as.integer(p5$num("N_binomial"))
n_mc <- as.integer(p5$num("n_mc")); semilla <- as.integer(p5$num("semilla_mc")); shock_pb <- p5$num("shock_pb")
K <- k_put * S0

# --- A. la curva ------------------------------------------------------------
sin_acentos <- function(x) {
  x <- trimws(x); mal <- !validUTF8(x)
  if (any(mal)) x[mal] <- iconv(x[mal], "latin1", "UTF-8")
  Encoding(x) <- "UTF-8"; x <- tolower(x)
  for (p in list(c("á", "a"), c("é", "e"), c("í", "i"), c("ó", "o"),
                 c("ú", "u"), c("ñ", "n"), c("ü", "u")))
    x <- gsub(p[1], p[2], x, fixed = TRUE)
  x <- gsub("[^a-z0-9_ -]", "", x)
  gsub("[ -]+", "_", x)
}
f_tas <- ruta("tasas_mercado.csv")
raw_t <- readBin(f_tas, "raw", n = file.info(f_tas)$size)
if (length(raw_t) >= 3 && all(raw_t[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) raw_t <- raw_t[-(1:3)]
lin <- strsplit(rawToChar(raw_t), "\r?\n")[[1]]
if (any(!validUTF8(lin))) lin <- iconv(lin, "latin1", "UTF-8") else Encoding(lin) <- "UTF-8"
lin <- lin[!grepl("^\\s*#", lin, useBytes = TRUE) & nzchar(trimws(lin))]   # notas del proveedor
sepT <- detectar_sep(lin[1], es_linea = TRUE)
tas <- read.csv(text = lin, sep = sepT, colClasses = "character", strip.white = TRUE, quote = "\"")
names(tas) <- tolower(names(tas))
FILAS_TASAS <- nrow(tas)
tas$plazo_n <- a_num(tas$plazo, sepT); tas$tasa_n <- a_num(tas$tasa, sepT)
tas$ver <- as.numeric(tas$version); tas$ins <- toupper(trimws(tas$instrumento))
o <- order(tas$ins, tas$ver, seq_len(nrow(tas)))                  # versión más alta por instrumento
last <- c(tas$ins[o][-1] != tas$ins[o][-length(o)], TRUE)
keep <- logical(nrow(tas)); keep[o[last]] <- TRUE
FILAS_VERSION_ANTIGUA <- sum(!keep)
tas <- tas[keep, , drop = FALSE]
valido <- tolower(trimws(tas$estado)) == "ok"                    # solo estado ok
FILAS_STALE <- sum(!valido)
tas <- tas[valido, , drop = FALSE]
TASAS_USADAS <- nrow(tas)
if (TASAS_USADAS < 4) stop("Muy pocas cotizaciones válidas para ajustar NSS", call. = FALSE)
un <- sin_acentos(tas$unidad)
es_dia <- grepl("^(d|dia|dias|day|days)$", un)
es_mes <- grepl("^(m|mes|meses|month|months)$", un)
m_anos <- ifelse(es_dia, tas$plazo_n / 365, ifelse(es_mes, tas$plazo_n / 12, tas$plazo_n))
en_pct <- tas$tasa_n >= 1                                          # 4.5 = 4,5 %
i_frac <- ifelse(en_pct, tas$tasa_n / 100, tas$tasa_n)
cv <- sin_acentos(tas$convencion)                                  # lo que dice cada fila, no la nota
es_cont <- grepl("^continu", cv); es_efec <- grepl("^efectiv", cv); es_nom <- grepl("^nominal", cv)
frec_nom <- ifelse(grepl("semestral", cv), 2, ifelse(grepl("trimestral", cv), 4,
            ifelse(grepl("mensual", cv), 12, ifelse(grepl("cuatrimestral", cv), 3, 1))))
if (any(!(es_cont | es_efec | es_nom)))
  stop("Convención de tasa no reconocida: ", cv[!(es_cont | es_efec | es_nom)][1], call. = FALSE)
z_obs <- ifelse(es_cont, i_frac, ifelse(es_efec, log1p(i_frac), frec_nom * log1p(i_frac / frec_nom)))
ord <- order(m_anos); m_obs <- m_anos[ord]; z_obs <- z_obs[ord]

f1 <- function(m, tau) { x <- pmax(m, 1e-12) / tau; (1 - exp(-x)) / x }
base_nss <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
best_ssr <- Inf; best <- NULL
for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {   # tau1 y luego tau2 crecientes
  Xb <- base_nss(m_obs, t1, t2)
  b <- lm.fit(Xb, z_obs)$coefficients; b[is.na(b)] <- 0
  ssr <- sum((z_obs - as.vector(Xb %*% b))^2)
  if (is.null(best) || ssr < best_ssr * (1 - 1e-12) - 1e-30) { best_ssr <- ssr; best <- list(b = b, t1 = t1, t2 = t2) }
}
bet <- unname(best$b); tau1 <- best$t1; tau2 <- best$t2
z_curva <- function(m, shift = 0) as.vector(base_nss(pmax(m, 1e-12), tau1, tau2) %*% bet) + shift
R_T <- z_curva(Tm)

# --- B. el subyacente: retornos de precio de la cartera hasta la valoración ---
m5 <- fondo >= inicio5 & fondo <= val_d
rp5 <- rp_prec_all[m5]; dp5 <- rp_div_all[m5]; n5 <- length(rp5)
if (n5 <= v5 + 1) stop("Muestra D5 demasiado corta (", n5, " días)", call. = FALSE)
Q_DIV <- log(1 + sum(tail(dp5, 252)))
SIG_HIST <- sd(tail(rp5, v5)) * sqrt(252)
s2_5 <- rep(NA_real_, n5 + 1); s2_5[v5 + 1] <- var(rp5[1:v5])
for (t in (v5 + 2):(n5 + 1)) s2_5[t] <- lam5 * s2_5[t - 1] + (1 - lam5) * rp5[t - 1]^2
SIG_EWMA <- sqrt(252 * s2_5[n5 + 1])
g2_5 <- rep(NA_real_, n5 + 1); g2_5[v5 + 1] <- s2_5[v5 + 1]
om5 <- (1 - ga5 - gb5) * s2_5[v5 + 1]
for (t in (v5 + 2):(n5 + 1)) g2_5[t] <- om5 + ga5 * rp5[t - 1]^2 + gb5 * g2_5[t - 1]
var_hz <- numeric(H); var_hz[1] <- g2_5[n5 + 1]                    # el día siguiente es el primero
if (H > 1) for (h in 2:H) var_hz[h] <- om5 + (ga5 + gb5) * var_hz[h - 1]
SIG_GARCH_T <- sqrt(mean(var_hz) * 252)

# --- C. las opciones ----------------------------------------------------------
bs <- function(S, Kk, r, q, sg, T) {
  d1 <- (log(S / Kk) + (r - q + sg^2 / 2) * T) / (sg * sqrt(T)); d2 <- d1 - sg * sqrt(T)
  list(put = Kk * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - Kk * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2)
}
crr_put <- function(S, Kk, r, q, sg, T, N) {
  dt <- T / N; u <- exp(sg * sqrt(dt)); d <- 1 / u
  p <- (exp((r - q) * dt) - d) / (u - d); disc <- exp(-r * dt)
  V <- pmax(Kk - S * u^(0:N) * d^(N - (0:N)), 0)
  for (i in N:1) V <- disc * (p * V[2:(i + 1)] + (1 - p) * V[1:i])
  V
}
mc_put <- function(S, Kk, r, q, sg, T, n_mc, semilla) {
  set.seed(semilla)
  m <- floor(n_mc / 2); Z <- rnorm(m)
  dr <- (r - q - sg^2 / 2) * T; vol <- sg * sqrt(T)
  par_ <- (pmax(Kk - S * exp(dr + vol * Z), 0) + pmax(Kk - S * exp(dr - vol * Z), 0)) / 2
  c(precio = exp(-r * T) * mean(par_), se = exp(-r * T) * sd(par_) / sqrt(m))
}
b0 <- bs(S0, K, R_T, Q_DIV, SIG_GARCH_T, Tm)
BS_PUT <- b0$put; BS_CALL <- b0$call
mc <- mc_put(S0, K, R_T, Q_DIV, SIG_GARCH_T, Tm, n_mc, semilla)
fc <- function(Kc) bs(S0, Kc, R_T, Q_DIV, SIG_GARCH_T, Tm)$call - BS_PUT
COLLAR_K <- tryCatch({
  lo <- S0 * (1 + 1e-9); hi <- S0 * 2
  while (fc(hi) > 0 && hi < S0 * 1e4) hi <- hi * 2
  if (fc(lo) < 0 || fc(hi) > 0) NA_real_ else uniroot(fc, c(lo, hi), tol = 1e-12)$root
}, error = function(e) NA_real_)

# --- D. los bonos ---------------------------------------------------------------
bon <- leer_chr(ruta("bonos_fondo.csv")); sepB <- bon$sep; bon <- bon$df
bon$nom <- a_num(bon$nominal_usd_mm, sepB); bon$cup <- a_num(bon$cupon_anual_pct, sepB)
bon$frec <- a_num(bon$frecuencia, sepB); bon$ven <- a_dias(bon$vencimiento)
vig <- bon$ven > val_d                                             # solo los vigentes
BONOS_VENCIDOS <- sum(!vig); N_BONOS <- sum(vig)
bon <- bon[vig, , drop = FALSE]
edate_atras <- function(fecha, meses) {       # meses calendario hacia atrás; día ajustado a fin de mes
  y <- as.integer(format(fecha, "%Y")); m <- as.integer(format(fecha, "%m")); d <- as.integer(format(fecha, "%d"))
  tm <- y * 12 + (m - 1) - meses; y2 <- tm %/% 12; m2 <- tm %% 12 + 1
  sig <- as.Date(sprintf("%04d-%02d-01", y2 + (m2 == 12), ifelse(m2 == 12, 1, m2 + 1)))
  dim <- as.integer(format(sig - 1, "%d"))
  as.Date(sprintf("%04d-%02d-%02d", y2, m2, pmin(d, dim)))
}
flujos <- vector("list", nrow(bon))
for (i in seq_len(nrow(bon))) {
  ven <- as.Date(bon$ven[i], origin = "1970-01-01")
  if (bon$frec[i] > 0) {
    paso <- 12 / bon$frec[i]; kk <- 0; fechas_c <- as.Date(character(0))
    repeat {
      fc_ <- edate_atras(ven, round(kk * paso))
      if (as.integer(fc_) <= val_d) break
      fechas_c <- c(fechas_c, fc_); kk <- kk + 1
    }
    cf <- rep(bon$nom[i] * bon$cup[i] / 100 / bon$frec[i], length(fechas_c))
  } else { fechas_c <- ven; cf <- 0 }
  if (!(as.integer(ven) %in% as.integer(fechas_c))) { fechas_c <- c(fechas_c, ven); cf <- c(cf, 0) }
  en_ven <- as.integer(fechas_c) == as.integer(ven)
  cf[en_ven] <- cf[en_ven] + bon$nom[i]
  flujos[[i]] <- data.frame(t = (as.integer(fechas_c) - val_d) / 365, cf = cf)
}
fl <- do.call(rbind, flujos)
valor <- function(shift = 0) if (is.null(fl)) 0 else sum(fl$cf * exp(-z_curva(fl$t, shift) * fl$t))
hh <- 1e-4
V0 <- valor(0); Vm <- valor(-hh); Vp <- valor(hh)
DUR <- (Vm - Vp) / (2 * V0 * hh)
CONV <- (Vp + Vm - 2 * V0) / (V0 * hh^2)
dy <- shock_pb * 1e-4

res5 <- list(NSS_B0 = bet[1], NSS_B1 = bet[2], NSS_B2 = bet[3], NSS_B3 = bet[4], NSS_TAU1 = tau1, NSS_TAU2 = tau2,
  NSS_RMSE_PB = sqrt(best_ssr / length(z_obs)) * 1e4, R_T = R_T, N_DIAS_HIST = n5, Q_DIVIDENDOS = Q_DIV,
  SIGMA_HIST = SIG_HIST, SIGMA_EWMA = SIG_EWMA, SIGMA_GARCH_T = SIG_GARCH_T,
  BS_PUT = BS_PUT, BS_CALL = BS_CALL, PARIDAD = BS_CALL - BS_PUT - (S0 * exp(-Q_DIV * Tm) - K * exp(-R_T * Tm)),
  BIN_PUT = crr_put(S0, K, R_T, Q_DIV, SIG_GARCH_T, Tm, NB), MC_PUT = mc[["precio"]], MC_SE = mc[["se"]],
  PUT_DELTA = -exp(-Q_DIV * Tm) * pnorm(-b0$d1),
  PUT_GAMMA = exp(-Q_DIV * Tm) * dnorm(b0$d1) / (S0 * SIG_GARCH_T * sqrt(Tm)),
  PUT_VEGA = S0 * exp(-Q_DIV * Tm) * dnorm(b0$d1) * sqrt(Tm) / 100,
  PROB_EJERCICIO = pnorm(-b0$d2),
  BS_PUT_SIGMA_HIST = bs(S0, K, R_T, Q_DIV, SIG_HIST, Tm)$put,
  BS_PUT_SIGMA_EWMA = bs(S0, K, R_T, Q_DIV, SIG_EWMA, Tm)$put,
  PERDIDA_MAX_CUBIERTA = (S0 - K + BS_PUT * exp(R_T * Tm)) / S0, COLLAR_K_CALL = COLLAR_K,
  N_BONOS_VIGENTES = N_BONOS, VALOR_BONOS = V0, DURACION_MOD = DUR, CONVEXIDAD = CONV, DV01 = (Vm - Vp) / 2,
  CAMBIO_SHOCK_REAL = valor(dy) / V0 - 1, CAMBIO_SHOCK_DURACION = -DUR * dy,
  CAMBIO_SHOCK_DUR_CONV = -DUR * dy + 0.5 * CONV * dy^2)
cal5 <- list(FILAS_TASAS = FILAS_TASAS, FILAS_VERSION_ANTIGUA = FILAS_VERSION_ANTIGUA, FILAS_STALE = FILAS_STALE,
  TASAS_USADAS = TASAS_USADAS, TASAS_EN_PORCENTAJE = sum(en_pct), PLAZOS_EN_DIAS = sum(es_dia),
  PLAZOS_EN_MESES = sum(es_mes), TASAS_CONTINUAS = sum(es_cont), TASAS_EFECTIVAS = sum(es_efec),
  TASAS_NOMINAL_SEMESTRAL = sum(grepl("semestral", cv) & es_nom), BONOS_VENCIDOS = BONOS_VENCIDOS)
escribir_metricas(res5, salida("resultados_D5.csv"))
escribir_metricas(cal5, salida("calidad_tasas_D5.csv"), "indicador")
msg("D5 listo")

# =============================================================================
# 5. PIEZA D6: ¿habilidad o suerte? (Newey-West) y ¿qué volatilidad pronostica mejor?
# =============================================================================
p6 <- leer_param("parametros_D6.csv")
inicio6 <- a_dias(p6$get("inicio")); fin_d <- a_dias(p6$get("fin_estimacion"))
alfa6 <- p6$num("alfa"); vent <- as.integer(p6$num("ventana")); lam6 <- p6$num("lambda")
ga4 <- p6$num("garch_alfa_d4"); gb4 <- p6$num("garch_beta_d4")

fechas6 <- fondo[fondo >= inicio6]
r  <- rp_tot_all[fondo >= inicio6]          # retorno total de la cartera (no el exceso)
rm6 <- rm_all[fondo >= inicio6]
dm <- fechas6 <= fin_d                      # dentro de muestra
n <- sum(dm); N_tot <- length(fechas6); n_oos <- N_tot - n

# --- tasa libre de riesgo (tbill_3m.csv, como la entrega el proveedor) ---
lineas <- readLines(ruta("tbill_3m.csv"), warn = FALSE, encoding = "UTF-8")
FILAS_TBILL <- length(lineas) - 1
lineas <- sub("^﻿", "", lineas)[-1]
lineas <- lineas[nzchar(trimws(lineas))]
sep_tb <- if (any(grepl(";", lineas, fixed = TRUE))) ";" else ","
partes <- strsplit(lineas, sep_tb, fixed = TRUE)
tb_f <- trimws(gsub("\"", "", vapply(partes, function(p) if (length(p) >= 1) p[1] else NA_character_, "")))
tb_v <- trimws(gsub("\"", "", vapply(partes, function(p) if (length(p) >= 2) p[2] else NA_character_, "")))
if (sep_tb == ";") tb_v <- chartr(",", ".", tb_v)
tb_x <- suppressWarnings(as.numeric(tb_v))                 # "." , "" , "NA" -> sin dato
tb_x[!is.finite(tb_x)] <- NA_real_
TBILL_FALTANTES <- sum(is.na(tb_x)) + (FILAS_TBILL - length(lineas))
tb_d <- rep(NA_integer_, length(tb_f))
iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}", tb_f)
if (any(iso)) tb_d[iso] <- as.integer(as.Date(substr(tb_f[iso], 1, 10), format = "%Y-%m-%d"))
sl <- grepl("^[0-9]{1,2}[/.-][0-9]{1,2}[/.-][0-9]{4}", tb_f)
if (any(sl)) {                                             # mm/dd/aaaa (FRED) salvo evidencia de dd/mm
  pp <- strsplit(sub("^([0-9]{1,2})[/.-]([0-9]{1,2})[/.-]([0-9]{4}).*$", "\\1 \\2 \\3", tb_f[sl]), " ")
  p1 <- as.integer(vapply(pp, `[`, "", 1)); p2 <- as.integer(vapply(pp, `[`, "", 2)); p3 <- as.integer(vapply(pp, `[`, "", 3))
  mdy <- !any(p1 > 12)
  mes <- if (mdy) p1 else p2; dia <- if (mdy) p2 else p1
  tb_d[sl] <- as.integer(as.Date(sprintf("%04d-%02d-%02d", p3, mes, dia), format = "%Y-%m-%d"))
}
okf <- !is.na(tb_d); tb_d <- tb_d[okf]; tb_x <- tb_x[okf]
o <- order(tb_d); tb_d <- tb_d[o]; tb_x <- tb_x[o]
if (anyDuplicated(tb_d)) {                                 # fecha repetida: la última fila con dato
  ord <- order(tb_d, !is.na(tb_x), seq_along(tb_d))
  tb_d <- tb_d[ord]; tb_x <- tb_x[ord]
  keep <- c(tb_d[-1] != tb_d[-length(tb_d)], TRUE)
  tb_d <- tb_d[keep]; tb_x <- tb_x[keep]
}
vd <- tb_d[!is.na(tb_x)]; vx <- tb_x[!is.na(tb_x)]          # solo cotizaciones válidas
DIAS_FONDO_SIN_TBILL <- sum(!(fechas6 %in% vd))
pos <- findInterval(fechas6, vd); pos[pos == 0] <- 1       # última válida en o antes de la fecha
dtb3 <- vx[pos]
rf <- dtb3 / 100 / 252
e6 <- r - rf; em <- rm6 - rf

# --- habilidad o suerte (dentro de muestra) ---
ei <- e6[dm]; emi <- em[dm]
L_nw <- floor(4 * (n / 100)^(2 / 9))
w_b <- function(j) 1 - j / (L_nw + 1)
ebar <- mean(ei)
T_CLAS <- ebar / (sd(ei) / sqrt(n))
dev <- ei - ebar
V <- sum(dev * dev) / n
for (j in seq_len(L_nw)) V <- V + 2 * w_b(j) * sum(dev[(j + 1):n] * dev[1:(n - j)]) / n
T_NW <- ebar / sqrt(V / n)
Xr <- cbind(1, emi)
XtXi <- solve(crossprod(Xr))
bhat <- as.vector(XtXi %*% crossprod(Xr, ei))
u <- as.vector(ei - Xr %*% bhat)
se_cl <- sqrt(diag(sum(u^2) / (n - 2) * XtXi))
S <- crossprod(Xr * u)
for (j in seq_len(L_nw)) {
  G <- crossprod(Xr[(j + 1):n, , drop = FALSE] * u[(j + 1):n], Xr[1:(n - j), , drop = FALSE] * u[1:(n - j)])
  S <- S + w_b(j) * (G + t(G))
}
se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))

# --- GARCH(1,1) estimado por grilla (sobre r, media cero) ---
ri <- r[dm]; s0 <- var(ri); r2 <- ri^2
ll_garch <- function(a, b) {                               # vectorizado sobre los pares (a, b)
  om <- (1 - a - b) * s0
  s2 <- rep(s0, length(a)); ll <- log(s2) + r2[1] / s2
  for (t in 2:n) { s2 <- om + a * r2[t - 1] + b * s2; ll <- ll + log(s2) + r2[t] / s2 }
  -0.5 * (n * log(2 * pi) + ll)
}
ga100 <- rep(1:30, each = 49); gb100 <- rep(50:98, times = 30)   # alfa y luego beta crecientes
okg <- (ga100 + gb100) < 99.5                                    # sin alfa + beta >= 0,995
ga_v <- ga100[okg] / 100; gb_v <- gb100[okg] / 100
LL <- ll_garch(ga_v, gb_v)
best <- which.max(LL)
G_ALFA <- ga_v[best]; G_BETA <- gb_v[best]
s2r <- rep(s0, n); for (t in 2:n) s2r[t] <- lam6 * s2r[t - 1] + (1 - lam6) * r2[t - 1]

# --- validación fuera de muestra (pronóstico de t solo con información hasta t-1) ---
om <- (1 - G_ALFA - G_BETA) * s0
hg <- rep(s0, N_tot + 1); hr <- rep(s0, N_tot + 1)
for (t in 2:(N_tot + 1)) {
  hg[t] <- om + G_ALFA * r[t - 1]^2 + G_BETA * hg[t - 1]
  hr[t] <- lam6 * hr[t - 1] + (1 - lam6) * r[t - 1]^2
}
if (n_oos > 0) {
  tt <- (n + 1):N_tot
  hh_ <- vapply(tt, function(t) var(r[max(1, t - vent):(t - 1)]), 0)
  rt <- r[tt]
  ql <- function(h) mean(log(h) + rt^2 / h)
  Q_H <- ql(hh_); Q_R <- ql(hr[tt]); Q_G <- ql(hg[tt])
  inc <- as.integer(-rt > qnorm(alfa6) * sqrt(hg[tt]))
  K_P <- pchisq(kupiec(inc, alfa6), 1, lower.tail = FALSE); N_INC <- sum(inc)
} else { Q_H <- Q_R <- Q_G <- K_P <- NA_real_; N_INC <- 0 }

res6 <- list(N_IS = n, MEDIA_EXCESO = ebar, T_CLASICO = T_CLAS, NW_LAGS = L_nw, T_NW = T_NW,
  ALFA_ANUAL = 252 * bhat[1], BETA = bhat[2], T_ALFA_CLASICO = bhat[1] / se_cl[1],
  T_ALFA_NW = bhat[1] / se_nw[1], T_BETA_NW = bhat[2] / se_nw[2],
  GARCH_ALFA = G_ALFA, GARCH_BETA = G_BETA, GARCH_PERSISTENCIA = G_ALFA + G_BETA,
  GARCH_VIDA_MEDIA = log(0.5) / log(G_ALFA + G_BETA), GARCH_LOGVER = LL[best],
  LOGVER_D4 = ll_garch(ga4, gb4), LOGVER_RM = -0.5 * sum(log(2 * pi) + log(s2r) + r2 / s2r),
  N_OOS = n_oos, QLIKE_HIST = Q_H, QLIKE_EWMA = Q_R, QLIKE_GARCH = Q_G,
  MEJOR_MODELO = which.min(c(Q_H, Q_R, Q_G)),
  INCUMPL_GARCH_OOS = N_INC, KUPIEC_PVALOR_GARCH_OOS = K_P, VOL_GARCH_SIGUIENTE = sqrt(252 * hg[N_tot + 1]))
cal6 <- list(FILAS_TBILL = FILAS_TBILL, TBILL_FALTANTES = TBILL_FALTANTES,
  DIAS_FONDO_SIN_TBILL = DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT = mean(dtb3[dm]))
escribir_metricas(res6, salida("resultados_D6.csv"))
escribir_metricas(cal6, salida("calidad_D6.csv"), "indicador")
msg("D6 listo")

# =============================================================================
# 6. RESULTADOS DEL EXAMEN: las 30 métricas, en el orden de metricas_E3.csv
# =============================================================================
todo <- c(riesgo, res5, res6)
orden <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
  "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO",
  "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL", "VALOR_BONOS",
  "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
  "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST",
  "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
escribir_metricas(todo[orden], salida("resultados_E3.csv"))
msg("Listo: ", salida("resultados_E3.csv"))
