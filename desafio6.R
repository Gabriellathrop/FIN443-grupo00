# =============================================================================
# Programación en Finanzas (FIN443) - UAI 2026
# Desafío 6 - Pieza 5 de la maqueta: ¿habilidad o suerte? ¿Qué modelo de riesgo pronostica mejor?
# Nombre: Gabriel Lathrop   RUT: 21572201-5
# -----------------------------------------------------------------------------
# Uso: Rscript desafio6.R   (en la carpeta con las 6 bases del D4, SU cartera.csv, tbill_3m.csv y parametros_D6.csv)
#      En RStudio: abrir y hacer Source (se ubica solo en la carpeta del archivo).
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
# Solo R base (sin paquetes). No usa rutas propias: lee y escribe en la carpeta actual.
# =============================================================================

# Solo en RStudio / Source: ubicarse en la carpeta de este archivo (con Rscript no hace nada)
if (interactive()) {
  ruta <- tryCatch(tail(c("", unlist(lapply(sys.frames(), function(f) f$ofile))), 1), error = function(e) "")
  if (!nzchar(ruta) && requireNamespace("rstudioapi", quietly = TRUE))
    ruta <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
  if (nzchar(ruta)) try(setwd(dirname(ruta)), silent = TRUE)
}

# =============================================================================
# 0. HERRAMIENTAS (las mismas del D4): separador, decimales y fechas de cada archivo
# =============================================================================
limpiar_txt <- function(x) toupper(trimws(gsub("\"", "", x)))
# Quita tildes byte a byte (UTF-8 o Latin-1), sin depender del idioma del computador
sin_tildes  <- function(x) {
  de <- c("\xc3\xa1", "\xc3\xa9", "\xc3\xad", "\xc3\xb3", "\xc3\xba", "\xc3\xb1", "\xc3\x81", "\xc3\x89", "\xc3\x8d",
          "\xc3\x93", "\xc3\x9a", "\xc3\x91", "\xe1", "\xe9", "\xed", "\xf3", "\xfa", "\xf1", "\xc1", "\xc9", "\xcd", "\xd3", "\xda", "\xd1")
  a  <- c("a", "e", "i", "o", "u", "n", "A", "E", "I", "O", "U", "N", "a", "e", "i", "o", "u", "n", "A", "E", "I", "O", "U", "N")
  x <- as.character(x)
  for (j in seq_along(de)) x <- gsub(de[j], a[j], x, fixed = TRUE, useBytes = TRUE)
  x
}
clave_txt   <- function(x) { x <- gsub("[^A-Za-z0-9]", "", sin_tildes(x), useBytes = TRUE); tolower(x) }

detectar_sep <- function(linea) {
  n <- sapply(c(";", ",", "\t"), function(s) lengths(regmatches(linea, gregexpr(s, linea, fixed = TRUE))))
  names(which.max(n))
}

# ¿Decimal con coma? Si algún valor tiene coma, sí (y los puntos son de miles).
# Si no hay comas: los puntos son de miles solo si TODOS tienen forma 1.234.567 y el archivo usa ";".
decimal_es_coma <- function(x, sep) {
  x <- trimws(gsub("\"", "", x[!is.na(x)]))
  if (any(grepl(",", x, fixed = TRUE))) return(TRUE)
  con_punto <- x[grepl(".", x, fixed = TRUE)]
  sep == ";" && length(con_punto) > 0 && all(grepl("^-?\\d{1,3}(\\.\\d{3})+$", con_punto))
}

a_numero <- function(x, coma) {
  x <- trimws(gsub("\"", "", x))
  x[x %in% c("", "NA", "NaN", "nan", "-", "#N/A", "null", "NULL")] <- NA
  if (coma) { x <- gsub(".", "", x, fixed = TRUE); x <- sub(",", ".", x, fixed = TRUE) }
  else x <- gsub(",", "", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

# Fecha -> número de días (como as.Date). Acepta aaaa-mm-dd, aaaa/mm/dd, dd/mm/aaaa, dd-mm-aaaa, dd.mm.aaaa.
a_dia <- function(x) {
  u <- unique(x)
  s <- sub("[ T].*$", "", trimws(gsub("\"", "", u)))
  s <- gsub("[/.]", "-", s)
  f <- rep(NA_real_, length(s))
  ymd <- grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", s)
  dmy <- grepl("^\\d{1,2}-\\d{1,2}-\\d{4}$", s)
  f[ymd] <- as.numeric(as.Date(s[ymd], format = "%Y-%m-%d"))
  f[dmy] <- as.numeric(as.Date(s[dmy], format = "%d-%m-%Y"))
  f[match(x, u)]
}
dia_a_texto <- function(d) format(as.Date(d, origin = "1970-01-01"))

# Archivo chico -> data.frame de texto. Se saltan líneas vacías y las de comentario (empiezan con #).
leer_chico <- function(archivo) {
  lin <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lin <- sub("^\xef\xbb\xbf", "", lin, useBytes = TRUE)
  lin <- lin[trimws(lin) != "" & !grepl("^\\s*#", lin)]
  sep <- detectar_sep(lin[1])
  df <- read.table(text = lin, sep = sep, header = TRUE, quote = "\"", colClasses = "character",
                   strip.white = TRUE, na.strings = character(0), fill = TRUE, comment.char = "", check.names = FALSE)
  names(df) <- tolower(trimws(gsub("\"", "", names(df))))
  attr(df, "sep") <- sep
  df
}
col_num <- function(df, col) a_numero(df[[col]], decimal_es_coma(df[[col]], attr(df, "sep")))
buscar_col <- function(df, opciones) {
  nm <- clave_txt(names(df)); i <- which(nm %in% clave_txt(opciones))[1]
  if (is.na(i)) stop("No encuentro la columna ", opciones[1]); names(df)[i]
}

# Archivo de precios (millones de filas): scan() con solo las 4 columnas que se usan.
leer_precios <- function(archivo) {
  enc <- sub("^\xef\xbb\xbf", "", readLines(archivo, n = 1, warn = FALSE), useBytes = TRUE)
  sep <- detectar_sep(enc)
  nm <- tolower(trimws(gsub("\"", "", strsplit(enc, sep, fixed = TRUE)[[1]])))
  buscar <- function(opc) { i <- which(nm %in% opc)[1]; if (is.na(i)) stop("En ", archivo, " no encuentro la columna ", opc[1]); i }
  i_f <- buscar(c("fecha", "date")); i_t <- buscar(c("ticker", "nemo", "symbol"))
  i_c <- buscar(c("cierre", "close", "precio", "price")); i_v <- buscar(c("version", "vers"))
  leer <- function(tipo_num, dec) {
    what <- rep(list(NULL), length(nm))
    what[[i_f]] <- ""; what[[i_t]] <- ""; what[[i_c]] <- tipo_num; what[[i_v]] <- tipo_num
    scan(archivo, what = what, sep = sep, dec = dec, skip = 1, quiet = TRUE, quote = "\"",
         fill = TRUE, blank.lines.skip = TRUE, strip.white = TRUE, na.strings = c("NA", ""), multi.line = FALSE)
  }
  dec <- if (sep == ";") "," else "."
  x <- tryCatch(leer(0, dec), error = function(e) NULL)
  if (is.null(x)) {
    x <- leer("", ".")
    coma <- decimal_es_coma(head(x[[i_c]], 200000), sep)
    x[[i_c]] <- a_numero(x[[i_c]], coma); x[[i_v]] <- a_numero(x[[i_v]], coma)
  }
  cierre <- x[[i_c]]; ver <- x[[i_v]]; fe <- x[[i_f]]; ti <- x[[i_t]]; rm(x)
  ut <- unique(ti); cod <- match(ti, ut); rm(ti)
  dia <- as.integer(a_dia(fe)); rm(fe)
  if (all(ver == round(ver), na.rm = TRUE)) ver <- as.integer(ver)
  list(dia = dia, cod = cod, dicc = ut, cierre = cierre, version = ver)
}

# 1. LECTOR DEL D4 (reglas 1 a 7): las seis bases y la cartera
# =============================================================================
leer_bases_D4 <- function() {
  ca <- leer_chico("cartera.csv")
  cart <- data.frame(id = limpiar_txt(ca$id), peso = col_num(ca, "peso"))
  m <- leer_chico("maestro_emisores.csv")
  maestro <- data.frame(id = limpiar_txt(m$id), ticker = limpiar_txt(m$ticker),
                        bolsa = limpiar_txt(m$bolsa), moneda = if (!is.null(m$moneda)) limpiar_txt(m$moneda) else NA,
                        desde = a_dia(m$desde), hasta = a_dia(m$hasta))
  maestro$hasta[is.na(maestro$hasta)] <- Inf
  maestro$desde[is.na(maestro$desde)] <- -Inf
  e <- leer_chico("eventos_corporativos.csv")
  eventos <- data.frame(ticker = limpiar_txt(e$ticker), dia = a_dia(e$fecha), tipo = limpiar_txt(e$tipo), valor = col_num(e, "valor"))
  s <- leer_chico("salidas_de_bolsa.csv")
  salidas <- data.frame(id = limpiar_txt(s$id), ultimo = a_dia(s$ultimo_dia), rfin = col_num(s, "retorno_final"))
  tcx <- leer_chico("tipo_cambio.csv")
  tc <- data.frame(dia = a_dia(tcx[[1]]), x = col_num(tcx, names(tcx)[2]))
  tc <- tc[!is.na(tc$dia) & is.finite(tc$x) & tc$x > 0, ]
  tc <- tc[order(tc$dia), ]; tc <- tc[!duplicated(tc$dia, fromLast = TRUE), ]
  scl <- leer_precios("precios_SCL.csv"); invisible(gc())
  nyc <- leer_precios("precios_NYC.csv"); invisible(gc())
  dicc <- unique(c(scl$dicc, nyc$dicc))
  prec <- list(dia = c(scl$dia, nyc$dia), cod = c(match(scl$dicc, dicc)[scl$cod], match(nyc$dicc, dicc)[nyc$cod]),
               dicc = dicc, p = c(scl$cierre, nyc$cierre), v = c(scl$version, nyc$version))
  rm(scl, nyc); invisible(gc())
  list(cart = cart, maestro = maestro, eventos = eventos, salidas = salidas, tc = tc, prec = prec, filas = c(SCL = NA, NYC = NA))
}


# =============================================================================
# 1b. RETORNO TOTAL DIARIO de la cartera en USD y del índice de mercado equiponderado (igual que el D4)
# =============================================================================
OP_BASE <- list(version = "max", ticker_por_fecha = TRUE, splits = TRUE, dividendos = TRUE,
                salidas = TRUE, tc = "relleno")

construir <- function(D, op = OP_BASE) {
  pr <- D$prec; mae <- D$maestro; par <- D$par
  # --- Diccionario de tickers (limpio) y días hábiles del fondo (regla 1: TODAS las fechas de ambos archivos)
  u_l <- limpiar_txt(pr$dicc); dicc <- unique(c(u_l, mae$ticker, D$eventos$ticker))
  tk <- match(u_l, dicc)[pr$cod]
  tk[is.na(pr$cod) | !nzchar(u_l)[pr$cod]] <- NA
  ok <- !is.na(pr$dia) & !is.na(tk)
  dias <- sort(unique(pr$dia[ok])); nd <- length(dias)

  # --- Regla 2: filas corregidas. Por par fecha-ticker vale la versión más alta (empate: la última del archivo)
  idx <- which(ok); rm(ok)
  clave <- tk[idx] * (nd + 1) + match(pr$dia[idx], dias)
  vv <- -as.numeric(pr$v[idx]); vv[is.na(vv)] <- Inf
  o <- if (op$version == "max") order(clave, vv, -idx, method = "radix") else order(clave, idx, method = "radix")
  rm(vv)
  dup <- duplicated(clave[o]); rm(clave)
  pares_dup <- sum(dup)
  rep_por_par <- tabulate(cumsum(!dup))                      # filas que trae cada par (para la bitácora)
  q <- idx[o][!dup]; rm(o, dup, idx); invisible(gc())
  tkq <- tk[q]; diaq <- pr$dia[q]; pq <- pr$p[q]; rm(q, tk); invisible(gc())

  # --- Regla 3: ticker -> id según vigencia (desde <= fecha <= hasta)
  ids <- unique(mae$id); nid <- length(ids)
  mae$tk <- match(mae$ticker, dicc); mae$ii <- match(mae$id, ids)
  mapear <- function(tkx, dia, M) {
    M <- M[!is.na(M$tk), ]
    BIG <- 4e6; ini <- M$tk * BIG + pmax(M$desde, -1e6); o2 <- order(ini); M <- M[o2, ]; ini <- ini[o2]
    pos <- findInterval(tkx * BIG + dia, ini)
    res <- rep(NA_integer_, length(tkx)); okp <- which(pos > 0 & !is.na(tkx))
    pp <- pos[okp]
    bien <- M$tk[pp] == tkx[okp] & dia[okp] <= M$hasta[pp]
    res[okp[bien]] <- M$ii[pp[bien]]
    res
  }
  actual <- mae$tk[is.infinite(mae$hasta) | mae$hasta >= max(dias)]
  M_map <- if (op$ticker_por_fecha) mae else mae[mae$tk %in% actual, ]     # (error a medir: solo el ticker actual)
  iiq <- mapear(tkq, diaq, M_map)
  sin_id <- sum(is.na(iiq))

  # --- Regla 4: salidas de bolsa. Filas posteriores a ultimo_dia no cuentan
  sal <- D$salidas; sal$ii <- match(sal$id, ids)
  ult <- rep(NA_real_, nid); ult[sal$ii[!is.na(sal$ii)]] <- sal$ultimo[!is.na(sal$ii)]
  post <- !is.na(iiq) & !is.na(ult[iiq]) & diaq > ult[iiq]
  filas_post <- sum(post)
  post_por_id <- tabulate(iiq[post], nid)
  if (!op$salidas) post[] <- FALSE

  # Precios inválidos (vacíos, 0 o negativos) se descartan
  malos <- !is.na(iiq) & !post & (!is.finite(pq) | pq <= 0); n_malos <- sum(malos)

  # --- Filas que quedan, ordenadas por emisor y fecha (los archivos vienen desordenados). Se copia una sola vez.
  keep <- which(!is.na(iiq) & !post & !malos); rm(post, malos)
  keep <- keep[order(iiq[keep], diaq[keep], method = "radix")]
  F <- list(ii = iiq[keep], dia = diaq[keep], p = pq[keep], nrep = rep_por_par[keep], ticker_viejo = !(tkq[keep] %in% actual))
  rm(keep, iiq, diaq, pq, tkq); invisible(gc())
  F$di <- match(F$dia, dias)
  n <- length(F$p)

  # --- Regla 5: tipo de cambio de cada día del fondo = último disponible anterior (o del mismo día)
  tc <- D$tc
  pos <- findInterval(dias, tc$dia)
  if (any(pos == 0)) warning("Hay días del fondo antes del primer tipo de cambio: se usa el primero disponible")
  Xd <- tc$x[pmax(pos, 1)]
  dias_sin_tc <- sum(!(dias %in% tc$dia))
  moneda <- mae$moneda[match(ids, mae$id)]
  bolsa <- mae$bolsa[match(ids, mae$id)]
  en_clp <- if (all(is.na(moneda))) bolsa == "SCL" else (!is.na(moneda) & moneda == "CLP")

  X <- rep(1, n)
  if (op$tc != "sin_convertir") X[en_clp[F$ii]] <- Xd[F$di[en_clp[F$ii]]]
  if (op$tc == "solo_dias_con_tc") X[en_clp[F$ii] & !(F$dia %in% tc$dia)] <- NA   # error: no rellenar

  # --- Eventos: se asignan al id vigente en su fecha y a la fila de ese emisor ese día.
  #     Si ese día el emisor no tiene fila (feriado de su bolsa) pasan a su siguiente fila.
  ev <- D$eventos
  ev$ii <- mapear(match(ev$ticker, dicc), ev$dia, mae)
  BIG <- 4e6; k2 <- F$ii * BIG + F$dia
  ev$pos <- NA_integer_
  e_ok <- !is.na(ev$ii) & !is.na(ev$dia) & is.finite(ev$valor)
  pp <- findInterval(ev$ii[e_ok] * BIG + ev$dia[e_ok] - 0.5, k2) + 1
  pp[pp > n] <- NA; pp[!is.na(pp) & F$ii[pmin(pp, n)] != ev$ii[e_ok]] <- NA
  ev$pos[e_ok] <- pp
  ev$movido <- !is.na(ev$pos) & F$dia[pmax(1, ifelse(is.na(ev$pos), 1, ev$pos))] != ev$dia
  k <- rep(1, n); Dv <- rep(0, n)
  es_split <- ev$tipo == "SPLIT" & !is.na(ev$pos); es_div <- grepl("^DIVIDEND", ev$tipo) & !is.na(ev$pos)
  if (op$splits) for (j in which(es_split)) k[ev$pos[j]] <- k[ev$pos[j]] * ev$valor[j]
  if (op$dividendos && any(es_div)) { a <- rowsum(ev$valor[es_div], ev$pos[es_div]); Dv[as.integer(rownames(a))] <- Dv[as.integer(rownames(a))] + a[, 1] }

  # --- Regla 6: retorno total en USD entre filas consecutivas del mismo emisor, asignado al día t
  #     r_t = [(P_t k_t + D_t) / X_t] / [P_t' / X_t'] - 1   (X = 1 en Nueva York)
  arriba <- F$p * k; arriba <- arriba + Dv; arriba <- arriba / X
  abajo <- F$p / X
  filas_k <- which(k != 1); rm(k, Dv, X, k2)
  r <- rep(NA_real_, n)
  i <- which(F$ii[-1] == F$ii[-n]) + 1L                      # filas con una fila anterior del mismo emisor
  r[i] <- arriba[i] / abajo[i - 1L] - 1
  rm(arriba, abajo, i); invisible(gc())
  conr <- !is.na(r)

  # --- Fecha de entrega del retorno final: primer día hábil del fondo después de ultimo_dia
  sal$dentrega <- findInterval(sal$ultimo, dias) + 1
  sal <- sal[!is.na(sal$ultimo) & sal$dentrega <= nd, ]

  # --- Regla 7: cartera con pesos fijos (los días sin fila del emisor, retorno 0)
  cart <- D$cart; cart$ii <- match(cart$id, ids)
  w <- rep(0, nid); w[cart$ii[!is.na(cart$ii)]] <- cart$peso[!is.na(cart$ii)]
  rp <- numeric(nd)
  sel <- conr & w[F$ii] != 0
  if (any(sel)) { a <- rowsum(w[F$ii[sel]] * r[sel], F$di[sel]); rp[as.integer(rownames(a))] <- a[, 1] }
  if (op$salidas) { sc <- sal[!is.na(sal$ii) & w[pmax(1, ifelse(is.na(sal$ii), 1, sal$ii))] != 0, ]
    for (j in seq_len(nrow(sc))) rp[sc$dentrega[j]] <- rp[sc$dentrega[j]] + w[sc$ii[j]] * sc$rfin[j] }

  # --- Regla 8: índice de mercado = promedio simple de todos los emisores con retorno ese día + salidas del día
  suma <- numeric(nd); cuenta <- numeric(nd)
  a <- rowsum(r[conr], F$di[conr]); suma[as.integer(rownames(a))] <- a[, 1]
  cuenta <- tabulate(F$di[conr], nd)
  if (op$salidas) for (j in seq_len(nrow(sal))) { suma[sal$dentrega[j]] <- suma[sal$dentrega[j]] + sal$rfin[j]; cuenta[sal$dentrega[j]] <- cuenta[sal$dentrega[j]] + 1 }
  rm_ <- ifelse(cuenta > 0, suma / pmax(cuenta, 1), 0)

  # --- Indicadores de calidad
  en_cart <- !is.na(ev$ii) & w[pmax(1, ifelse(is.na(ev$ii), 1, ev$ii))] != 0
  calidad <- c(FILAS_SCL = D$filas[["SCL"]], FILAS_NYC = D$filas[["NYC"]], DIAS_FONDO = nd,
               PARES_DUPLICADOS = pares_dup,
               EMISORES_CON_CAMBIO_TICKER = sum(tapply(mae$ticker, mae$id, function(x) length(unique(x))) > 1),
               DIAS_FONDO_SIN_TC = dias_sin_tc, FILAS_POST_SALIDA = filas_post,
               SPLITS_CARTERA = sum(en_cart & ev$tipo == "SPLIT"), DIVIDENDOS_CARTERA = sum(en_cart & grepl("^DIVIDEND", ev$tipo)))

  # --- Diagnóstico de SU cartera (para la bitácora del memo)
  fc <- w[F$ii] != 0
  diag <- list(
    filas_sin_id = sin_id, precios_invalidos = n_malos,
    eventos_sin_fila = sum(!is.na(ev$ii) & is.na(ev$pos)), eventos_movidos = sum(ev$movido),
    cart_pares_duplicados = sum(F$nrep[fc] - 1), cart_filas = sum(fc),
    cart_filas_ticker_viejo = sum(F$ticker_viejo[fc]),
    cart_filas_post_salida = sum(post_por_id[w != 0]),
    cart_dias_tc_relleno = sum(fc & en_clp[F$ii] & !(F$dia %in% tc$dia)),
    cart_ret_split = { j <- filas_k[fc[filas_k]]; if (length(j)) paste(ids[F$ii[j]], dia_a_texto(F$dia[j]), round(r[j], 4), collapse = " ; ") else "" },
    cart_sin_filas = cart$id[is.na(cart$ii) | !(cart$ii %in% F$ii)],
    cart_salidas = if (op$salidas) sal[!is.na(sal$ii) & sal$ii %in% which(w != 0), c("id", "ultimo", "rfin", "dentrega")] else NULL,
    max_ret_cart = { j <- which(conr & fc); if (length(j)) { m <- j[which.max(abs(r[j]))]; sprintf("%s %s %.4f", ids[F$ii[m]], dia_a_texto(F$dia[m]), r[m]) } else "" })
  list(dias = dias, rp = rp, rm = rm_, calidad = calidad, diag = diag)
}


# =============================================================================
# 2. TASA LIBRE DE RIESGO: tbill_3m.csv tal como lo publica el proveedor
#    Problemas que trae (y que pueden cambiar en los datos ocultos):
#    - fechas en formato de EE.UU. (mm/dd/aaaa), que se confunden con dd/mm/aaaa
#    - días sin dato marcados con "." (o vacío, NA, ND, #N/A...)
#    - la tasa viene en % anual (4.39 = 4,39 %), no en fracción
#    - no hay dato para todos los días del fondo (feriados de EE.UU., días que faltan)
# =============================================================================
# Fechas de la T-bill: decide el orden día/mes con evidencia del archivo completo
fechas_tbill <- function(x) {
  s <- trimws(gsub("\"", "", as.character(x)))
  s <- sub("[ T]\\d{1,2}:\\d{2}.*$", "", s)                                   # quita la hora si viene
  f <- rep(NA_real_, length(s))
  # aaaa-mm-dd, aaaa/mm/dd, aaaa.mm.dd
  i <- grepl("^\\d{4}[-/.]\\d{1,2}[-/.]\\d{1,2}$", s)
  f[i] <- as.numeric(as.Date(gsub("[/.]", "-", s[i]), format = "%Y-%m-%d"))
  # aaaammdd
  i <- grepl("^(19|20)\\d{6}$", s)
  f[i] <- as.numeric(as.Date(s[i], format = "%Y%m%d"))
  # número de serie de Excel (días desde 1899-12-30)
  i <- grepl("^\\d{5}(\\.0+)?$", s) & is.na(f)
  f[i] <- as.numeric(as.Date("1899-12-30")) + floor(as.numeric(s[i]))
  # a/b/aaaa (o con - o .): ¿mes/día o día/mes?
  i <- grepl("^\\d{1,2}[-/.]\\d{1,2}[-/.](\\d{4}|\\d{2})$", s)
  if (any(i)) {
    p <- do.call(rbind, strsplit(s[i], "[-/.]"))
    a <- as.integer(p[, 1]); b <- as.integer(p[, 2]); y <- as.integer(p[, 3]); y[y < 100] <- y[y < 100] + 2000
    como <- function(mes, dia) suppressWarnings(as.numeric(as.Date(sprintf("%04d-%02d-%02d", y, mes, dia), format = "%Y-%m-%d")))
    f_md <- como(a, b); f_dm <- como(b, a)                                     # mes/día (EE.UU.) o día/mes
    ev_md <- sum(b > 12); ev_dm <- sum(a > 12)
    usar_md <- if (ev_md != ev_dm) ev_md > ev_dm else {
      # Sin evidencia directa: la lectura con menos fines de semana y fechas más ordenadas
      pena <- function(f) { w <- as.POSIXlt(as.Date(f[!is.na(f)], origin = "1970-01-01"))$wday
        sum(w %in% c(0, 6)) + sum(diff(f[!is.na(f)]) < 0) + sum(is.na(f)) }
      pena(f_md) <= pena(f_dm)
    }
    f[i] <- if (usar_md) f_md else f_dm
  }
  # Texto con nombre de mes (Jan 3, 2011 / 3-Jan-2011): se intenta con formatos en inglés
  i <- is.na(f) & grepl("[A-Za-z]{3}", s)
  if (any(i)) {
    old <- Sys.getlocale("LC_TIME"); on.exit(Sys.setlocale("LC_TIME", old)); suppressWarnings(Sys.setlocale("LC_TIME", "C"))
    for (fmt in c("%b %d, %Y", "%b %d %Y", "%d-%b-%Y", "%d %b %Y", "%d-%b-%y", "%B %d, %Y")) {
      j <- i & is.na(f); if (!any(j)) break
      f[j] <- suppressWarnings(as.numeric(as.Date(s[j], format = fmt)))
    }
  }
  f
}

# Valor de la tasa: "." y otros marcadores = sin dato. Acepta coma decimal y el signo %.
valores_tbill <- function(x, sep) {
  s <- trimws(gsub("[\"%]", "", as.character(x)))
  s[!grepl("\\d", s)] <- NA                                                   # ".", "", "NA", "ND", "#N/A", "-"...
  a_numero(s, decimal_es_coma(s[!is.na(s)], sep))
}

leer_tbill <- function(archivo = "tbill_3m.csv") {
  t <- leer_chico(archivo)
  nm <- clave_txt(names(t))
  i_f <- which(nm %in% c("date", "fecha", "observationdate", "dia"))[1]; if (is.na(i_f)) i_f <- 1
  i_v <- which(nm %in% c("dtb3", "tasa", "rate", "value", "valor", "tbill"))[1]
  if (is.na(i_v)) i_v <- setdiff(seq_along(nm), i_f)[1]
  dia <- fechas_tbill(t[[i_f]]); x <- valores_tbill(t[[i_v]], attr(t, "sep"))
  d <- data.frame(fila = seq_len(nrow(t)), dia = dia, x = x)
  filas <- nrow(d); faltantes <- sum(is.na(d$x))
  # Escala: la columna está en % anual. Si una fila suelta viene en fracción (o en puntos base) respecto de sus
  # vecinas, se corrige; solo se cambia si x*100 (o x/100) queda a menos de un factor 3 de la mediana vecina
  # y el valor original está a más de un factor 20 (así no se tocan las tasas casi cero de 2011-2015).
  v <- d[!is.na(d$x) & !is.na(d$dia), ]; v <- v[order(v$dia, v$fila), ]
  if (nrow(v) >= 5) {
    ref <- sapply(seq_len(nrow(v)), function(k) { j <- setdiff(max(1, k - 10):min(nrow(v), k + 10), k); median(v$x[j]) })
    ok_ref <- is.finite(ref) & ref > 0 & v$x > 0
    frac <- ok_ref & v$x * 20 < ref & abs(log(v$x * 100 / ref)) < log(3)
    pb   <- ok_ref & v$x > ref * 20 & abs(log(v$x / 100 / ref)) < log(3)
    v$x[frac] <- v$x[frac] * 100; v$x[pb] <- v$x[pb] / 100
    d$x[match(v$fila, d$fila)] <- v$x
  }
  # Válidas: con fecha y con dato. Si un día se repite, vale la última fila válida del archivo.
  ok <- d[!is.na(d$dia) & !is.na(d$x), ]
  ok <- ok[order(ok$dia, ok$fila), ]; ok <- ok[!duplicated(ok$dia, fromLast = TRUE), ]
  list(dia = ok$dia, pct = ok$x, filas = filas, faltantes = faltantes)
}

# rf diaria de cada día del fondo: última cotización válida en o antes de ese día; rf = DTB3/100/252
rf_del_fondo <- function(dias, TB) {
  pos <- findInterval(dias, TB$dia)
  pos[pos == 0] <- 1                    # (si un día es anterior a toda la serie: la primera cotización disponible)
  pct <- TB$pct[pos]
  list(pct = pct, rf = pct / 100 / 252, sin_dato = !(dias %in% TB$dia))
}

# =============================================================================
# 3. ¿HABILIDAD O SUERTE? t clásico y Newey-West (Bartlett, L = floor(4 (n/100)^(2/9)))
# =============================================================================
lags_nw <- function(n) floor(4 * (n / 100)^(2 / 9))

t_media <- function(e, L) {
  n <- length(e); m <- mean(e); d <- e - m
  g <- sapply(0:L, function(j) sum(d[(j + 1):n] * d[1:(n - j)]) / n)
  V <- g[1] + if (L > 0) 2 * sum((1 - (1:L) / (L + 1)) * g[-1]) else 0
  c(media = m, t_clasico = m / (sd(e) / sqrt(n)), t_nw = m / sqrt(V / n), V = V)
}

mco_hac <- function(y, x, L) {
  n <- length(y); X <- cbind(1, x)
  XtXi <- solve(crossprod(X)); b <- as.vector(XtXi %*% crossprod(X, y))
  u <- as.vector(y - X %*% b)
  se_cl <- sqrt(diag(sum(u^2) / (n - 2) * XtXi))
  Xu <- X * u                                                                 # filas: u_t x_t'
  S <- crossprod(Xu)
  if (L > 0) for (j in 1:L) {
    G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])   # sum u_t u_{t-j} x_t x_{t-j}'
    S <- S + (1 - j / (L + 1)) * (G + t(G))
  }
  se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))
  list(a = b[1], b = b[2], se_cl = se_cl, se_nw = se_nw, u = u)
}

# =============================================================================
# 4. GARCH(1,1) con varianza objetivo y media cero: grilla de alfa y beta
# =============================================================================
# Log-verosimilitud normal; sigma2_1 = s0 y sigma2_t = omega + a r_{t-1}^2 + b sigma2_{t-1}
logver_garch <- function(r, a, b, s0) {
  n <- length(r); w <- (1 - a - b) * s0; h <- numeric(n); h[1] <- s0
  if (n > 1) for (t in 2:n) h[t] <- w + a * r[t - 1]^2 + b * h[t - 1]
  -0.5 * sum(log(2 * pi) + log(h) + r^2 / h)
}

grilla_garch <- function(r, s0) {
  G <- expand.grid(b = round(seq(0.50, 0.98, by = 0.01), 2), a = round(seq(0.01, 0.30, by = 0.01), 2))[, c("a", "b")]
  G <- G[order(G$a, G$b), ]; G <- G[G$a + G$b < 0.995 - 1e-12, ]             # orden: alfa y luego beta crecientes
  a <- G$a; b <- G$b; w <- (1 - a - b) * s0; n <- length(r)
  h <- rep(s0, nrow(G)); ll <- -0.5 * (log(2 * pi) + log(h) + r[1]^2 / h)
  if (n > 1) for (t in 2:n) { h <- w + a * r[t - 1]^2 + b * h; ll <- ll - 0.5 * (log(2 * pi) + log(h) + r[t]^2 / h) }
  k <- which(ll == max(ll))[1]                                                # empate: el primero en ese orden
  list(a = a[k], b = b[k], ll = ll[k], tabla = cbind(G, ll = ll))
}

# =============================================================================
# 5. FUERA DE MUESTRA: pronósticos de varianza con información hasta t-1, QLIKE y Kupiec
# =============================================================================
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))                          # 0 · ln 0 = 0
kupiec <- function(I, p) {
  T <- length(I); x <- sum(I); ph <- x / T
  LR <- -2 * ((xlogy(T - x, 1 - p) + xlogy(x, p)) - (xlogy(T - x, 1 - ph) + xlogy(x, ph)))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}
# Recursión día a día desde el primer día de la muestra: h[t] usa r hasta t-1; h[N+1] = día siguiente al panel
recursion <- function(r, w, a, b, s0) {
  N <- length(r); h <- numeric(N + 1); h[1] <- s0
  for (t in 2:(N + 1)) h[t] <- w + a * r[t - 1]^2 + b * h[t - 1]
  h
}
var_historica <- function(r, idx, v) sapply(idx, function(t) var(r[max(1, t - v):(t - 1)]))

# =============================================================================
# 6. TODO JUNTO
# =============================================================================
leer_par_D6 <- function() {
  p <- leer_chico("parametros_D6.csv")
  g <- function(c) col_num(p, buscar_col(p, c))[1]
  list(inicio = a_dia(p[[buscar_col(p, "inicio")]][1]), fin = a_dia(p[[buscar_col(p, c("fin_estimacion", "fin"))]][1]),
       alfa = g("alfa"), ventana = as.integer(round(g("ventana"))), lambda = g("lambda"),
       ga = g(c("garch_alfa_d4", "garch_alfa")), gb = g(c("garch_beta_d4", "garch_beta")))
}

calcular_D6 <- function(par, dias, rp, rmk, TB) {
  m <- dias >= par$inicio
  d <- dias[m]; r <- rp[m]; rmm <- rmk[m]; N <- length(r)
  RF <- rf_del_fondo(d, TB)
  e <- r - RF$rf; em <- rmm - RF$rf
  is <- d <= par$fin; n <- sum(is); oos <- which(!is)
  # Habilidad o suerte (dentro de muestra)
  L <- lags_nw(n)
  tm <- t_media(e[is], L)
  reg <- mco_hac(e[is], em[is], L)
  # GARCH dentro de muestra (sobre r, no sobre el exceso)
  rI <- r[is]; s0 <- var(rI)
  G <- grilla_garch(rI, s0)
  ll_d4 <- logver_garch(rI, par$ga, par$gb, s0)
  ll_rm <- logver_garch(rI, 1 - par$lambda, par$lambda, s0)    # RiskMetrics = GARCH con alfa = 1-lambda, beta = lambda, omega = 0
  pers <- G$a + G$b
  # Fuera de muestra
  hG <- recursion(r, (1 - G$a - G$b) * s0, G$a, G$b, s0)
  hR <- recursion(r, 0, 1 - par$lambda, par$lambda, s0)
  hH <- var_historica(r, oos, par$ventana)
  ql <- function(h) mean(log(h) + r[oos]^2 / h)
  Q <- c(ql(hH), ql(hR[oos]), ql(hG[oos]))
  z <- qnorm(par$alfa); I <- as.integer(-r[oos] > z * sqrt(hG[oos]))
  K <- if (length(oos)) kupiec(I, 1 - par$alfa) else c(LR = NA, p = NA)
  res <- c(N_IS = n, MEDIA_EXCESO = tm[["media"]], T_CLASICO = tm[["t_clasico"]], NW_LAGS = L, T_NW = tm[["t_nw"]],
           ALFA_ANUAL = 252 * reg$a, BETA = reg$b, T_ALFA_CLASICO = reg$a / reg$se_cl[[1]],
           T_ALFA_NW = reg$a / reg$se_nw[[1]], T_BETA_NW = reg$b / reg$se_nw[[2]],
           GARCH_ALFA = G$a, GARCH_BETA = G$b, GARCH_PERSISTENCIA = pers, GARCH_VIDA_MEDIA = log(0.5) / log(pers),
           GARCH_LOGVER = G$ll, LOGVER_D4 = ll_d4, LOGVER_RM = ll_rm,
           N_OOS = length(oos), QLIKE_HIST = Q[1], QLIKE_EWMA = Q[2], QLIKE_GARCH = Q[3], MEJOR_MODELO = which.min(Q),
           INCUMPL_GARCH_OOS = sum(I), KUPIEC_PVALOR_GARCH_OOS = K[["p"]],
           VOL_GARCH_SIGUIENTE = sqrt(252 * hG[N + 1]))
  cal <- c(FILAS_TBILL = TB$filas, TBILL_FALTANTES = TB$faltantes, DIAS_FONDO_SIN_TBILL = sum(RF$sin_dato),
           RF_PROMEDIO_PCT = mean(RF$pct[is]))
  list(res = res, cal = cal, extra = list(d = d, r = r, rm = rmm, e = e, em = em, is = is, oos = oos, rf = RF, s0 = s0,
                                         grilla = G$tabla, hG = hG, hR = hR, hH = hH, I = I, reg = reg, tm = tm))
}

num <- function(x) ifelse(is.na(x), "", ifelse(x == round(x) & abs(x) < 1e15, sprintf("%.0f", x), sprintf("%.15g", x)))
escribir <- function(v, archivo, cab) writeLines(c(cab, paste(names(v), num(v), sep = ",")), archivo, useBytes = TRUE)

if (!exists("D6_SOLO_FUNCIONES") || !isTRUE(D6_SOLO_FUNCIONES)) {
  t_ini <- Sys.time()
  par <- leer_par_D6()
  TB <- leer_tbill("tbill_3m.csv")
  D <- leer_bases_D4()
  B <- construir(D); rm(D); invisible(gc())
  X <- calcular_D6(par, B$dias, B$rp, B$rm, TB)
  escribir(X$res, "resultados_D6.csv", "metrica,valor")
  escribir(X$cal, "calidad_D6.csv", "indicador,valor")
  cat(sprintf("Listo en %.0f s. Muestra %s a %s | dentro de muestra hasta %s (%d días) | fuera de muestra %d días\n",
              as.numeric(difftime(Sys.time(), t_ini, units = "secs")), dia_a_texto(X$extra$d[1]), dia_a_texto(tail(X$extra$d, 1)),
              dia_a_texto(max(X$extra$d[X$extra$is])), X$res[["N_IS"]], X$res[["N_OOS"]]))
  print(data.frame(valor = signif(X$res, 8)))
  print(data.frame(valor = X$cal))
}
