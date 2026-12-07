# =====================================================================
# buscador.R  -  Motor de busqueda tolerante para La Pala (solo base R)
#
# Que hace:
#   1. Normaliza (tildes, mayusculas, signos) y quita palabras vacias.
#   2. Tolera errores de tipeo, plurales y prefijos.
#   3. Expande sinonimos desde data/sinonimos.csv (editable).
#   4. Detecta filtros en lenguaje natural: region, monto, "abiertas".
#   5. NUNCA devuelve vacio: relaja la busqueda por niveles hasta
#      encontrar algo y le explica al usuario que se relajo.
# =====================================================================

`%||%` <- function(a, b) if (is.null(a)) b else a

LP_STOPWORDS <- c(
  "de","del","la","las","el","los","un","una","unos","unas","y","e","o","u","a",
  "en","con","para","por","que","se","su","sus","al","lo","les","hay","mas","menos",
  "quiero","necesito","busco","buscar","busca","dame","muestrame","mostrar","muestra",
  "dime","algo","sobre","entre","como","cual","cuales","tienen","tiene","favor","hola",
  "ver","encontrar","encuentra","dispone","disponibles","existen","existe","todas","todos",
  "licitacion","licitaciones","oportunidad","oportunidades","convocatoria","convocatorias",
  "proceso","procesos","contratacion","contrataciones"
)

# ---------------------------------------------------------------------
# Normalizacion (independiente del locale del servidor)
# ---------------------------------------------------------------------
.LP_DESDE <- c(0xE1,0xE0,0xE4,0xE2,0xE3,0xE9,0xE8,0xEB,0xEA,0xED,0xEC,0xEF,0xEE,
                0xF3,0xF2,0xF6,0xF4,0xF5,0xFA,0xF9,0xFC,0xFB,0xF1,0xE7)
.LP_A     <- utf8ToInt("aaaaaeeeeiiiiooooouuuunc")
.LP_DESDE <- c(.LP_DESDE, .LP_DESDE - 0x20)   # mayusculas acentuadas
.LP_A     <- c(.LP_A, .LP_A)

lp_sin_tildes <- function(s) {
  if (is.na(s) || !grepl("[\\x80-\\xFF]", s, perl = TRUE, useBytes = TRUE)) return(s)
  cp <- tryCatch(utf8ToInt(s), error = function(e) NULL)
  if (is.null(cp) || anyNA(cp)) return(s)
  i <- match(cp, .LP_DESDE)
  cp[!is.na(i)] <- .LP_A[i[!is.na(i)]]
  intToUtf8(cp)
}

lp_norm <- function(x) {
  x <- enc2utf8(as.character(x)); x[is.na(x)] <- ""
  x <- vapply(x, lp_sin_tildes, character(1), USE.NAMES = FALSE)
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", " ", x, useBytes = TRUE)
  trimws(x)
}

lp_stem <- function(w) {
  if (!length(w)) return(character())
  n <- nchar(w)
  w <- ifelse(n > 5 & endsWith(w, "es"), substr(w, 1, n - 2), w)
  n <- nchar(w)
  ifelse(n > 3 & endsWith(w, "s") & !endsWith(w, "ss"), substr(w, 1, n - 1), w)
}

lp_tokens <- function(x) {
  t <- strsplit(lp_norm(x), " +")[[1]]
  t <- t[nchar(t) >= 2 & !(t %in% LP_STOPWORDS)]
  unique(lp_stem(t))
}

# ---------------------------------------------------------------------
# Columnas, fechas y montos (detecta nombres de columna habituales)
# ---------------------------------------------------------------------
lp_mapear_columnas <- function(df) {
  cand <- list(
    titulo      = c("titulo","title","nombre","objeto","nombre_proceso","name"),
    entidad     = c("entidad","institucion","organismo","comprador","entidad_convocante","buyer","entity"),
    region      = c("region","departamento","ubicacion","lugar","localidad","location"),
    rubro       = c("rubro","categoria","sector","tipo","category","clasificacion"),
    cierre      = c("fecha_cierre","cierre","fecha_limite","fecha_presentacion","deadline","vencimiento"),
    fecha       = c("fecha_publicacion","fecha","publicado","fecha_pub","date"),
    monto       = c("monto","presupuesto","precio_referencial","valor","importe","amount"),
    url         = c("url","enlace","link","fuente_url","url_fuente"),
    estado      = c("estado","status","situacion"),
    descripcion = c("descripcion","description","detalle","resumen","objeto_contratacion")
  )
  nombres <- names(df)
  nn <- gsub(" +", "_", lp_norm(nombres))
  cols <- list(); usados <- character()
  for (campo in names(cand)) {                       # 1) coincidencia exacta
    for (c in cand[[campo]]) {
      j <- match(c, nn)
      if (!is.na(j) && !(nombres[j] %in% usados)) { cols[[campo]] <- nombres[j]; usados <- c(usados, nombres[j]); break }
    }
  }
  for (campo in setdiff(names(cand), names(cols))) { # 2) coincidencia parcial
    for (c in cand[[campo]]) {
      j <- which(grepl(c, nn, fixed = TRUE) & !(nombres %in% usados))[1]
      if (!is.na(j)) { cols[[campo]] <- nombres[j]; usados <- c(usados, nombres[j]); break }
    }
  }
  cols
}

lp_fecha <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  x <- substr(as.character(x), 1, 10)
  mejor <- rep(as.Date(NA), length(x)); n_ok <- -1
  for (f in c("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d")) {
    d <- suppressWarnings(as.Date(x, format = f))
    if (sum(!is.na(d)) > n_ok) { mejor <- d; n_ok <- sum(!is.na(d)) }
  }
  mejor
}

lp_parse_num <- function(s) {
  s <- gsub("[^0-9.,]", "", as.character(s))
  if (is.na(s) || s == "") return(NA_real_)
  if (grepl("\\.", s) && grepl(",", s)) {
    s <- gsub(".", "", s, fixed = TRUE); s <- sub(",", ".", s, fixed = TRUE)
  } else if (grepl(",", s)) {
    s <- if (grepl(",[0-9]{3}$", s)) gsub(",", "", s, fixed = TRUE) else sub(",", ".", s, fixed = TRUE)
  } else if (grepl("\\.[0-9]{3}(\\.|$)", s)) {
    s <- gsub(".", "", s, fixed = TRUE)
  }
  suppressWarnings(as.numeric(s))
}

lp_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  vapply(as.character(x), lp_parse_num, numeric(1), USE.NAMES = FALSE)
}

# ---------------------------------------------------------------------
# Sinonimos (data/sinonimos.csv: columnas grupo,termino)
# ---------------------------------------------------------------------
lp_cargar_sinonimos <- function(path = Sys.getenv("LA_PALA_SINONIMOS", "data/sinonimos.csv")) {
  if (!file.exists(path)) return(list())
  l <- readLines(path, warn = FALSE, encoding = "UTF-8")
  l <- trimws(gsub('"', "", l))
  l <- l[nzchar(l) & !startsWith(l, "#") & grepl(",", l, fixed = TRUE)]
  if (length(l) && grepl("^grupo,", lp_norm(l[1]) )) l <- l[-1]
  if (!length(l)) return(list())
  grupo   <- sub(",.*$", "", l)
  termino <- sub("^[^,]*,", "", l)
  lapply(split(termino, grupo), function(ts) lapply(ts, lp_tokens))
}

lp_sinonimos_de <- function(tok, grupos) {
  out <- character()
  for (g in grupos) {
    if (any(vapply(g, function(t) tok %in% t, logical(1)))) out <- c(out, unlist(g))
  }
  setdiff(unique(out), tok)
}

# ---------------------------------------------------------------------
# Indice del catalogo
# ---------------------------------------------------------------------
lp_indexar <- function(df, cols = NULL, sinonimos = NULL) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  cols <- cols %||% getOption("lp.cols") %||% lp_mapear_columnas(df)
  sinonimos <- sinonimos %||% lp_cargar_sinonimos()
  peso_base <- c(titulo = 3, rubro = 2, entidad = 1.5, region = 1.5, descripcion = 1)
  campos <- cols[names(cols) %in% names(peso_base)]
  pesos  <- peso_base[names(campos)]
  if (length(campos) == 0) {                       # catalogo con columnas desconocidas
    ch <- names(df)[vapply(df, function(c) is.character(c) || is.factor(c), logical(1))]
    campos <- as.list(setNames(ch, ch)); pesos <- setNames(rep(1, length(ch)), ch)
  }
  n <- nrow(df)
  tok_campo <- lapply(names(campos), function(f) {
    lst <- strsplit(lp_norm(df[[campos[[f]]]]), " +")
    lst <- lapply(lst, function(t) lp_stem(t[nchar(t) >= 2 & !(t %in% LP_STOPWORDS)]))
    list(rid = rep(seq_len(n), lengths(lst)), w = unlist(lst, use.names = FALSE) %||% character())
  })
  names(tok_campo) <- names(campos)
  vocab <- unique(unlist(lapply(tok_campo, `[[`, "w")))
  vocab <- vocab[!is.na(vocab) & nzchar(vocab)]

  region_norm <- regiones <- NULL
  if (!is.null(cols$region)) {
    raw <- as.character(df[[cols$region]])
    region_norm <- lp_norm(raw)
    partes <- unique(lp_norm(unlist(strsplit(raw[!is.na(raw)], "[,;/|]| - "))))
    partes <- partes[nzchar(partes) & nchar(partes) >= 3]
    regiones <- partes[order(-nchar(partes))]
  }
  list(
    df = df, n = n, cols = cols, campos = tok_campo, pesos = pesos, vocab = vocab,
    sinonimos = sinonimos, region_norm = region_norm, regiones = regiones,
    fecha  = if (!is.null(cols$fecha))  lp_fecha(df[[cols$fecha]])   else NULL,
    cierre = if (!is.null(cols$cierre)) lp_fecha(df[[cols$cierre]])  else NULL,
    monto  = if (!is.null(cols$monto))  lp_num(df[[cols$monto]])     else NULL,
    estado_norm = if (!is.null(cols$estado)) lp_norm(df[[cols$estado]]) else NULL
  )
}

# ---------------------------------------------------------------------
# Interpretacion de la consulta (filtros en lenguaje natural)
# ---------------------------------------------------------------------
lp_parsear_consulta <- function(consulta, idx) {
  s <- tolower(lp_sin_tildes(enc2utf8(consulta)))
  filtros <- list(); recientes <- FALSE
  mult <- function(u) switch(u, "mil" = 1e3, "k" = 1e3, "millon" = 1e6, "millones" = 1e6, "mm" = 1e6, 1)

  extraer_monto <- function(s, patron_verbo) {
    re <- paste0("(", patron_verbo, ")\\s*(bs\\.?|bob|\\$|usd)?\\s*([0-9][0-9.,]*)\\s*(mil|millones|millon|mm|k)?\\b")
    m <- regexec(re, s, perl = TRUE)
    r <- regmatches(s, m)[[1]]
    if (length(r) == 0) return(list(valor = NULL, s = s))
    v <- lp_parse_num(r[4]) * mult(if (is.na(r[5])) "" else r[5])
    s2 <- sub(re, " ", s, perl = TRUE)
    list(valor = if (!is.na(v) && v >= 1000) v else NULL, s = s2)
  }
  if (!is.null(idx$monto)) {
    a <- extraer_monto(s, "mas de|mayor(?:es)? (?:a|que)|superior(?:es)? a|minimo(?: de)?|al menos")
    if (!is.null(a$valor)) filtros$monto_min <- a$valor; s <- a$s
    b <- extraer_monto(s, "menos de|menor(?:es)? (?:a|que)|inferior(?:es)? a|maximo(?: de)?|no mas de")
    if (!is.null(b$valor)) filtros$monto_max <- b$valor; s <- b$s
  }
  if (grepl("\\b(abiert[oa]s?|vigentes?|activ[oa]s?)\\b", s) &&
      (!is.null(idx$cierre) || !is.null(idx$estado_norm))) {
    filtros$abiertas <- TRUE
  }
  s <- gsub("\\b(abiert[oa]s?|vigentes?|activ[oa]s?)\\b", " ", s)
  if (grepl("\\b(recientes?|ultim[oa]s?|nuev[oa]s?|hoy)\\b", s)) recientes <- TRUE
  s <- gsub("\\b(recientes?|ultim[oa]s?|nuev[oa]s?|hoy)\\b", " ", s)

  qn <- paste0(" ", lp_norm(s), " ")
  regs <- character()
  for (r in idx$regiones) {
    pat <- paste0(" ", r, " ")
    if (grepl(pat, qn, fixed = TRUE)) { regs <- c(regs, r); qn <- gsub(pat, " ", qn, fixed = TRUE) }
  }
  if (length(regs)) filtros$region <- regs
  list(tokens = lp_tokens(qn), filtros = filtros, recientes = recientes)
}

lp_filtro_mask <- function(idx, filtros) {
  ok <- rep(TRUE, idx$n)
  if (!is.null(filtros$region) && !is.null(idx$region_norm)) {
    m <- rep(FALSE, idx$n)
    for (r in filtros$region) m <- m | grepl(paste0("(^| )", r, "( |$)"), idx$region_norm)
    ok <- ok & m
  }
  if (!is.null(filtros$monto_min)) ok <- ok & !is.na(idx$monto) & idx$monto >= filtros$monto_min
  if (!is.null(filtros$monto_max)) ok <- ok & !is.na(idx$monto) & idx$monto <= filtros$monto_max
  if (isTRUE(filtros$abiertas)) {
    if (!is.null(idx$cierre)) ok <- ok & (is.na(idx$cierre) | idx$cierre >= Sys.Date())
    else if (!is.null(idx$estado_norm)) ok <- ok & grepl("abiert|vigent|activ|public|convoc", idx$estado_norm)
  }
  ok
}

# ---------------------------------------------------------------------
# Puntuacion
# ---------------------------------------------------------------------
lp_equivalentes <- function(tok, vocab, sinonimos) {
  pal <- tok; q <- 1
  add <- function(p, qq) if (length(p)) { pal <<- c(pal, p); q <<- c(q, rep(qq, length(p))) }
  if (!grepl("^[0-9]+$", tok)) {
    if (nchar(tok) >= 4) add(vocab[startsWith(vocab, tok)], 0.85)
    add(vocab[nchar(vocab) >= 5 & startsWith(tok, vocab)], 0.8)
    if (nchar(tok) >= 5) {
      maxd <- if (nchar(tok) >= 8) 2 else 1
      cand <- vocab[abs(nchar(vocab) - nchar(tok)) <= maxd]
      if (length(cand)) { d <- drop(adist(tok, cand)); add(cand[d > 0 & d <= maxd], 0.6) }
    }
    for (s in lp_sinonimos_de(tok, sinonimos)) {
      add(s, 0.75)
      if (nchar(s) >= 5) add(vocab[startsWith(vocab, s)], 0.65)
    }
  }
  o <- order(-q); pal <- pal[o]; q <- q[o]
  keep <- !duplicated(pal)
  list(palabras = pal[keep], q = q[keep])
}

lp_puntuar <- function(idx, tokens) {
  n <- idx$n
  if (!length(tokens)) return(list(cobertura = rep(0, n), puntaje = rep(0, n)))
  wmax <- max(idx$pesos)
  mejor <- matrix(0, n, length(tokens))
  for (j in seq_along(tokens)) {
    eq <- lp_equivalentes(tokens[j], idx$vocab, idx$sinonimos)
    for (f in names(idx$pesos)) {
      cf <- idx$campos[[f]]
      if (!length(cf$w)) next
      m <- eq$q[match(cf$w, eq$palabras)]
      ok <- !is.na(m)
      if (!any(ok)) next
      v <- numeric(n); o <- order(m[ok])
      v[cf$rid[ok][o]] <- m[ok][o]
      mejor[, j] <- pmax(mejor[, j], v * idx$pesos[[f]])
    }
  }
  list(cobertura = rowMeans(mejor > 0), puntaje = rowSums(mejor) / (length(tokens) * wmax))
}

# ---------------------------------------------------------------------
# Mensajes para el usuario
# ---------------------------------------------------------------------
lp_mensaje <- function(nivel, n, consulta, relajados = character()) {
  plural <- function(n, s, p) if (n == 1) s else p
  nom <- c(monto = "monto", abiertas = "estado (abiertas)", region = "regi\u00f3n")
  rel <- paste(unname(nom[relajados]), collapse = ", ")
  switch(nivel,
    exacta     = sprintf("Encontr\u00e9 %d %s para \u00ab%s\u00bb.", n, plural(n, "oportunidad", "oportunidades"), consulta),
    parcial    = sprintf("No hall\u00e9 coincidencias con todos los t\u00e9rminos de \u00ab%s\u00bb. Te muestro %d %s que coinciden con parte de tu b\u00fasqueda.", consulta, n, plural(n, "resultado", "resultados")),
    aproximada = sprintf("No hay coincidencias exactas para \u00ab%s\u00bb. Estos %d %s son los m\u00e1s cercanos (t\u00e9rminos parecidos o sin\u00f3nimos).", consulta, n, plural(n, "resultado", "resultados")),
    sin_filtro = sprintf("No hay resultados que cumplan todos tus filtros. Quit\u00e9 el filtro de %s y esto es lo m\u00e1s cercano.", rel),
    filtros    = sprintf("Estas son las oportunidades que cumplen tus filtros (%d).", n),
    recientes  = sprintf("No encontr\u00e9 nada relacionado con \u00ab%s\u00bb. Te muestro las oportunidades m\u00e1s recientes del cat\u00e1logo para que explores.", consulta),
    vacio      = "El cat\u00e1logo todav\u00eda no tiene datos cargados. Intenta de nuevo en unos minutos.",
    sprintf("Resultados para \u00ab%s\u00bb.", consulta))
}

# ---------------------------------------------------------------------
# Busqueda con relajacion progresiva (siempre intenta devolver algo)
# ---------------------------------------------------------------------
lp_buscar <- function(consulta, idx, n = 10) {
  consulta <- as.character(consulta %||% "")[1]; if (is.na(consulta)) consulta <- ""
  consulta_vis <- trimws(consulta)
  res <- function(i, nivel, relajados = character(), pun = NULL, q = NULL) {
    i <- head(i, n)
    df <- idx$df[i, , drop = FALSE]
    df$.puntaje <- if (is.null(pun)) rep(NA_real_, length(i)) else round(pun[i], 3)
    list(resultados = df, nivel = nivel, relajados = relajados,
         mensaje = lp_mensaje(nivel, length(i), consulta_vis, relajados),
         exacto = identical(nivel, "exacta"), tokens = q$tokens %||% character(),
         filtros = q$filtros %||% list())
  }
  if (idx$n == 0) return(res(integer(), "vacio"))

  q <- lp_parsear_consulta(consulta, idx)
  fnum <- if (!is.null(idx$fecha)) { x <- as.numeric(idx$fecha); x[is.na(x)] <- 0; x } else rep(0, idx$n)
  ordenar <- function(i, pun) i[order(-pun[i], -fnum[i])]
  recientes <- function() { i <- order(-fnum, seq_len(idx$n)); res(i, "recientes", q = q) }

  f <- q$filtros
  if (length(q$tokens)) {
    sc <- lp_puntuar(idx, q$tokens); cob <- sc$cobertura; pun <- sc$puntaje
    ok_f <- lp_filtro_mask(idx, f)
    for (par in list(list("exacta", cob >= 1 - 1e-9), list("parcial", cob >= 0.5), list("aproximada", cob > 0))) {
      i <- which(par[[2]] & ok_f)
      if (length(i)) return(res(ordenar(i, pun), par[[1]], pun = pun, q = q))
    }
    relajados <- character(); fl <- f
    grupos <- list(monto = c("monto_min", "monto_max"), abiertas = "abiertas", region = "region")
    for (g in names(grupos)) {
      if (!any(names(fl) %in% grupos[[g]])) next
      fl[grupos[[g]]] <- NULL; relajados <- c(relajados, g)
      i <- which(cob > 0 & lp_filtro_mask(idx, fl))
      if (length(i)) return(res(ordenar(i, pun), "sin_filtro", relajados, pun, q))
    }
  } else if (length(f)) {
    pun <- rep(0, idx$n)
    i <- which(lp_filtro_mask(idx, f))
    if (length(i)) return(res(ordenar(i, pun), "filtros", q = q))
    relajados <- character(); fl <- f
    grupos <- list(monto = c("monto_min", "monto_max"), abiertas = "abiertas", region = "region")
    for (g in names(grupos)) {
      if (!any(names(fl) %in% grupos[[g]])) next
      fl[grupos[[g]]] <- NULL; relajados <- c(relajados, g)
      i <- which(lp_filtro_mask(idx, fl))
      if (length(i) && length(fl)) return(res(ordenar(i, pun), "sin_filtro", relajados, pun, q))
    }
  }
  recientes()
}

# Tarjetas simples (lista de listas) listas para convertir a JSON
lp_a_tarjetas <- function(res, idx) {
  df <- res$resultados; cols <- idx$cols
  get <- function(i, campo) if (!is.null(cols[[campo]])) as.character(df[[cols[[campo]]]][i]) else NA_character_
  lapply(seq_len(nrow(df)), function(i) list(
    titulo = get(i, "titulo"), entidad = get(i, "entidad"), region = get(i, "region"),
    rubro = get(i, "rubro"), monto = get(i, "monto"), cierre = get(i, "cierre"),
    url = get(i, "url"), puntaje = df$.puntaje[i]))
}
