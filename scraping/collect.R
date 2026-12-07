`%||%` <- function(x, y) {
  if (is.null(x) || !length(x)) return(y)
  ausente <- tryCatch(all(is.na(x)), error = function(e) FALSE)
  if (isTRUE(ausente)) y else x
}

paquetes_requeridos <- c("httr", "xml2", "jsonlite", "digest", "curl")
paquetes_faltantes <- paquetes_requeridos[
  !vapply(paquetes_requeridos, requireNamespace, logical(1), quietly = TRUE)
]
if (length(paquetes_faltantes)) {
  stop("Faltan paquetes de R: ", paste(paquetes_faltantes, collapse = ", "),
       ". Instala con install.packages(c(",
       paste(sprintf("'%s'", paquetes_faltantes), collapse = ", "), ")).")
}

argumentos <- commandArgs(trailingOnly = FALSE)
argumento_script <- grep("^--file=", argumentos, value = TRUE)
rutas_candidatas <- c(getwd(), dirname(getwd()))
if (length(argumento_script)) {
  rutas_candidatas <- c(rutas_candidatas, dirname(sub("^--file=", "", argumento_script[[1L]])))
}
for (marco in rev(sys.frames())) {
  ruta <- marco$ofile %||% ""
  if (length(ruta) && nzchar(ruta)) rutas_candidatas <- c(rutas_candidatas, dirname(ruta))
}

buscar_raiz <- function(rutas) {
  for (ruta in unique(rutas)) {
    actual <- normalizePath(ruta, winslash = "/", mustWork = FALSE)
    for (paso in seq_len(10L)) {
      if (file.exists(file.path(actual, "scraping", "sources.json")) &&
          file.exists(file.path(actual, "frontend", "index.html"))) return(actual)
      padre <- dirname(actual)
      if (identical(padre, actual)) break
      actual <- padre
    }
  }
  stop("No se encuentra la carpeta principal de La Pala.", call. = FALSE)
}

RAIZ_PROYECTO <- buscar_raiz(rutas_candidatas)
ARCHIVO_FUENTES <- Sys.getenv("LA_PALA_SOURCES_FILE", file.path(RAIZ_PROYECTO, "scraping", "sources.json"))
DIR_DATOS <- Sys.getenv("LA_PALA_DATA_DIR", file.path(RAIZ_PROYECTO, "data"))
DIR_LOGS <- Sys.getenv("LA_PALA_LOG_DIR", file.path(RAIZ_PROYECTO, "logs"))
ARCHIVO_CATALOGO <- Sys.getenv("LA_PALA_CATALOG_FILE", file.path(DIR_DATOS, "catalogo.json"))
ARCHIVO_REGISTRO <- file.path(DIR_LOGS, "recoleccion.log")
AGENTE_USUARIO <- Sys.getenv("LA_PALA_USER_AGENT", unset = "LaPalaBot/2.0 (contacto: administrador del proyecto)")
AGENTE_ROBOTS <- tolower(sub("[/ ].*$", "", AGENTE_USUARIO))
ESPERA_MINIMA <- suppressWarnings(as.numeric(Sys.getenv("LA_PALA_DELAY_SECONDS", unset = "8")))
if (!is.finite(ESPERA_MINIMA) || ESPERA_MINIMA < 8) ESPERA_MINIMA <- 8
TIEMPO_ESPERA_SEGUNDOS <- suppressWarnings(as.numeric(Sys.getenv("LA_PALA_TIMEOUT_SECONDS", unset = "12")))
if (!is.finite(TIEMPO_ESPERA_SEGUNDOS)) TIEMPO_ESPERA_SEGUNDOS <- 12
TIEMPO_ESPERA_SEGUNDOS <- min(60, max(5, TIEMPO_ESPERA_SEGUNDOS))
PAGINAS_POR_FUENTE <- suppressWarnings(as.integer(Sys.getenv("LA_PALA_MAX_PAGES", unset = "6")))
if (is.na(PAGINAS_POR_FUENTE) || PAGINAS_POR_FUENTE < 1L) PAGINAS_POR_FUENTE <- 6L
PAGINAS_POR_FUENTE <- min(20L, PAGINAS_POR_FUENTE)
CATEGORIA_PRIORITARIA <- Sys.getenv("LA_PALA_CATEGORIA_PRIORITARIA", unset = "")
MODO_CONSULTA <- identical(Sys.getenv("LA_PALA_MODO", unset = ""), "consulta")
CONSULTA_ENLINEA <- Sys.getenv("LA_PALA_CONSULTA", unset = "")
MAX_FUENTES_CONSULTA <- suppressWarnings(as.integer(Sys.getenv("LA_PALA_MAX_FUENTES_CONSULTA", unset = "6")))
if (is.na(MAX_FUENTES_CONSULTA) || MAX_FUENTES_CONSULTA < 1L) MAX_FUENTES_CONSULTA <- 6L
MAX_FUENTES_CONSULTA <- min(MAX_FUENTES_CONSULTA, 10L)

dir.create(dirname(ARCHIVO_CATALOGO), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(ARCHIVO_REGISTRO), recursive = TRUE, showWarnings = FALSE)
ESPERAS_DOMINIO <- new.env(parent = emptyenv())
REGLAS_ROBOTS <- new.env(parent = emptyenv())
ESPERAS_ROBOTS <- new.env(parent = emptyenv())
BUSCADOR <- new.env(parent = emptyenv())
BUSCADOR$entorno <- NULL
BUSCADOR$intentado <- FALSE

registrar <- function(..., nivel = "INFO") {
  linea <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " [", nivel, "] ", paste(..., collapse = ""))
  try(cat(linea, "\n"), silent = TRUE)
  try(cat(linea, "\n", file = ARCHIVO_REGISTRO, append = TRUE), silent = TRUE)
  if (identical(nivel, "ERROR")) {
    try(cat(linea, "\n", file = file.path(DIR_LOGS, "fallas.txt"), append = TRUE), silent = TRUE)
  }
  invisible(linea)
}

if (!exists("registrar_falla", mode = "function")) {
  registrar_falla <- function(contexto, error) {
    detalle <- if (inherits(error, "condition")) conditionMessage(error) else as.character(error)
    registrar(contexto, ": ", detalle, nivel = "ERROR")
  }
}

normalizar_texto <- function(valor) {
  valores <- as.character(unlist(valor, use.names = FALSE))
  texto <- paste(valores[!is.na(valores)], collapse = " ")
  texto <- suppressWarnings(iconv(texto, from = "", to = "ASCII//TRANSLIT", sub = ""))
  if (length(texto) != 1L || is.na(texto)) texto <- ""
  tolower(trimws(gsub("[[:space:]]+", " ", texto)))
}

if (!exists("terminos_consulta", mode = "function")) {
  terminos_consulta <- function(consulta) {
    t <- strsplit(gsub("[^a-z0-9 ]", " ", normalizar_texto(consulta)), " +")[[1L]]
    unique(t[nchar(t) >= 3L])
  }
}

if (!exists("coincide_termino", mode = "function")) {
  coincide_termino <- function(termino, texto) grepl(termino, texto, fixed = TRUE)
}

fecha_segura <- function(valor) {
  valor <- as.character(valor)[1L]
  if (is.na(valor) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", valor)) return(as.Date(NA))
  tryCatch(as.Date(substr(valor, 1L, 10L), format = "%Y-%m-%d"), error = function(e) as.Date(NA))
}

esta_vencida <- function(limite) {
  fecha <- fecha_segura(limite)
  !is.na(fecha) && fecha < Sys.Date()
}

hora_publicada <- function(texto) {
  vacio <- as.POSIXct(NA, tz = "UTC")
  valor <- trimws(as.character(texto %||% ""))
  if (!nzchar(valor)) return(vacio)
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", valor)) {
    normal <- sub("Z$", "+0000", valor)
    normal <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", normal)
    resultado <- tryCatch(suppressWarnings(as.POSIXct(
      normal, tz = "UTC",
      tryFormats = c("%Y-%m-%dT%H:%M:%OS%z", "%Y-%m-%d %H:%M:%S", "%Y-%m-%d")
    )), error = function(e) vacio)
    return(if (length(resultado) == 1L) resultado else vacio)
  }
  m <- regmatches(valor, regexec(
    "([0-9]{1,2}) ([A-Za-z]{3}) ([0-9]{4}) ([0-9]{2}:[0-9]{2}(?::[0-9]{2})?)", valor, perl = TRUE
  ))[[1L]]
  if (length(m) != 5L) return(vacio)
  meses <- c(jan = 1, feb = 2, mar = 3, apr = 4, may = 5, jun = 6, jul = 7, aug = 8, sep = 9, oct = 10, nov = 11, dec = 12)
  mes <- unname(meses[tolower(m[3L])])
  if (is.na(mes)) return(vacio)
  hora <- if (nchar(m[5L]) == 5L) paste0(m[5L], ":00") else m[5L]
  resultado <- tryCatch(as.POSIXct(
    sprintf("%04d-%02d-%02d %s", as.integer(m[4L]), as.integer(mes), as.integer(m[2L]), hora),
    tz = "UTC", format = "%Y-%m-%d %H:%M:%S"
  ), error = function(e) vacio)
  if (length(resultado) != 1L || is.na(resultado)) return(vacio)
  desfase <- regmatches(valor, regexec("([+-])([0-9]{2})([0-9]{2})\\s*$", valor, perl = TRUE))[[1L]]
  if (length(desfase) == 4L) {
    segundos <- as.numeric(desfase[3L]) * 3600 + as.numeric(desfase[4L]) * 60
    resultado <- resultado - (if (identical(desfase[2L], "+")) segundos else -segundos)
  }
  resultado
}

TITULOS_DE_SECCION <- paste0(
  "^(inicio|home|buscar|busqueda|resultados|convocatorias?|noticias?|becas?|",
  "contratacion(es)?( menores| directas| en el extranjero)?|",
  "licitacion(es)?( publicas?)?|programa anual de contrataciones|",
  "publicacion( omas)?|requisitos|marco normativo|compras publicas|",
  "adquisiciones?|empleos?|ofertas laborales?|transparencia|contacto|nosotros)$"
)

es_texto_util <- function(titulo, descripcion = "") {
  titulo_plano <- normalizar_texto(titulo)
  if (nchar(titulo_plano) < 10L || grepl(TITULOS_DE_SECCION, titulo_plano)) return(FALSE)
  inicio <- normalizar_texto(substr(as.character(descripcion), 1L, 400L))
  if (grepl("pasar al contenido|saltar al contenido|ir al contenido|skip to (main )?content|menu principal", substr(inicio, 1L, 120L))) return(FALSE)
  palabras_menu <- c("institucional", "historia", "mision y vision", "organigrama", "transparencia", "mapa del sitio", "directorio", "quienes somos", "politica de privacidad", "inicio")
  sum(vapply(palabras_menu, function(w) grepl(w, inicio, fixed = TRUE), logical(1))) < 4L
}

texto_seguro <- function(valor, por_defecto = "") {
  if (is.null(valor) || !length(valor) || is.list(valor) || is.na(valor[[1L]])) return(por_defecto)
  texto <- trimws(as.character(valor[[1L]]))
  if (nzchar(texto)) texto else por_defecto
}

limpiar_texto <- function(valor, maximo = 12000L) {
  if (is.null(valor) || !length(valor) || (length(valor) == 1L && is.na(valor))) return("")
  valores <- as.character(unlist(valor, use.names = FALSE))
  texto <- paste(valores[!is.na(valores)], collapse = " ")
  texto <- gsub("<[^>]+>", " ", texto)
  texto <- gsub("&nbsp;|&#160;", " ", texto, ignore.case = TRUE)
  texto <- gsub("[\r\n\t]+", " ", texto)
  texto <- trimws(gsub("[[:space:]]+", " ", texto))
  substr(texto, 1L, maximo)
}

partes_url <- function(url) {
  if (length(url) != 1L || is.na(url) || !nzchar(trimws(url))) return(NULL)
  parsed <- tryCatch(xml2::url_parse(url), error = function(e) NULL)
  if (is.null(parsed)) return(NULL)
  esquema <- tolower(as.character((parsed$scheme %||% "")[[1L]]))
  host <- parsed$hostname %||% parsed$server %||% parsed$host %||% ""
  host <- if (length(host) && !is.na(host[[1L]])) tolower(trimws(as.character(host[[1L]]))) else ""
  ruta <- parsed$path %||% "/"
  ruta <- if (length(ruta) && !is.na(ruta[[1L]]) && nzchar(ruta[[1L]])) as.character(ruta[[1L]]) else "/"
  puerto <- suppressWarnings(as.integer(parsed$port %||% NA))
  puerto <- if (length(puerto) == 1L && !is.na(puerto) && puerto > 0L) as.character(puerto) else ""
  list(esquema = esquema, host = host, ruta = ruta, puerto = puerto)
}

ruta_consulta <- function(url) {
  resto <- sub("^[A-Za-z][A-Za-z0-9+.-]*://[^/?#]*", "", url)
  resto <- sub("#.*$", "", resto)
  if (!nzchar(resto)) "/" else if (startsWith(resto, "?")) paste0("/", resto) else resto
}

host_privado <- function(host) {
  if (identical(Sys.getenv("LA_PALA_PERMITIR_PRIVADOS", unset = "0"), "1")) return(FALSE)
  host <- tolower(as.character(host))
  host %in% c("localhost", "0.0.0.0", "::1") ||
    grepl("\\.(local|internal|localhost)$", host) ||
    grepl("^(127\\.|10\\.|192\\.168\\.|169\\.254\\.|172\\.(1[6-9]|2[0-9]|3[01])\\.)", host)
}

url_https_valida <- function(url) {
  partes <- partes_url(url)
  if (is.null(partes) || !nzchar(partes$host)) return(FALSE)
  if (!partes$esquema %in% c("http", "https")) return(FALSE)
  if (identical(partes$esquema, "http") && identical(Sys.getenv("LA_PALA_PERMITIR_HTTP", unset = "1"), "0")) return(FALSE)
  if (grepl("^[a-z][a-z0-9+.-]*://[^/?#]*@", tolower(url))) return(FALSE)
  !host_privado(partes$host)
}

clave_url <- function(url) {
  url <- sub("#.*$", "", trimws(as.character(url)))
  url <- sub("^https?://", "", tolower(url))
  url <- sub("^www\\.", "", url)
  sub("/+$", "", url)
}

mismo_dominio <- function(a, b) {
  partes_a <- partes_url(a)
  partes_b <- partes_url(b)
  !is.null(partes_a) && !is.null(partes_b) &&
    partes_a$esquema %in% c("http", "https") && partes_b$esquema %in% c("http", "https") &&
    nzchar(partes_a$host) && identical(sub("^www\\.", "", partes_a$host), sub("^www\\.", "", partes_b$host))
}

url_absoluta <- function(enlace, base) {
  enlace <- trimws(as.character(enlace %||% ""))
  if (!nzchar(enlace) || grepl("^(javascript:|mailto:|tel:|data:|#)", enlace, ignore.case = TRUE)) return("")
  resultado <- tryCatch(xml2::url_absolute(enlace, base), error = function(e) "")
  if (!url_https_valida(resultado)) "" else resultado
}

leer_json <- function(ruta, alternativo) {
  if (!file.exists(ruta) || isTRUE(file.info(ruta)$isdir) || file.info(ruta)$size == 0) return(alternativo)
  tryCatch(jsonlite::fromJSON(ruta, simplifyVector = FALSE), error = function(e) {
    stop("No se pudo leer ", basename(ruta), ": ", conditionMessage(e), call. = FALSE)
  })
}

guardar_json <- function(valor, ruta) {
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  temporal <- tempfile(pattern = paste0(".", basename(ruta), "-"), tmpdir = dirname(ruta))
  respaldo <- paste0(ruta, ".bak")
  on.exit(if (file.exists(temporal)) unlink(temporal), add = TRUE)
  jsonlite::write_json(
    valor, temporal, auto_unbox = TRUE, pretty = TRUE,
    na = "null", null = "null", dataframe = "rows"
  )
  if (!file.exists(temporal) || is.na(file.info(temporal)$size) || file.info(temporal)$size == 0) {
    stop("No se pudo generar el JSON temporal de ", basename(ruta), call. = FALSE)
  }
  if (file.rename(temporal, ruta)) return(invisible(TRUE))
  if (file.exists(respaldo)) unlink(respaldo)
  habia_destino <- file.exists(ruta)
  if (habia_destino && !file.rename(ruta, respaldo)) {
    stop("No se pudo respaldar ", basename(ruta), call. = FALSE)
  }
  if (!file.rename(temporal, ruta)) {
    if (habia_destino && file.exists(respaldo)) file.rename(respaldo, ruta)
    stop("No se pudo publicar ", basename(ruta), call. = FALSE)
  }
  if (file.exists(respaldo)) unlink(respaldo)
  invisible(TRUE)
}

leer_fuentes <- function() {
  datos <- leer_json(ARCHIVO_FUENTES, list(fuentes = list()))
  fuentes <- datos$fuentes %||% datos$sources %||% list()
  if (!is.list(fuentes)) stop("sources.json debe contener una lista llamada fuentes.", call. = FALSE)
  Filter(function(fuente) {
    is.list(fuente) && isTRUE(fuente$habilitada %||% fuente$enabled %||% FALSE) &&
      url_https_valida(as.character(fuente$url %||% "")) &&
      nzchar(as.character(fuente$categoria %||% fuente$category %||% ""))
  }, fuentes)
}

source(file.path(RAIZ_PROYECTO, "scraping", "red_segura.R"), local = TRUE)

ubicar_archivo_modulo <- function(nombre, variable) {
  explicito <- Sys.getenv(variable, "")
  candidatos <- c(explicito, file.path(RAIZ_PROYECTO, c(".", "scraping", "api", "backend", "server", "R", "src"), nombre))
  candidatos <- candidatos[nzchar(candidatos) & file.exists(candidatos)]
  if (length(candidatos)) return(normalizePath(candidatos[[1L]], winslash = "/"))
  patron <- paste0("^", gsub(".", "\\.", nombre, fixed = TRUE), "$")
  encontrados <- tryCatch(list.files(RAIZ_PROYECTO, pattern = patron, recursive = TRUE, full.names = TRUE), error = function(e) character())
  encontrados <- encontrados[!grepl("node_modules|/\\.git/", encontrados)]
  if (length(encontrados)) normalizePath(encontrados[[1L]], winslash = "/") else ""
}

cargar_buscador <- function() {
  if (isTRUE(BUSCADOR$intentado)) return(BUSCADOR$entorno)
  BUSCADOR$intentado <- TRUE
  if (identical(Sys.getenv("LA_PALA_BUSCADOR", unset = "1"), "0")) return(NULL)
  ruta <- ubicar_archivo_modulo("buscador.R", "LA_PALA_BUSCADOR_FILE")
  if (!nzchar(ruta)) {
    registrar("buscador.R no encontrado; se usa la seleccion basica de fuentes.", nivel = "WARN")
    return(NULL)
  }
  entorno <- new.env(parent = globalenv())
  ok <- tryCatch({
    sys.source(ruta, envir = entorno, keep.source = FALSE)
    all(vapply(c("lp_indexar", "lp_buscar", "lp_cargar_sinonimos"), function(f) is.function(entorno[[f]]), logical(1)))
  }, error = function(e) {
    registrar("No se pudo cargar buscador.R: ", conditionMessage(e), nivel = "WARN")
    FALSE
  })
  if (!isTRUE(ok)) return(NULL)
  BUSCADOR$entorno <- entorno
  registrar("Buscador tolerante cargado desde ", ruta)
  entorno
}

puntaje_busqueda_fuentes <- function(fuentes, consulta) {
  cero <- numeric(length(fuentes))
  if (!length(fuentes) || !nzchar(trimws(consulta))) return(cero)
  b <- cargar_buscador()
  if (is.null(b)) return(cero)
  tryCatch({
    tabla <- data.frame(
      nombre = vapply(fuentes, function(f) texto_seguro(f$nombre, texto_seguro(f$url)), character(1)),
      categoria = vapply(fuentes, function(f) texto_seguro(f$categoria), character(1)),
      descripcion = vapply(fuentes, function(f) {
        paste(texto_seguro(f$nota), texto_seguro(f$departamento), texto_seguro(f$ciudad),
              sub("^https?://(www\\.)?", "", texto_seguro(f$url)))
      }, character(1)),
      stringsAsFactors = FALSE
    )
    tabla$fila <- seq_len(nrow(tabla))
    sinonimos <- b$lp_cargar_sinonimos(file.path(DIR_DATOS, "sinonimos.csv"))
    idx <- b$lp_indexar(tabla, cols = list(titulo = "nombre", rubro = "categoria", descripcion = "descripcion"), sinonimos = sinonimos)
    res <- b$lp_buscar(consulta, idx, n = nrow(tabla))
    pesos_nivel <- c(exacta = 12, parcial = 7, aproximada = 4, sin_filtro = 4)
    base <- unname(pesos_nivel[as.character(res$nivel)])
    if (!length(base) || is.na(base)) return(cero)
    filas <- res$resultados$fila
    cero[filas] <- base + 6 * pmax(0, res$resultados$.puntaje)
    cero
  }, error = function(e) {
    registrar("Buscador tolerante omitido: ", conditionMessage(e), nivel = "WARN")
    cero
  })
}

obtener <- function(url, accept = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8", intento = 1L) {
  if (!url_https_valida(url)) return(NULL)
  inicial <- url
  actual <- url
  for (salto in seq_len(4L)) {
    dominio <- partes_url(actual)$host
    if (!is.null(red_permitir(dominio))) return(NULL)
    demora_requerida <- if (exists(dominio, envir = ESPERAS_ROBOTS, inherits = FALSE)) {
      get(dominio, envir = ESPERAS_ROBOTS, inherits = FALSE)
    } else ESPERA_MINIMA
    anterior <- if (exists(dominio, envir = ESPERAS_DOMINIO, inherits = FALSE)) {
      get(dominio, envir = ESPERAS_DOMINIO)
    } else as.POSIXct("1970-01-01", tz = "UTC")
    restante <- max(ESPERA_MINIMA, demora_requerida) - as.numeric(difftime(Sys.time(), anterior, units = "secs"))
    if (is.finite(restante) && restante > 0) Sys.sleep(restante)
    assign(dominio, Sys.time(), envir = ESPERAS_DOMINIO)
    red_pausa_global()
    if (exists("informar_solicitud_recoleccion", mode = "function", inherits = TRUE)) {
      try(informar_solicitud_recoleccion(actual), silent = TRUE)
    }

    respuesta <- tryCatch(httr::GET(
      actual,
      httr::user_agent(AGENTE_USUARIO),
      httr::accept(accept),
      httr::timeout(TIEMPO_ESPERA_SEGUNDOS),
      red_opciones_curl()
    ), error = function(e) e)
    transitorio <- inherits(respuesta, "error") || is.null(respuesta)
    if (inherits(respuesta, "error") && grepl(
      "could not resolve host|name or service not known|temporary failure in name resolution|no such host",
      conditionMessage(respuesta), ignore.case = TRUE
    )) {
      registrar("Fallo DNS en ", actual, ": ", conditionMessage(respuesta), nivel = "ERROR")
      red_fallo_dns(dominio)
      return(NULL)
    }
    if (!(inherits(respuesta, "error") || is.null(respuesta))) red_exito()
    if (transitorio && intento < 3L) {
      Sys.sleep(min(8, ESPERA_MINIMA * 2^(intento - 1L)))
      return(obtener(actual, accept, intento + 1L))
    }
    if (transitorio) {
      detalle <- if (inherits(respuesta, "error")) conditionMessage(respuesta) else "respuesta de red vacía"
      registrar("Fallo de conexión en ", actual, ": ", detalle, nivel = "ERROR")
      return(NULL)
    }
    codigo <- codigo_respuesta(respuesta)
    if (codigo %in% c(408L, 425L, 500L, 502L, 503L, 504L) && intento < 3L) {
      cabeceras <- httr::headers(respuesta)
      retry_after <- suppressWarnings(as.numeric(cabeceras[["retry-after"]] %||% NA_real_))
      demora <- if (is.finite(retry_after)) min(30, max(ESPERA_MINIMA, retry_after)) else min(8, ESPERA_MINIMA * 2^(intento - 1L))
      Sys.sleep(demora)
      return(obtener(actual, accept, intento + 1L))
    }
    if (!codigo %in% c(301L, 302L, 303L, 307L, 308L)) return(respuesta)

    destino <- httr::headers(respuesta)[["location"]] %||% ""
    siguiente <- url_absoluta(destino, actual)
    degradacion <- nzchar(siguiente) && startsWith(actual, "https://") && startsWith(siguiente, "http://")
    if (!nzchar(siguiente) || !mismo_dominio(inicial, siguiente) || degradacion) {
      registrar("Redirección descartada en ", actual, " -> ", if (nzchar(siguiente)) siguiente else destino,
                if (degradacion) " (baja de HTTPS a HTTP)." else " (otro dominio o URL no válida).", nivel = "ERROR")
      return(NULL)
    }
    actual <- siguiente
  }
  NULL
}

texto_respuesta <- function(respuesta) {
  if (is.null(respuesta)) return("")
  tryCatch(httr::content(respuesta, as = "text", encoding = "UTF-8"), error = function(e) "")
}

codigo_respuesta <- function(respuesta) {
  if (is.null(respuesta)) return(0L)
  tryCatch(as.integer(httr::status_code(respuesta)), error = function(e) 0L)
}

agente_coincide <- function(valor) {
  valor <- sub("/.*$", "", tolower(trimws(valor)))
  nzchar(valor) && identical(valor, AGENTE_ROBOTS)
}

nuevo_grupo_robots <- function() {
  list(agentes = character(), bloqueadas = character(), permitidas = character(), espera = 0)
}

parsear_robots <- function(texto) {
  texto <- substr(texto, 1L, 512000L)
  texto <- sub("^\ufeff", "", gsub("\r\n?", "\n", texto))
  lineas <- strsplit(texto, "\n", fixed = TRUE)[[1L]]
  lineas <- trimws(sub("#.*$", "", lineas))
  lineas <- lineas[nzchar(lineas)]

  grupos <- list()
  actual <- 0L
  leyendo_agentes <- FALSE
  mapas <- character()

  for (linea in lineas) {
    pos <- regexpr(":", linea, fixed = TRUE)
    if (pos < 1L) next
    clave <- gsub("[^a-z]", "", tolower(trimws(substr(linea, 1L, pos - 1L))))
    valor <- trimws(substr(linea, pos + 1L, nchar(linea)))

    if (clave == "sitemap") {
      if (url_https_valida(valor)) mapas <- c(mapas, valor)
      next
    }

    if (clave == "useragent") {
      if (!leyendo_agentes || actual == 0L) {
        grupos[[length(grupos) + 1L]] <- nuevo_grupo_robots()
        actual <- length(grupos)
      }
      grupos[[actual]]$agentes <- c(grupos[[actual]]$agentes, tolower(valor))
      leyendo_agentes <- TRUE
      next
    }

    if (actual == 0L) next
    leyendo_agentes <- FALSE

    if (clave == "disallow") {
      if (nzchar(valor)) grupos[[actual]]$bloqueadas <- c(grupos[[actual]]$bloqueadas, valor)
    } else if (clave == "allow") {
      if (nzchar(valor)) grupos[[actual]]$permitidas <- c(grupos[[actual]]$permitidas, valor)
    } else if (clave == "crawldelay") {
      demora <- suppressWarnings(as.numeric(valor))
      if (length(demora) == 1L && is.finite(demora) && demora >= 0) {
        grupos[[actual]]$espera <- max(grupos[[actual]]$espera, demora)
      }
    }
  }

  especificos <- Filter(function(g) any(vapply(g$agentes, agente_coincide, logical(1))), grupos)
  generales <- Filter(function(g) "*" %in% g$agentes, grupos)
  elegidos <- if (length(especificos)) especificos else generales

  list(
    bloqueadas = as.character(unlist(lapply(elegidos, function(g) g$bloqueadas), use.names = FALSE)),
    permitidas = as.character(unlist(lapply(elegidos, function(g) g$permitidas), use.names = FALSE)),
    espera = max(0, unlist(lapply(elegidos, function(g) g$espera), use.names = FALSE)),
    mapas = unique(mapas)
  )
}

coincide_regla_robots <- function(ruta, patron) {
  if (!nzchar(patron)) return(FALSE)
  final_exacto <- endsWith(patron, "$")
  patron <- sub("\\$$", "", patron)
  patron <- gsub("([.+?^|(){}\\[\\]\\\\])", "\\\\\\1", patron, perl = TRUE)
  patron <- gsub("*", ".*", patron, fixed = TRUE)
  expresion <- paste0("^", patron, if (final_exacto) "$" else "")
  isTRUE(tryCatch(grepl(expresion, ruta, perl = TRUE), error = function(e) FALSE))
}

longitud_regla <- function(patrones) {
  if (!length(patrones)) return(-1L)
  max(nchar(gsub("[*$]", "", patrones)))
}

regla_aplica <- function(ruta, bloqueadas, permitidas) {
  bloqueo <- bloqueadas[vapply(bloqueadas, coincide_regla_robots, logical(1), ruta = ruta)]
  permiso <- permitidas[vapply(permitidas, coincide_regla_robots, logical(1), ruta = ruta)]
  if (!length(bloqueo)) return(TRUE)
  if (!length(permiso)) return(FALSE)
  longitud_regla(permiso) >= longitud_regla(bloqueo)
}

obtener_robots <- function(parsed) {
  esquemas <- unique(c(parsed$esquema, if (identical(parsed$esquema, "https")) "http" else "https"))
  respuesta <- NULL
  for (esquema in esquemas) {
    con_puerto <- identical(esquema, parsed$esquema) && nzchar(parsed$puerto %||% "")
    destino <- paste0(esquema, "://", parsed$host, if (con_puerto) paste0(":", parsed$puerto) else "", "/robots.txt")
    respuesta <- obtener(destino, "text/plain,*/*")
    if (!is.null(respuesta) && codigo_respuesta(respuesta) != 0L) break
  }
  respuesta
}

cargar_reglas_robots <- function(parsed, origen) {
  respuesta <- obtener_robots(parsed)
  codigo <- codigo_respuesta(respuesta)
  estricto <- identical(Sys.getenv("LA_PALA_ROBOTS_ESTRICTO", unset = "0"), "1")
  base <- list(demora = ESPERA_MINIMA, mapas = character(), bloqueadas = character(), permitidas = character())

  if (!is.null(respuesta) && codigo >= 400L && codigo < 500L && !codigo %in% c(401L, 403L, 408L, 425L, 429L, 451L)) {
    return(c(list(disponible = TRUE, estado = if (codigo == 404L) "sin_archivo_robots" else "robots_no_disponible_4xx"), base))
  }
  if (is.null(respuesta) || codigo == 0L || codigo >= 500L || codigo %in% c(401L, 403L, 429L) || codigo < 200L || codigo >= 300L) {
    bloqueo_explicito <- codigo %in% c(401L, 403L, 429L)
    continuar <- !estricto && !bloqueo_explicito
    registrar("No se pudo verificar robots.txt en ", origen, " (HTTP ", codigo, ")",
              if (continuar) "; se continúa con cautela." else ".", nivel = if (continuar) "WARN" else "ERROR")
    return(c(list(
      disponible = continuar,
      estado = if (continuar) "no_verificable_continuar" else if (bloqueo_explicito) "bloqueado" else "no_verificable",
      sin_respuesta = is.null(respuesta)
    ), base))
  }
  parseadas <- parsear_robots(texto_respuesta(respuesta))
  list(
    disponible = TRUE,
    estado = "robots_leido",
    demora = max(ESPERA_MINIMA, parseadas$espera),
    mapas = parseadas$mapas,
    bloqueadas = parseadas$bloqueadas,
    permitidas = parseadas$permitidas
  )
}

revisar_robots <- function(url) {
  parsed <- partes_url(url)
  if (is.null(parsed) || !nzchar(parsed$host)) {
    return(list(permitido = FALSE, disponible = FALSE, estado = "url_invalida", bloqueadas = character(), permitidas = character(), mapas = character(), demora = ESPERA_MINIMA))
  }
  origen <- paste0(parsed$esquema, "://", parsed$host, if (nzchar(parsed$puerto %||% "")) paste0(":", parsed$puerto) else "")
  if (!exists(origen, envir = REGLAS_ROBOTS, inherits = FALSE)) {
    reglas <- cargar_reglas_robots(parsed, origen)
    assign(origen, reglas, envir = REGLAS_ROBOTS)
    assign(parsed$host, reglas$demora, envir = ESPERAS_ROBOTS)
  }
  reglas <- get(origen, envir = REGLAS_ROBOTS)
  permitido <- isTRUE(reglas$disponible) && regla_aplica(ruta_consulta(url), reglas$bloqueadas, reglas$permitidas)
  reglas$permitido <- permitido
  if (identical(reglas$estado, "robots_leido")) reglas$estado <- if (permitido) "permitido" else "bloqueado"
  reglas
}

permiso_url <- function(url, reglas) {
  if (!isTRUE(reglas$disponible %||% reglas$permitido)) return(FALSE)
  regla_aplica(ruta_consulta(url), reglas$bloqueadas, reglas$permitidas)
}

patrones_categoria <- list(
  convocatorias = "convocatoria|llamado|programa|concurso|postulacion|oportunidad",
  empleo_publico = "empleo|trabajo|personal|servidor|cargo|vacante|seleccion|recursos humanos|convocatoria",
  contrataciones = "sicoes|licitacion|contratacion|contrato|compra|adquisicion|convocatoria|proveedor",
  merito = "merito|seleccion|evaluacion|convocatoria|admisiones|concurso|docente",
  becas = "beca|pasantia|movilidad|estudio|scholarship|convocatoria|programa|posgrado|maestria|doctorado|intercambio",
  fondos = "fondo|financiamiento|financiar|apoyo|grant|convocatoria|proyecto",
  precios = "precio|producto|farmacia|alquiler|repuesto|mercado|cotizacion",
  normativa = "norma|gaceta|ley|decreto|resolucion|reglamento|edicto"
)

es_enlace_relevante <- function(url, texto, categoria) {
  patron <- patrones_categoria[[categoria]] %||% "convocatoria|oportunidad"
  texto_busqueda <- normalizar_texto(paste(url, texto))
  grepl(patron, texto_busqueda, perl = TRUE) && !grepl("\\.(jpg|jpeg|png|gif|css|js|zip|rar)(\\?|$)", tolower(url))
}

enlaces_html <- function(documento, pagina, categoria) {
  nodos <- xml2::xml_find_all(documento, "//a[@href]")
  if (!length(nodos)) return(character())
  hrefs <- xml2::xml_attr(nodos, "href")
  textos <- xml2::xml_text(nodos)
  enlaces <- vapply(seq_along(hrefs), function(i) url_absoluta(hrefs[i], pagina), character(1))
  contextos <- vapply(seq_along(nodos), function(i) {
    nodo <- nodos[[i]]
    contenedor <- tryCatch(xml2::xml_find_first(
      nodo, "ancestor::tr[1] | ancestor::article[1] | ancestor::li[1] | ancestor::*[contains(@class,'card') or contains(@class,'item')][1]"
    ), error = function(e) NULL)
    if (is.null(contenedor) || inherits(contenedor, "xml_missing")) {
      contenedor <- tryCatch(xml2::xml_parent(nodo), error = function(e) NULL)
    }
    if (is.null(contenedor) || inherits(contenedor, "xml_missing")) "" else limpiar_texto(xml2::xml_text(contenedor), 1600L)
  }, character(1))
  keep <- vapply(seq_along(enlaces), function(i) {
    if (!nzchar(enlaces[i]) || !mismo_dominio(enlaces[i], pagina)) return(FALSE)
    if (grepl("\\.(jpg|jpeg|png|gif|svg|css|js|zip|rar|7z)(\\?|$)", tolower(enlaces[i]))) return(FALSE)
    es_enlace_relevante(enlaces[i], paste(textos[i], contextos[i]), categoria)
  }, logical(1))
  unique(enlaces[keep])
}

enlaces_mapa <- function(url, reglas, categoria) {
  mapas <- unique(c(reglas$mapas, url_absoluta("/sitemap.xml", url)))
  salida <- character()
  for (mapa in head(mapas, 3L)) {
    if (!mismo_dominio(mapa, url) || !permiso_url(mapa, reglas)) next
    respuesta <- obtener(mapa, "application/xml,text/xml,*/*")
    codigo <- codigo_respuesta(respuesta)
    if (is.null(respuesta) || codigo < 200L || codigo >= 300L) next
    documento <- tryCatch(xml2::read_xml(texto_respuesta(respuesta)), error = function(e) NULL)
    if (is.null(documento)) next
    ubicaciones <- xml2::xml_text(xml2::xml_find_all(documento, "//*[local-name()='loc']"))
    ubicaciones <- vapply(ubicaciones, url_absoluta, character(1), base = mapa)
    salida <- c(salida, ubicaciones[vapply(ubicaciones, function(u) {
      mismo_dominio(u, url) && es_enlace_relevante(u, u, categoria)
    }, logical(1))])
  }
  unique(salida)
}

extraer_fecha_limite <- function(texto) {
  texto_original <- paste(as.character(texto), collapse = " ")
  contexto <- "(?:fecha\\s+l[ií]mite|plazo\\s+de\\s+postulaci[oó]n|hasta\\s+el|cierre(?:\\s+el|\\s+de\\s+postulaciones)?|fecha\\s+de\\s+cierre)[^0-9]{0,55}"
  iso <- "[0-9]{4}-(?:0[1-9]|1[0-2])-(?:0[1-9]|[12][0-9]|3[01])(?![0-9])"
  numerica <- "(?:0?[1-9]|[12][0-9]|3[01])[/.-](?:0?[1-9]|1[0-2])[/.-][0-9]{4}(?![0-9])"
  textual <- "[0-3]?[0-9] de (?:enero|febrero|marzo|abril|mayo|junio|julio|agosto|septiembre|setiembre|octubre|noviembre|diciembre) de? [0-9]{4}(?![0-9])"
  coincidencia <- regmatches(texto_original, regexec(paste0(contexto, "(", paste(c(iso, numerica, textual), collapse = "|"), ")"), texto_original, ignore.case = TRUE, perl = TRUE))[[1L]]
  if (length(coincidencia) < 2L || !nzchar(coincidencia[[2L]])) return("")
  valor <- coincidencia[[2L]]
  fecha_valida <- function(fecha, anio, mes, dia) {
    !is.na(fecha) && as.integer(format(fecha, "%Y")) == as.integer(anio) &&
      as.integer(format(fecha, "%m")) == as.integer(mes) && as.integer(format(fecha, "%d")) == as.integer(dia)
  }

  if (grepl("^[0-9]{4}-", valor)) {
    partes <- as.integer(strsplit(valor, "-", fixed = TRUE)[[1L]])
    fecha <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", partes[1L], partes[2L], partes[3L]), format = "%Y-%m-%d"))
    if (fecha_valida(fecha, partes[1L], partes[2L], partes[3L])) return(as.character(fecha))
  }

  if (grepl("^[0-9]{1,2}[/.-]", valor)) {
    partes <- as.integer(strsplit(valor, "[/.-]", perl = TRUE)[[1L]])
    fecha <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", partes[3L], partes[2L], partes[1L]), format = "%Y-%m-%d"))
    if (fecha_valida(fecha, partes[3L], partes[2L], partes[1L])) return(as.character(fecha))
  }

  meses <- c(enero = "01", febrero = "02", marzo = "03", abril = "04", mayo = "05", junio = "06", julio = "07", agosto = "08", septiembre = "09", setiembre = "09", octubre = "10", noviembre = "11", diciembre = "12")
  if (grepl(" de (enero|febrero|marzo|abril|mayo|junio|julio|agosto|septiembre|setiembre|octubre|noviembre|diciembre) ", valor, ignore.case = TRUE)) {
    partes <- strsplit(valor, " +")[[1L]]
    mes <- meses[[tolower(partes[3L])]]
    fecha <- suppressWarnings(as.Date(sprintf("%04d-%s-%02d", as.integer(partes[5L]), mes, as.integer(partes[1L])), format = "%Y-%m-%d"))
    if (fecha_valida(fecha, partes[5L], mes, partes[1L])) return(as.character(fecha))
  }
  ""
}

titulo_pagina <- function(documento) {
  titulo <- limpiar_texto(xml2::xml_text(xml2::xml_find_first(documento, "//main//h1 | //article//h1 | //h1")), 240L)
  if (!nzchar(titulo)) titulo <- limpiar_texto(xml2::xml_text(xml2::xml_find_first(documento, "//title")), 240L)
  titulo
}

texto_pagina <- function(documento) {
  serializado <- xml2::xml_serialize(documento, NULL)
  copia <- xml2::xml_unserialize(serializado)
  ruido <- xml2::xml_find_all(copia, "//script | //style | //noscript | //nav | //footer | //header")
  if (length(ruido)) xml2::xml_remove(ruido)
  limpiar_texto(xml2::xml_text(xml2::xml_find_first(copia, "//body")), 12000L)
}

extraer_bloques_publicacion <- function(documento) {
  copia <- xml2::xml_unserialize(xml2::xml_serialize(documento, NULL))
  ruido <- xml2::xml_find_all(copia, "//script | //style | //noscript | //nav | //footer | //header | //form | //aside")
  if (length(ruido)) xml2::xml_remove(ruido)
  contenedor <- xml2::xml_find_first(copia, "//main | //article | //*[@role='main']")
  if (inherits(contenedor, "xml_missing")) contenedor <- xml2::xml_find_first(copia, "//body")
  nodos <- xml2::xml_find_all(contenedor, ".//h1 | .//h2 | .//h3 | .//h4 | .//p | .//li | .//tr | .//dt | .//dd")
  if (!length(nodos)) return(list())
  salida <- list(); seccion <- ""
  for (nodo in nodos) {
    texto <- limpiar_texto(xml2::xml_text(nodo), 900L)
    if (!nzchar(texto)) next
    etiqueta <- tolower(xml2::xml_name(nodo))
    if (etiqueta %in% c("h1", "h2", "h3", "h4", "dt")) seccion <- texto
    if (nchar(texto) < 22L && !etiqueta %in% c("h1", "h2", "h3", "h4", "dt")) next
    salida[[length(salida) + 1L]] <- list(texto = texto, seccion = seccion, etiqueta = etiqueta)
  }
  if (!length(salida)) return(list())
  claves <- vapply(salida, function(x) normalizar_texto(x$texto), character(1))
  salida[!duplicated(claves)]
}

extraer_enlaces_publicacion <- function(documento, base) {
  copia <- xml2::xml_unserialize(xml2::xml_serialize(documento, NULL))
  ruido <- xml2::xml_find_all(copia, "//script | //style | //noscript | //nav | //footer | //header | //form | //aside")
  if (length(ruido)) xml2::xml_remove(ruido)
  contenedor <- xml2::xml_find_first(copia, "//main | //article | //*[@role='main']")
  if (inherits(contenedor, "xml_missing")) contenedor <- xml2::xml_find_first(copia, "//body")
  nodos <- xml2::xml_find_all(contenedor, ".//a[@href]")
  salida <- lapply(nodos, function(nodo) {
    texto <- limpiar_texto(xml2::xml_text(nodo), 260L)
    enlace <- url_absoluta(xml2::xml_attr(nodo, "href"), base)
    if (nchar(texto) < 5L || !url_https_valida(enlace) || !mismo_dominio(enlace, base)) return(NULL)
    list(texto = texto, url = sub("#.*$", "", enlace))
  })
  salida <- Filter(Negate(is.null), salida)
  if (!length(salida)) return(list())
  claves <- vapply(salida, function(x) x$url, character(1))
  head(salida[!duplicated(claves)], 60L)
}

detectar_barrera <- function(texto, documento) {
  plano <- normalizar_texto(texto)
  if (grepl("captcha|verify you are human|prove you are human|cloudflare challenge|access denied|acceso denegado|solicitud bloqueada", plano)) return("bloqueada_por_el_portal")
  if (grepl("login required|sign in to view|log in to continue|inicia sesion para ver|inicia sesion para continuar", plano)) return("requiere_autenticacion")
  if (grepl("javascript is required|enable javascript|please enable javascript|activa javascript|habilita javascript", plano)) return("requiere_javascript")
  if (!is.null(documento)) {
    contrasena <- tryCatch(xml2::xml_find_first(documento, "//input[translate(@type,'PASSWORD','password')='password']"), error = function(e) NULL)
    if (!is.null(contrasena) && !inherits(contrasena, "xml_missing")) return("requiere_autenticacion")
    nodos_app <- tryCatch(xml2::xml_find_all(documento, "//*[@id='root' or @id='app' or @id='__next' or @id='__nuxt']"), error = function(e) list())
    scripts <- tryCatch(xml2::xml_find_all(documento, "//script[@src]"), error = function(e) list())
    if (nchar(plano) < 60L && length(nodos_app) && length(scripts)) return("requiere_javascript")
  }
  ""
}

extraer_productos <- function(documento, fuente, pagina) {
  nodos <- xml2::xml_find_all(documento, "//*[@itemtype and contains(@itemtype,'Product')] | //script[contains(translate(@type,'JSONLD','jsonld'),'ld+json')]")
  salida <- list()
  for (nodo in nodos) {
    contenido <- if (identical(xml2::xml_name(nodo), "script")) {
      tryCatch(jsonlite::fromJSON(xml2::xml_text(nodo), simplifyVector = FALSE), error = function(e) NULL)
    } else {
      list(
        "@type" = "Product",
        name = xml2::xml_text(xml2::xml_find_first(nodo, ".//*[@itemprop='name']")),
        offers = list(
          price = xml2::xml_attr(xml2::xml_find_first(nodo, ".//*[@itemprop='price']"), "content"),
          priceCurrency = xml2::xml_attr(xml2::xml_find_first(nodo, ".//*[@itemprop='priceCurrency']"), "content")
        )
      )
    }
    visitar <- function(valor) {
      if (!is.list(valor)) return(invisible(NULL))
      tipos <- tolower(as.character(unlist(valor[["@type"]] %||% "", use.names = FALSE)))
      if ("product" %in% tipos) {
        oferta <- valor$offers %||% list()
        if (is.list(oferta) && length(oferta) && is.list(oferta[[1L]])) oferta <- oferta[[1L]]
        precio <- suppressWarnings(as.numeric(as.character(oferta$price %||% valor$price %||% NA)))
        producto <- limpiar_texto(valor$name %||% "", 180L)
        if (nzchar(producto) && length(precio) == 1L && is.finite(precio) && precio > 0) {
          salida[[length(salida) + 1L]] <<- list(
            producto = producto,
            precio = precio,
            moneda = as.character(oferta$priceCurrency %||% valor$priceCurrency %||% ""),
            unidad = limpiar_texto(valor$unitText %||% "", 80L),
            ciudad = as.character(fuente$ciudad %||% ""),
            departamento = as.character(fuente$departamento %||% ""),
            observado_en = as.character(Sys.Date()),
            fuente_id = as.character(fuente$id),
            fuente_nombre = as.character(fuente$nombre %||% ""),
            fuente_url = pagina,
            estado = "observado"
          )
        }
      }
      for (hijo in valor) if (is.list(hijo)) visitar(hijo)
      invisible(NULL)
    }
    visitar(contenido)
  }
  salida
}

extraer_imagen_publicacion <- function(documento, pagina) {
  metadatos <- xml2::xml_find_all(documento, "//meta[@property='og:image' or @name='twitter:image' or @name='twitter:image:src']")
  candidatas_meta <- vapply(metadatos, function(nodo) texto_seguro(xml2::xml_attr(nodo, "content")), character(1))
  imagenes <- xml2::xml_find_all(documento, "//main//img | //article//img")
  candidatas_html <- vapply(imagenes, function(nodo) {
    alternativo <- normalizar_texto(xml2::xml_attr(nodo, "alt") %||% "")
    ancho <- suppressWarnings(as.numeric(xml2::xml_attr(nodo, "width")))
    imagen_pequena <- length(ancho) == 1L && !is.na(ancho) && is.finite(ancho) && ancho < 140
    if (grepl("logo|escudo|avatar|icono", alternativo) || imagen_pequena) return("")
    origen <- texto_seguro(xml2::xml_attr(nodo, "src"))
    if (!nzchar(origen)) origen <- texto_seguro(xml2::xml_attr(nodo, "data-src"))
    origen
  }, character(1))
  for (candidata in c(candidatas_meta, candidatas_html)) {
    imagen <- url_absoluta(candidata, pagina)
    if (nzchar(imagen) && url_https_valida(imagen)) return(imagen)
  }
  ""
}

extraer_oportunidad <- function(documento, fuente, pagina, texto_enlace = "") {
  titulo <- titulo_pagina(documento)
  cuerpo <- texto_pagina(documento)
  if (nchar(cuerpo) < 100L || !nzchar(titulo)) return(NULL)
  categoria <- as.character(fuente$categoria %||% "convocatorias")
  plano <- normalizar_texto(paste(titulo, texto_enlace, cuerpo))
  if (grepl("captcha|access denied|acceso denegado|inicia sesion", plano)) return(NULL)
  if (!es_texto_util(titulo, cuerpo)) return(NULL)
  fecha_limite <- extraer_fecha_limite(cuerpo)
  senal <- grepl("plazo|presupuesto|cuce|requisitos|postul|pliego|terminos de referencia|remuneracion|objeto de (la )?contratacion|monto|vacante|inscripcion|cierre", plano)
  if (!nzchar(fecha_limite) && !senal) return(NULL)
  url_canonica <- sub("#.*$", "", pagina)
  hash <- digest::digest(paste(normalizar_texto(titulo), substr(cuerpo, 1L, 1800L)), algo = "sha256")
  list(
    id = digest::digest(url_canonica, algo = "sha256"),
    categoria = categoria,
    titulo = titulo,
    imagen_url = extraer_imagen_publicacion(documento, pagina),
    entidad = as.character(fuente$nombre %||% "Fuente institucional"),
    descripcion = substr(cuerpo, 1L, 1100L),
    requisitos = "",
    departamento = as.character(fuente$departamento %||% ""),
    fecha_publicacion = "",
    fecha_limite = fecha_limite,
    fecha_limite_inferida = nzchar(fecha_limite),
    extraido_en = as.character(Sys.time()),
    verificado_en = as.character(Sys.time()),
    estado = if (esta_vencida(fecha_limite)) "vencida" else "abierta",
    url = url_canonica,
    fuente_id = as.character(fuente$id),
    fuente_nombre = as.character(fuente$nombre %||% "Fuente institucional"),
    fuente_url = as.character(fuente$url),
    fuente_oficial = isTRUE(fuente$oficial %||% FALSE),
    confianza_extraccion = "requiere_revision",
    hash_contenido = hash
  )
}

parsear_fecha_publicada <- function(texto) {
  valor <- limpiar_texto(texto, 120L)
  if (!nzchar(valor)) return("")
  fecha_iso <- fecha_segura(valor)
  if (length(fecha_iso) == 1L && !is.na(fecha_iso)) return(as.character(fecha_iso))
  hora <- hora_publicada(valor)
  if (length(hora) != 1L || is.na(hora)) return("")
  as.character(as.Date(hora, tz = "UTC"))
}

crear_oportunidad_fuente <- function(titulo, descripcion, url, fuente, publicada = "", limite = "", entidad = "", imagen_url = "", limite_inferido = FALSE) {
  titulo <- limpiar_texto(titulo, 240L)
  descripcion <- limpiar_texto(descripcion, 1100L)
  if (!nzchar(titulo) || !url_https_valida(url) || !mismo_dominio(url, fuente$url)) return(NULL)
  if (!es_texto_util(titulo, descripcion)) return(NULL)
  if (!nzchar(limite)) {
    limite <- extraer_fecha_limite(descripcion)
    limite_inferido <- nzchar(limite)
  }
  fecha_publicacion <- parsear_fecha_publicada(publicada)
  cuerpo_hash <- digest::digest(paste(normalizar_texto(titulo), normalizar_texto(descripcion)), algo = "sha256")
  list(
    id = digest::digest(sub("#.*$", "", url), algo = "sha256"),
    categoria = as.character(fuente$categoria %||% "convocatorias"),
    titulo = titulo,
    imagen_url = url_absoluta(imagen_url, url),
    entidad = limpiar_texto(entidad, 180L),
    descripcion = descripcion,
    requisitos = "",
    departamento = as.character(fuente$departamento %||% ""),
    fecha_publicacion = fecha_publicacion,
    fecha_limite = limite,
    fecha_limite_inferida = isTRUE(limite_inferido) && nzchar(limite),
    extraido_en = as.character(Sys.time()),
    verificado_en = as.character(Sys.time()),
    estado = if (esta_vencida(limite)) "vencida" else "abierta",
    url = sub("#.*$", "", url),
    fuente_id = as.character(fuente$id),
    fuente_nombre = as.character(fuente$nombre %||% "Fuente institucional"),
    fuente_url = as.character(fuente$url),
    fuente_oficial = isTRUE(fuente$oficial %||% FALSE),
    confianza_extraccion = "requiere_revision",
    hash_contenido = cuerpo_hash
  )
}

valor_de <- function(registro, nombres) {
  for (nombre in nombres) {
    valor <- registro[[nombre]]
    if (!is.null(valor) && length(valor) && !is.list(valor) && !all(is.na(valor))) {
      texto <- limpiar_texto(valor, 12000L)
      if (nzchar(texto)) return(texto)
    }
  }
  ""
}

oportunidades_de_feed <- function(documento, base, fuente) {
  entradas <- xml2::xml_find_all(documento, "//*[local-name()='item' or local-name()='entry']")
  resultado <- list()
  for (entrada in entradas) {
    titulo <- limpiar_texto(xml2::xml_text(xml2::xml_find_first(entrada, "./*[local-name()='title']")), 240L)
    nodo_enlace <- xml2::xml_find_first(entrada, "./*[local-name()='link']")
    enlace <- xml2::xml_attr(nodo_enlace, "href")
    if (is.na(enlace) || !nzchar(enlace)) enlace <- xml2::xml_text(nodo_enlace)
    enlace <- url_absoluta(enlace, base)
    descripcion <- limpiar_texto(xml2::xml_text(xml2::xml_find_first(
      entrada,
      "./*[local-name()='description' or local-name()='summary' or local-name()='content' or local-name()='encoded']"
    )), 1100L)
    publicada <- limpiar_texto(xml2::xml_text(xml2::xml_find_first(
      entrada,
      "./*[local-name()='pubDate' or local-name()='published' or local-name()='updated' or local-name()='date']"
    )), 120L)
    nodo_imagen <- xml2::xml_find_first(entrada, ".//*[local-name()='thumbnail' or local-name()='content' or local-name()='enclosure']")
    imagen_feed <- texto_seguro(xml2::xml_attr(nodo_imagen, "url"))
    oportunidad <- crear_oportunidad_fuente(titulo, descripcion, enlace, fuente, publicada, imagen_url = imagen_feed)
    if (!is.null(oportunidad)) resultado[[length(resultado) + 1L]] <- oportunidad
  }
  resultado
}

oportunidades_de_json <- function(texto, fuente) {
  datos <- tryCatch(jsonlite::fromJSON(texto, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(datos)) return(list())
  registros <- datos$opportunities %||% datos$oportunidades %||% datos$items %||% datos$results %||% datos$data %||% list()
  if (is.list(registros) && !is.null(registros$title %||% registros$titulo)) registros <- list(registros)
  resultado <- list()
  for (registro in registros) {
    if (!is.list(registro)) next
    enlace <- url_absoluta(valor_de(registro, c("url", "link", "enlace")), fuente$url)
    limite_bruto <- valor_de(registro, c("fecha_limite", "deadline", "validThrough", "cierre"))
    fecha_limite <- parsear_fecha_publicada(limite_bruto)
    inferido <- FALSE
    if (!nzchar(fecha_limite)) {
      fecha_limite <- extraer_fecha_limite(paste("fecha limite", limite_bruto))
      inferido <- nzchar(fecha_limite)
    }
    oportunidad <- crear_oportunidad_fuente(
      valor_de(registro, c("titulo", "título", "title", "name", "nombre")),
      valor_de(registro, c("descripcion", "description", "summary", "resumen")),
      enlace,
      fuente,
      publicada = valor_de(registro, c("fecha_publicacion", "published_at", "datePublished", "fecha")),
      limite = fecha_limite,
      entidad = valor_de(registro, c("entidad", "organization", "organizacion", "company")),
      imagen_url = valor_de(registro, c("imagen_url", "imagen", "image_url", "image", "thumbnail")),
      limite_inferido = inferido
    )
    if (!is.null(oportunidad)) resultado[[length(resultado) + 1L]] <- oportunidad
  }
  resultado
}

oportunidades_de_csv <- function(texto, fuente) {
  tabla <- tryCatch(utils::read.csv(text = texto, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  if (is.null(tabla) || !nrow(tabla)) return(list())
  resultado <- list()
  for (indice in seq_len(nrow(tabla))) {
    registro <- as.list(tabla[indice, , drop = FALSE])
    nombres <- vapply(names(registro), normalizar_texto, character(1))
    names(registro) <- nombres
    enlace <- url_absoluta(valor_de(registro, c("url", "link", "enlace")), fuente$url)
    limite_bruto <- valor_de(registro, c("fecha limite", "deadline", "validthrough", "cierre"))
    fecha_limite <- parsear_fecha_publicada(limite_bruto)
    inferido <- FALSE
    if (!nzchar(fecha_limite)) {
      fecha_limite <- extraer_fecha_limite(paste("fecha limite", limite_bruto))
      inferido <- nzchar(fecha_limite)
    }
    oportunidad <- crear_oportunidad_fuente(
      valor_de(registro, c("titulo", "title", "name", "nombre")),
      valor_de(registro, c("descripcion", "description", "summary", "resumen")),
      enlace,
      fuente,
      publicada = valor_de(registro, c("fecha publicacion", "published at", "datepublished", "fecha")),
      limite = fecha_limite,
      entidad = valor_de(registro, c("entidad", "organization", "organizacion", "company")),
      imagen_url = valor_de(registro, c("imagen url", "imagen", "image url", "image", "thumbnail")),
      limite_inferido = inferido
    )
    if (!is.null(oportunidad)) resultado[[length(resultado) + 1L]] <- oportunidad
  }
  resultado
}

precios_de_registros <- function(registros, fuente) {
  salida <- list()
  for (registro in registros) {
    if (!is.list(registro)) next
    precio_texto <- valor_de(registro, c("precio", "price", "valor"))
    precio <- suppressWarnings(as.numeric(precio_texto))
    producto <- valor_de(registro, c("producto", "product", "articulo", "item", "nombre"))
    if (!nzchar(producto) || length(precio) != 1L || !is.finite(precio) || precio <= 0) next
    ciudad <- valor_de(registro, c("ciudad", "city"))
    departamento <- valor_de(registro, c("departamento", "department"))
    observado <- parsear_fecha_publicada(valor_de(registro, c("observado_en", "observed_at", "fecha")))
    enlace <- url_absoluta(valor_de(registro, c("url", "link")), fuente$url)
    salida[[length(salida) + 1L]] <- list(
      producto = producto,
      precio = precio,
      moneda = valor_de(registro, c("moneda", "currency")),
      unidad = valor_de(registro, c("unidad", "unit")),
      ciudad = if (nzchar(ciudad)) ciudad else as.character(fuente$ciudad %||% ""),
      departamento = if (nzchar(departamento)) departamento else as.character(fuente$departamento %||% ""),
      observado_en = if (nzchar(observado)) observado else as.character(Sys.Date()),
      fuente_id = as.character(fuente$id),
      fuente_nombre = as.character(fuente$nombre %||% ""),
      fuente_url = if (nzchar(enlace)) enlace else as.character(fuente$url),
      estado = "observado"
    )
  }
  salida
}

precios_de_json <- function(texto, fuente) {
  datos <- tryCatch(jsonlite::fromJSON(texto, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(datos)) return(list())
  registros <- datos$precios %||% datos$prices %||% datos$items %||% datos$data %||% list()
  if (is.list(registros) && !is.null(registros$precio %||% registros$price)) registros <- list(registros)
  precios_de_registros(registros, fuente)
}

precios_de_csv <- function(texto, fuente) {
  tabla <- tryCatch(utils::read.csv(text = texto, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  if (is.null(tabla) || !nrow(tabla)) return(list())
  registros <- lapply(seq_len(nrow(tabla)), function(indice) {
    fila <- as.list(tabla[indice, , drop = FALSE])
    names(fila) <- vapply(names(fila), normalizar_texto, character(1))
    fila
  })
  precios_de_registros(registros, fuente)
}

descubrir_feeds <- function(documento, pagina) {
  nodos <- xml2::xml_find_all(documento, "//link[@href and (contains(translate(@type,'RSSATOM','rssatom'),'rss') or contains(translate(@type,'RSSATOM','rssatom'),'atom'))]")
  hrefs <- xml2::xml_attr(nodos, "href")
  feeds <- vapply(hrefs, url_absoluta, character(1), base = pagina)
  unique(feeds[vapply(feeds, function(feed) nzchar(feed) && mismo_dominio(feed, pagina), logical(1))])
}

oportunidades_de_tabla <- function(documento, pagina, fuente) {
  filas <- xml2::xml_find_all(documento, "//table//tr[td]")
  if (!length(filas)) return(list())
  patron <- patrones_categoria[[as.character(fuente$categoria)]] %||% "convocatoria|oportunidad"
  resultado <- list()

  for (fila in filas) {
    celdas <- xml2::xml_find_all(fila, "./th|./td")
    textos <- vapply(celdas, function(celda) limpiar_texto(xml2::xml_text(celda), 1800L), character(1))
    texto_fila <- limpiar_texto(textos, 5000L)
    plano <- normalizar_texto(texto_fila)
    if (length(celdas) < 2L || nchar(texto_fila) < 25L || !grepl(patron, plano, perl = TRUE)) next

    nodos_enlace <- xml2::xml_find_all(fila, ".//a[@href]")
    hrefs <- xml2::xml_attr(nodos_enlace, "href")
    enlaces <- vapply(hrefs, url_absoluta, character(1), base = pagina)
    enlaces <- enlaces[vapply(enlaces, function(enlace) nzchar(enlace) && mismo_dominio(enlace, pagina), logical(1))]
    if (!length(enlaces)) next

    textos_normalizados <- vapply(textos, normalizar_texto, character(1))
    genericas <- grepl("^(n[roº°.]?|estado|descargar|habilitados?|convocatoria|ver|detalle)$", textos_normalizados)
    etiquetas_tipo <- grepl("^(bienes|servicios|obras|consultoria|consultores?|contratacion(es)?( menor| directa| simple)*|licitacion( publica)?|en presentacion.*|abierta|cerrada|vigente|publicada)$", textos_normalizados)
    candidatos_titulo <- textos[!genericas & !etiquetas_tipo & nchar(textos) > 8L & nchar(textos) <= 280L & !grepl("^[0-9 ./-]+$", textos)]
    titulo <- if (length(candidatos_titulo)) candidatos_titulo[which.max(nchar(candidatos_titulo))] else ""
    titulo <- sub("^[0-9]{6,}\\s+", "", titulo)
    if (!nzchar(titulo)) next

    limite <- extraer_fecha_limite(texto_fila)
    oportunidad <- crear_oportunidad_fuente(titulo, texto_fila, enlaces[1L], fuente, limite = limite, limite_inferido = nzchar(limite))
    if (is.null(oportunidad)) next
    if (grepl("proceso concluido|convocatoria cerrada|plazo vencido|no vigente", plano)) {
      oportunidad$estado <- "cerrada"
    }
    resultado[[length(resultado) + 1L]] <- oportunidad
  }
  resultado
}

oportunidades_de_tarjetas <- function(documento, pagina, fuente) {
  candidatos <- xml2::xml_find_all(documento, paste0(
    "//article[not(ancestor::nav or ancestor::header or ancestor::footer or ancestor::aside)] | ",
    "//li[.//a[@href]][not(ancestor::nav or ancestor::header or ancestor::footer or ancestor::aside)] | ",
    "//div[contains(@class,'card') or contains(@class,'item') or contains(@class,'job') or contains(@class,'oferta') or ",
    "contains(@class,'licit') or contains(@class,'result') or contains(@class,'listing') or contains(@class,'post') or contains(@class,'row-')]",
    "[not(ancestor::nav or ancestor::header or ancestor::footer or ancestor::aside)]"
  ))
  if (!length(candidatos)) return(list())
  es_lista <- isTRUE(fuente$lista %||% FALSE)
  patron <- patrones_categoria[[as.character(fuente$categoria)]] %||% "convocatoria|oportunidad"
  vistos <- character(); resultado <- list()
  for (nodo in candidatos) {
    enlaces_nodo <- xml2::xml_find_all(nodo, ".//a[@href]")
    if (length(enlaces_nodo) < 1L || length(enlaces_nodo) > 4L) next
    texto <- limpiar_texto(xml2::xml_text(nodo), 1600L)
    if (nchar(texto) < 40L || nchar(texto) > 1200L) next
    if (!es_lista && !grepl(patron, normalizar_texto(texto), perl = TRUE)) next
    titulo <- ""
    encabezado <- xml2::xml_find_first(nodo, ".//h1 | .//h2 | .//h3 | .//h4 | .//h5 | .//*[contains(@class,'title') or contains(@class,'titulo')]")
    if (!inherits(encabezado, "xml_missing")) titulo <- limpiar_texto(xml2::xml_text(encabezado), 240L)
    hrefs <- xml2::xml_attr(enlaces_nodo, "href")
    textos_enlace <- vapply(enlaces_nodo, function(a) limpiar_texto(xml2::xml_text(a), 240L), character(1))
    absolutos <- vapply(hrefs, url_absoluta, character(1), base = pagina)
    validos <- which(nzchar(absolutos) & vapply(absolutos, function(u) nzchar(u) && mismo_dominio(u, pagina), logical(1)) &
                       !grepl("\\.(jpg|jpeg|png|gif|svg|css|js)(\\?|$)", tolower(absolutos)))
    if (!length(validos)) next
    if (!nzchar(titulo)) {
      largos <- validos[nchar(textos_enlace[validos]) >= 12L]
      titulo <- if (length(largos)) textos_enlace[largos[which.max(nchar(textos_enlace[largos]))]] else ""
    }
    if (!nzchar(titulo)) next
    coincide <- validos[normalizar_texto(textos_enlace[validos]) == normalizar_texto(titulo)]
    destino <- sub("#.*$", "", absolutos[if (length(coincide)) coincide[1L] else validos[1L]])
    if (identical(sub("/$", "", destino), sub("/$", "", sub("#.*$", "", pagina))) || destino %in% vistos) next
    oportunidad <- crear_oportunidad_fuente(titulo, texto, destino, fuente, entidad = as.character(fuente$nombre %||% ""))
    if (is.null(oportunidad)) next
    vistos <- c(vistos, destino)
    resultado[[length(resultado) + 1L]] <- oportunidad
  }
  resultado
}

leer_detalle <- function(url, reglas, fuente, texto_enlace = "") {
  categoria <- as.character(fuente$categoria %||% fuente$category %||% "convocatorias")
  if (!mismo_dominio(url, fuente$url) || !permiso_url(url, reglas)) return(list(omitida = TRUE, motivo = "fuera_de_alcance_o_bloqueada"))
  respuesta <- obtener(url)
  codigo <- codigo_respuesta(respuesta)
  if (is.null(respuesta) || codigo < 200L || codigo >= 400L) return(list(omitida = TRUE, motivo = paste0("http_", codigo)))
  final <- respuesta$url %||% url
  if (!mismo_dominio(url, final)) return(list(omitida = TRUE, motivo = "redireccion_a_otro_dominio"))
  documento <- tryCatch(xml2::read_html(texto_respuesta(respuesta)), error = function(e) NULL)
  if (is.null(documento)) return(list(omitida = TRUE, motivo = "html_no_interpretable"))
  cuerpo <- texto_pagina(documento)
  barrera <- detectar_barrera(cuerpo, documento)
  if (nzchar(barrera)) return(list(omitida = TRUE, motivo = barrera))
  lista_precios <- if (identical(categoria, "precios")) extraer_productos(documento, fuente, url) else list()
  list(
    omitida = FALSE,
    oportunidad = extraer_oportunidad(documento, fuente, url, texto_enlace),
    oportunidades_tabla = oportunidades_de_tabla(documento, url, fuente),
    precios = lista_precios,
    cuerpo = cuerpo,
    bloques = extraer_bloques_publicacion(documento),
    enlaces = extraer_enlaces_publicacion(documento, final),
    url_final = as.character(final)
  )
}

extraer_detalle_publicacion <- function(url, fuente, consulta = "", titulo_objetivo = "") {
  if (!url_https_valida(url) || !mismo_dominio(url, fuente$url)) {
    return(list(estado = "fuera_de_alcance"))
  }
  reglas <- revisar_robots(url)
  if (!isTRUE(reglas$permitido)) return(list(estado = "no_consultable", motivo = reglas$estado %||% "reglas_no_disponibles"))
  lectura <- leer_detalle(url, reglas, fuente)
  if (isTRUE(lectura$omitida)) return(list(estado = "no_consultable", motivo = lectura$motivo %||% "sin_respuesta"))
  titulo_norm <- normalizar_texto(titulo_objetivo)
  if (nzchar(titulo_norm) && length(lectura$enlaces)) {
    palabras_objetivo <- unique(strsplit(titulo_norm, " ")[[1L]])
    candidatas <- Filter(function(x) !identical(x$url, lectura$url_final), lectura$enlaces)
    solapamiento <- vapply(candidatas, function(x) {
      palabras <- unique(strsplit(normalizar_texto(x$texto), " ")[[1L]])
      length(intersect(palabras_objetivo, palabras)) / max(1L, length(palabras_objetivo))
    }, numeric(1))
    if (length(solapamiento) && max(solapamiento) >= 0.6) {
      candidata <- candidatas[[which.max(solapamiento)]]
      reglas_candidata <- revisar_robots(candidata$url)
      if (isTRUE(reglas_candidata$permitido)) {
        vinculada <- leer_detalle(candidata$url, reglas_candidata, fuente, candidata$texto)
        if (!isTRUE(vinculada$omitida) && length(vinculada$bloques) >= 2L) lectura <- vinculada
      }
    }
  }
  bloques <- lectura$bloques %||% list()
  if (!length(bloques)) return(list(estado = "sin_texto", url = lectura$url_final %||% url))

  q <- terminos_consulta(consulta)
  texto_bloques <- vapply(bloques, function(x) normalizar_texto(paste(x$seccion, x$texto)), character(1))
  etiquetas <- vapply(bloques, function(x) texto_seguro(x$seccion), character(1))
  score <- vapply(seq_along(bloques), function(i) {
    t <- texto_bloques[i]
    consulta_score <- if (length(q)) sum(vapply(q, function(p) coincide_termino(p, t), logical(1))) else 0
    tema_score <- sum(grepl(c("requisit|document|perfil|formacion|experienc", "fecha limite|plazo|cierre|postulacion|vence", "ubicacion|lugar de trabajo|ciudad|departamento|modalidad", "salario|sueldo|haber|remuneracion|bolivianos", "postular|inscripcion|presentar|enviar|correo|contacto"), t))
    seccion_score <- if (nzchar(etiquetas[i]) && grepl("requisit|plazo|cronograma|postul|ubicacion|contacto|remuneracion|perfil", normalizar_texto(etiquetas[i]))) 4 else 0
    consulta_score + tema_score * 2 + seccion_score + if (bloques[[i]]$etiqueta %in% c("h2", "h3", "h4")) 1 else 0
  }, numeric(1))
  utiles <- which(vapply(bloques, function(x) nchar(x$texto) >= 35L, logical(1)) & score > 0)
  orden <- utiles[order(-score[utiles], seq_along(utiles))]
  extractos <- head(lapply(orden, function(i) list(seccion = etiquetas[i], texto = bloques[[i]]$texto)), 8L)
  campo <- function(patron) {
    indices <- which(grepl(patron, paste(etiquetas, texto_bloques), ignore.case = TRUE))
    valores <- vapply(indices, function(i) bloques[[i]]$texto, character(1))
    valores <- valores[nchar(valores) >= 25L]
    unique(head(valores, 4L))
  }
  plazo <- extraer_fecha_limite(lectura$cuerpo)
  list(
    estado = "ok", titulo = if (!is.null(lectura$oportunidad)) texto_seguro(lectura$oportunidad$titulo) else "",
    url = lectura$url_final %||% url, fuente = texto_seguro(fuente$nombre, "Fuente pública"),
    fecha_limite = plazo,
    campos = list(
      requisitos = campo("requisit|document|perfil|formacion|experienc|condiciones"),
      ubicacion = campo("ubicacion|lugar de trabajo|ciudad|departamento|modalidad"),
      postulacion = campo("postular|inscripcion|presentar|enviar|correo|contacto|cronograma"),
      remuneracion = campo("salario|sueldo|haber|remuneracion|bolivianos")
    ),
    extractos = extractos, consultado_en = as.character(Sys.time())
  )
}

recopilar_fuente <- function(fuente, publicar = function(oportunidades = list(), precios = list()) invisible(NULL)) {
  url <- as.character(fuente$url)
  categoria <- as.character(fuente$categoria)
  metodo <- tolower(as.character(fuente$metodo %||% "automatico"))
  registrar("Fuente: ", fuente$nombre %||% url)
  if (metodo %in% c("navegador", "js")) {
    return(list(id = fuente$id, url = url, estado = "omitida", motivo = "requiere_javascript (portal dinámico: necesita navegador o su API)", oportunidades = list(), precios = list(), revisadas = 0L))
  }
  reglas <- revisar_robots(url)
  if (!isTRUE(reglas$permitido)) {
    return(list(id = fuente$id, url = url, estado = "omitida", motivo = paste("robots.txt", reglas$estado), oportunidades = list(), precios = list(), revisadas = 0L))
  }

  respuesta <- obtener(url, intento = if (isTRUE(reglas$sin_respuesta)) 3L else 1L)
  codigo <- codigo_respuesta(respuesta)
  if (is.null(respuesta) || codigo < 200L || codigo >= 400L) {
    return(list(id = fuente$id, url = url, estado = "no_disponible", motivo = paste("HTTP", codigo), oportunidades = list(), precios = list(), revisadas = 0L))
  }
  if (!mismo_dominio(url, respuesta$url %||% url)) {
    return(list(id = fuente$id, url = url, estado = "redireccion_externa", motivo = "La fuente redirige a otro dominio.", oportunidades = list(), precios = list(), revisadas = 0L))
  }

  cabeceras <- httr::headers(respuesta)
  tipo_contenido <- tolower(cabeceras[["content-type"]] %||% "")
  ruta <- tolower(partes_url(url)$ruta)
  cuerpo_original <- texto_respuesta(respuesta)
  es_json <- metodo %in% c("json", "api") ||
    (metodo %in% c("automatico", "auto") && (grepl("json", tipo_contenido) || grepl("\\.json$", ruta)))
  es_csv <- metodo == "csv" ||
    (metodo %in% c("automatico", "auto") && (grepl("csv", tipo_contenido) || grepl("\\.csv$", ruta)))
  es_feed <- metodo %in% c("rss", "atom", "feed") ||
    (metodo %in% c("automatico", "auto") && (
      grepl("(rss|atom)\\+xml", tipo_contenido) ||
        grepl("^\\s*<(rss|feed)([[:space:]>])", cuerpo_original, ignore.case = TRUE)
    ))

  if (es_json || es_csv) {
    if (identical(categoria, "precios")) {
      precios <- if (es_json) precios_de_json(cuerpo_original, fuente) else precios_de_csv(cuerpo_original, fuente)
      publicar(precios = precios)
      return(list(id = fuente$id, url = url, estado = if (length(precios)) "exportacion_revisada" else "exportacion_sin_datos", motivo = "", oportunidades = list(), precios = precios, revisadas = 1L))
    }
    oportunidades <- if (es_json) oportunidades_de_json(cuerpo_original, fuente) else oportunidades_de_csv(cuerpo_original, fuente)
    publicar(oportunidades = oportunidades)
    return(list(id = fuente$id, url = url, estado = if (length(oportunidades)) "exportacion_revisada" else "exportacion_sin_datos", motivo = "", oportunidades = oportunidades, precios = list(), revisadas = 1L))
  }

  if (es_feed || metodo %in% c("rss", "atom", "feed")) {
    documento_feed <- tryCatch(xml2::read_xml(cuerpo_original), error = function(e) NULL)
    if (is.null(documento_feed)) {
      return(list(id = fuente$id, url = url, estado = "feed_no_interpretable", motivo = "No se pudo interpretar la lista pública de publicaciones.", oportunidades = list(), precios = list(), revisadas = 1L))
    }
    oportunidades <- oportunidades_de_feed(documento_feed, url, fuente)
    publicar(oportunidades = oportunidades)
    return(list(id = fuente$id, url = url, estado = if (length(oportunidades)) "feed_revisado" else "feed_sin_publicaciones", motivo = "", oportunidades = oportunidades, precios = list(), revisadas = 1L))
  }

  if (metodo %in% c("mapa", "mapa_sitio", "sitemap")) {
    mapa <- tryCatch(xml2::read_xml(cuerpo_original), error = function(e) NULL)
    if (is.null(mapa)) {
      return(list(id = fuente$id, url = url, estado = "mapa_no_interpretable", motivo = "No se pudo interpretar el mapa del sitio.", oportunidades = list(), precios = list(), revisadas = 1L))
    }
    ubicaciones <- xml2::xml_text(xml2::xml_find_all(mapa, "//*[local-name()='loc']"))
    enlaces <- vapply(ubicaciones, url_absoluta, character(1), base = url)
    enlaces <- unique(enlaces[vapply(enlaces, function(enlace) {
      nzchar(enlace) && mismo_dominio(enlace, url) && es_enlace_relevante(enlace, enlace, categoria) && permiso_url(enlace, reglas)
    }, logical(1))])
    oportunidades <- list()
    for (enlace in head(enlaces, PAGINAS_POR_FUENTE)) {
      detalle <- tryCatch(leer_detalle(enlace, reglas, fuente), error = function(e) list(omitida = TRUE))
      if (isTRUE(detalle$omitida)) next
      hallazgos <- c(if (!is.null(detalle$oportunidad)) list(detalle$oportunidad), detalle$oportunidades_tabla)
      if (length(hallazgos)) {
        oportunidades <- c(oportunidades, hallazgos)
        publicar(oportunidades = hallazgos)
      }
    }
    return(list(id = fuente$id, url = url, estado = if (length(oportunidades)) "mapa_revisado" else "mapa_sin_coincidencias", motivo = "", oportunidades = oportunidades, precios = list(), revisadas = min(length(enlaces), PAGINAS_POR_FUENTE)))
  }

  documento <- tryCatch(xml2::read_html(cuerpo_original), error = function(e) NULL)
  if (is.null(documento)) {
    return(list(id = fuente$id, url = url, estado = "html_no_interpretable", motivo = "No se pudo interpretar la pagina como HTML.", oportunidades = list(), precios = list(), revisadas = 0L))
  }
  cuerpo <- texto_pagina(documento)
  barrera <- detectar_barrera(cuerpo, documento)
  if (nzchar(barrera)) {
    return(list(id = fuente$id, url = url, estado = "omitida", motivo = barrera, oportunidades = list(), precios = list(), revisadas = 0L))
  }

  oportunidades <- oportunidades_de_tabla(documento, url, fuente)
  if (length(oportunidades) < 3L) {
    tarjetas <- tryCatch(oportunidades_de_tarjetas(documento, url, fuente), error = function(e) list())
    if (length(tarjetas) >= 3L) oportunidades <- c(oportunidades, tarjetas)
  }
  lista_completa <- isTRUE(fuente$lista %||% FALSE) && length(oportunidades) >= 5L
  precios <- if (identical(categoria, "precios")) extraer_productos(documento, fuente, url) else list()
  publicar(oportunidades, precios)
  if (identical(categoria, "precios")) {
    return(list(id = fuente$id, url = url, estado = if (length(precios)) "revisada" else "sin_datos_estructurados", motivo = "", oportunidades = list(), precios = precios, revisadas = 1L))
  }

  enlaces <- if (lista_completa) character() else head(enlaces_html(documento, url, categoria), PAGINAS_POR_FUENTE)
  revisadas <- 1L

  if (metodo %in% c("automatico", "auto")) {
    for (feed_url in head(descubrir_feeds(documento, url), 2L)) {
      if (!permiso_url(feed_url, reglas)) next
      respuesta_feed <- obtener(feed_url, "application/rss+xml,application/atom+xml,application/xml,text/xml,*/*")
      if (is.null(respuesta_feed) || codigo_respuesta(respuesta_feed) < 200L || codigo_respuesta(respuesta_feed) >= 300L) next
      documento_feed <- tryCatch(xml2::read_xml(texto_respuesta(respuesta_feed)), error = function(e) NULL)
      if (!is.null(documento_feed)) {
        hallazgos <- oportunidades_de_feed(documento_feed, feed_url, fuente)
        oportunidades <- c(oportunidades, hallazgos)
        publicar(oportunidades = hallazgos)
      }
      revisadas <- revisadas + 1L
    }
  }

  if (!lista_completa && length(enlaces) < min(3L, PAGINAS_POR_FUENTE)) {
    enlaces <- unique(c(enlaces, enlaces_mapa(url, reglas, categoria)))
  }
  enlaces <- head(enlaces, PAGINAS_POR_FUENTE)

  for (enlace in enlaces) {
    if (!permiso_url(enlace, reglas)) next
    detalle <- tryCatch(leer_detalle(enlace, reglas, fuente), error = function(e) {
      list(omitida = TRUE, motivo = conditionMessage(e))
    })
    revisadas <- revisadas + 1L
    if (isTRUE(detalle$omitida)) next
    hallazgos <- c(if (!is.null(detalle$oportunidad)) list(detalle$oportunidad), detalle$oportunidades_tabla)
    oportunidades <- c(oportunidades, hallazgos)
    precios <- c(precios, detalle$precios)
    if (length(hallazgos) || length(detalle$precios)) publicar(hallazgos, detalle$precios)
  }

  list(
    id = fuente$id,
    url = url,
    estado = if (length(oportunidades) || length(precios)) "revisada_con_datos" else "revisada_sin_datos",
    motivo = if (!length(enlaces) && !length(oportunidades)) "No se detectaron enlaces compatibles; no se generaron resultados." else "",
    oportunidades = oportunidades,
    precios = precios,
    revisadas = revisadas
  )
}

mezclar_oportunidades <- function(anteriores, nuevas) {
  por_clave <- list()
  for (item in c(anteriores, nuevas)) {
    if (!is.list(item)) next
    url <- as.character(item$url %||% "")
    if (!nzchar(url)) next
    clave <- clave_url(url)
    if (!is.null(por_clave[[clave]])) {
      previo <- por_clave[[clave]]
      for (campo in names(item)) {
        valor <- item[[campo]]
        if (!is.null(valor) && length(valor) && !(is.character(valor) && !nzchar(valor[[1L]]))) previo[[campo]] <- valor
      }
      por_clave[[clave]] <- previo
    } else {
      por_clave[[clave]] <- item
    }
  }
  unname(por_clave)
}

mezclar_precios <- function(anteriores, nuevos) {
  observaciones <- c(anteriores, nuevos)
  if (!length(observaciones)) return(list())
  claves <- vapply(observaciones, function(item) paste(item$fuente_id, item$fuente_url, item$producto, item$observado_en, item$precio, sep = "|"), character(1))
  unname(observaciones[!duplicated(claves)])
}

verificar_publicacion <- function(item, fuentes) {
  fuente <- Filter(function(x) identical(as.character(x$id), as.character(item$fuente_id)), fuentes)
  if (!length(fuente) || !url_https_valida(item$url %||% "")) return(list(estado = "por_verificar", confirmado = FALSE))
  fuente <- fuente[[1L]]
  reglas <- revisar_robots(item$url)
  if (!isTRUE(reglas$permitido) || !permiso_url(item$url, reglas)) return(list(estado = "por_verificar", confirmado = FALSE))
  respuesta <- obtener(item$url)
  codigo <- codigo_respuesta(respuesta)
  if (codigo %in% c(404L, 410L)) return(list(estado = "cerrada", confirmado = TRUE, motivo = paste("HTTP", codigo)))
  if (is.null(respuesta) || codigo < 200L || codigo >= 400L || !mismo_dominio(item$url, respuesta$url %||% item$url)) {
    return(list(estado = "por_verificar", confirmado = FALSE))
  }
  documento <- tryCatch(xml2::read_html(texto_respuesta(respuesta)), error = function(e) NULL)
  if (is.null(documento)) return(list(estado = "por_verificar", confirmado = FALSE))
  cuerpo <- texto_pagina(documento)
  if (nzchar(detectar_barrera(cuerpo, documento))) return(list(estado = "por_verificar", confirmado = FALSE))
  titulo <- normalizar_texto(titulo_pagina(documento))
  esperado <- normalizar_texto(item$titulo)
  coincide <- nzchar(titulo) && nzchar(esperado) && (grepl(esperado, titulo, fixed = TRUE) || grepl(titulo, esperado, fixed = TRUE))
  cerrado <- grepl("convocatoria cerrada|plazo vencido|ya no se aceptan postulaciones|proceso concluido|oferta concluida|proceso finalizado", normalizar_texto(cuerpo))
  if (coincide && cerrado) return(list(estado = "cerrada", confirmado = TRUE, motivo = "El portal informa el cierre de la publicacion."))
  if (coincide) return(list(estado = "abierta", confirmado = TRUE))
  list(estado = "por_verificar", confirmado = FALSE)
}

conservar_catalogo <- function(catalogo) {
  hoy <- Sys.Date()
  oportunidades <- lapply(catalogo$oportunidades %||% list(), function(item) {
    if (identical(item$categoria, "normativa")) return(item)
    verificado <- hora_publicada(as.character(item$verificado_en %||% item$extraido_en %||% ""))
    antiguedad_dias <- if (length(verificado) == 1L && !is.na(verificado)) {
      as.numeric(difftime(Sys.time(), verificado, units = "days"))
    } else Inf
    if (antiguedad_dias >= 7 && texto_seguro(item$estado) %in% c("abierta", "por_verificar")) {
      item$descripcion <- ""
      item$requisitos <- ""
      item$estado <- "por_verificar"
    }
    if (identical(texto_seguro(item$estado), "cerrada")) {
      marca <- fecha_segura(item$verificado_en %||% "")
      if (!is.na(marca) && marca < hoy - 7) return(NULL)
    }
    item
  })
  oportunidades <- Filter(Negate(is.null), oportunidades)
  precios <- Filter(function(item) {
    fecha <- fecha_segura(item$observado_en %||% "")
    !is.na(fecha) && fecha >= hoy - 365
  }, catalogo$observaciones_precios %||% list())
  oportunidades <- Filter(function(item) {
    identical(texto_seguro(item$categoria), "normativa") ||
      isTRUE(tryCatch(es_texto_util(texto_seguro(item$titulo), texto_seguro(item$descripcion)), error = function(e) TRUE))
  }, oportunidades)
  catalogo$oportunidades <- oportunidades
  catalogo$observaciones_precios <- precios
  catalogo
}

escanear_noticias_bloqueos <- function(archivo_fuentes = ARCHIVO_FUENTES, max_por_medio = 40L) {
  registro <- leer_json(archivo_fuentes, list())
  fuentes <- Filter(function(x) is.list(x) && isTRUE(x$habilitada), registro$fuentes_noticias %||% list())
  palabras <- "bloque|bloquo|\\bparos?\\b|movilizad|movilizacion(es)?"
  hallazgos <- list(); informes <- list()
  for (fuente in fuentes) {
    url <- texto_seguro(fuente$feed_url, fuente$url)
    reglas <- tryCatch(revisar_robots(url), error = function(e) list(permitido = FALSE, estado = "no_verificable"))
    if (!isTRUE(reglas$permitido)) {
      informes[[length(informes) + 1L]] <- list(medio = fuente$nombre, url = url, estado = "no_verificado", detalle = "No se pudieron verificar las reglas públicas del feed.")
      next
    }
    respuesta <- tryCatch(obtener(url, "application/rss+xml,application/atom+xml,application/xml,text/xml,*/*"), error = function(e) NULL)
    if (is.null(respuesta) || codigo_respuesta(respuesta) < 200L || codigo_respuesta(respuesta) >= 300L) {
      informes[[length(informes) + 1L]] <- list(medio = fuente$nombre, url = url, estado = "sin_respuesta")
      next
    }
    documento <- tryCatch(xml2::read_xml(texto_respuesta(respuesta)), error = function(e) NULL)
    if (is.null(documento)) {
      informes[[length(informes) + 1L]] <- list(medio = fuente$nombre, url = url, estado = "feed_no_interpretable")
      next
    }
    entradas <- head(xml2::xml_find_all(documento, "//*[local-name()='item' or local-name()='entry']"), max_por_medio)
    leidas <- 0L
    for (entrada in entradas) {
      titulo <- texto_seguro(xml2::xml_text(xml2::xml_find_first(entrada, "./*[local-name()='title']")))
      descripcion <- texto_seguro(xml2::xml_text(xml2::xml_find_first(entrada, "./*[local-name()='description' or local-name()='summary' or local-name()='content']")))
      plano <- normalizar_texto(paste(titulo, descripcion))
      if (!grepl(palabras, plano, perl = TRUE)) next
      nodo_link <- xml2::xml_find_first(entrada, "./*[local-name()='link']")
      href <- texto_seguro(xml2::xml_attr(nodo_link, "href"))
      if (!nzchar(href)) href <- xml2::xml_text(nodo_link)
      enlace <- url_absoluta(href, url)
      fecha_txt <- texto_seguro(xml2::xml_text(xml2::xml_find_first(entrada, "./*[local-name()='pubDate' or local-name()='published' or local-name()='updated' or local-name()='date']")))
      fecha <- hora_publicada(fecha_txt)
      if (length(fecha) == 1L && !is.na(fecha) && as.numeric(difftime(Sys.time(), fecha, units = "hours")) > 72) next
      hallazgos[[length(hallazgos) + 1L]] <- list(medio = texto_seguro(fuente$nombre), titulo = limpiar_texto(titulo, 240L), resumen = limpiar_texto(descripcion, 700L), url = enlace, publicado_en = fecha_txt, palabras = regmatches(plano, gregexpr(palabras, plano, perl = TRUE))[[1L]])
      leidas <- leidas + 1L
    }
    informes[[length(informes) + 1L]] <- list(medio = fuente$nombre, url = url, estado = "consultado", coincidencias = leidas)
  }
  if (length(hallazgos)) {
    urls <- vapply(hallazgos, function(x) clave_url(x$url), character(1))
    hallazgos <- hallazgos[!duplicated(urls)]
  }
  list(consultado_en = as.character(Sys.time()), ventana_horas = 72L, hallazgos = hallazgos, fuentes = informes)
}

ejecutar_recoleccion_diaria <- function(fuentes_archivo = ARCHIVO_FUENTES, catalogo_archivo = ARCHIVO_CATALOGO) {
  ARCHIVO_FUENTES <<- fuentes_archivo
  ARCHIVO_CATALOGO <<- catalogo_archivo
  rm(list = ls(envir = ESPERAS_DOMINIO, all.names = TRUE), envir = ESPERAS_DOMINIO)
  rm(list = ls(envir = REGLAS_ROBOTS, all.names = TRUE), envir = REGLAS_ROBOTS)
  rm(list = ls(envir = ESPERAS_ROBOTS, all.names = TRUE), envir = ESPERAS_ROBOTS)
  inicio <- Sys.time()
  anterior <- leer_json(ARCHIVO_CATALOGO, list(oportunidades = list(), observaciones_precios = list(), fuentes = list()))
  if (!red_iniciar_ciclo()) {
    stop("Sin DNS/internet: no se intento la recoleccion (se conserva el catalogo actual).", call. = FALSE)
  }
  fuentes <- leer_fuentes()
  if (length(fuentes)) {
    historial <- anterior$fuentes %||% list()
    registro_anterior <- lapply(fuentes, function(fuente) {
      coincidencia <- Filter(function(item) identical(as.character(item$id %||% ""), as.character(fuente$id %||% "")), historial)
      if (length(coincidencia)) coincidencia[[length(coincidencia)]] else list()
    })
    categoria_coincide <- vapply(fuentes, function(fuente) {
      nzchar(CATEGORIA_PRIORITARIA) && identical(as.character(fuente$categoria), CATEGORIA_PRIORITARIA)
    }, logical(1))
    fuente_no_oficial <- !vapply(fuentes, function(fuente) isTRUE(fuente$oficial), logical(1))
    fuente_con_fallo <- vapply(registro_anterior, function(item) {
      texto_seguro(item$estado) %in% c("error", "no_disponible", "omitida", "redireccion_externa", "html_no_interpretable", "feed_no_interpretable")
    }, logical(1))
    rendimiento_previo <- vapply(registro_anterior, function(item) {
      as.numeric(item$oportunidades_encontradas %||% 0) + 0.5 * as.numeric(item$precios_observados %||% 0)
    }, numeric(1))
    orden_prioridad <- order(!categoria_coincide, fuente_no_oficial, fuente_con_fallo,
                             -rendimiento_previo, seq_along(fuentes))
    fuentes <- fuentes[orden_prioridad]
    categoria_coincide <- categoria_coincide[orden_prioridad]
    fuente_no_oficial <- fuente_no_oficial[orden_prioridad]

    alternar_por_host <- function(indices) {
      pendientes <- indices
      salida <- integer()
      hosts <- vapply(fuentes[indices], function(fuente) partes_url(as.character(fuente$url))$host, character(1))
      names(hosts) <- indices
      while (length(pendientes)) {
        hosts_pendientes <- unique(hosts[as.character(pendientes)])
        siguientes <- vapply(hosts_pendientes, function(host) {
          pendientes[which(hosts[as.character(pendientes)] == host)[1L]]
        }, integer(1))
        salida <- c(salida, siguientes)
        pendientes <- pendientes[!pendientes %in% siguientes]
      }
      salida
    }
    nivel <- paste(categoria_coincide, fuente_no_oficial, sep = "|")
    niveles <- c("TRUE|FALSE", "TRUE|TRUE", "FALSE|FALSE", "FALSE|TRUE")
    orden_rotado <- unlist(lapply(niveles, function(valor) alternar_por_host(which(nivel == valor))), use.names = FALSE)
    if (length(orden_rotado) == length(fuentes)) fuentes <- fuentes[orden_rotado]
  }
  fuentes_fuera_de_consulta <- list()
  if (MODO_CONSULTA && length(fuentes)) {
    palabras_vacias <- c("de", "del", "la", "las", "el", "los", "en", "y", "o", "para", "por", "con", "un", "una", "que", "hay", "mas", "me", "mi", "quiero", "busco", "necesito", "como", "cuales", "cual", "antes", "fin", "mes")
    terminos <- unique(strsplit(gsub("[^a-z0-9 ]", " ", normalizar_texto(CONSULTA_ENLINEA)), " +")[[1L]])
    terminos <- terminos[nchar(terminos) >= 3L & !terminos %in% palabras_vacias]
    puntaje_basico <- vapply(fuentes, function(fuente) {
      texto <- normalizar_texto(paste(fuente$nombre, fuente$categoria, fuente$url, fuente$nota))
      coincidencias <- sum(vapply(terminos, function(t) grepl(t, texto, fixed = TRUE), logical(1)))
      coincidencias * 3 +
        (if (nzchar(CATEGORIA_PRIORITARIA) && identical(as.character(fuente$categoria), CATEGORIA_PRIORITARIA)) 4 else 0) +
        (if (isTRUE(fuente$oficial)) 1 else 0)
    }, numeric(1))
    puntaje_fuente <- puntaje_basico + puntaje_busqueda_fuentes(fuentes, CONSULTA_ENLINEA)
    orden <- order(-puntaje_fuente, seq_along(fuentes))
    elegidas <- head(orden[puntaje_fuente[orden] > 0], MAX_FUENTES_CONSULTA)
    if (!length(elegidas)) elegidas <- head(orden, min(3L, length(orden)))
    fuentes_fuera_de_consulta <- fuentes[setdiff(seq_along(fuentes), elegidas)]
    fuentes <- fuentes[elegidas]
    registrar("Consulta en línea: ", length(fuentes), " fuentes seleccionadas.")
  }
  anteriores <- anterior$oportunidades %||% list()
  nuevas <- list()
  nuevos_precios <- list()
  informes <- list()
  fuentes_completadas <- 0L
  fuente_actual <- "Preparando la revisión de fuentes"
  solicitudes_http <- 0L
  ultimo_guardado <- Sys.time() - 3600

  informar_progreso <- function(completadas, fuente = "") {
    if (exists("actualizar_progreso_recoleccion", mode = "function", inherits = TRUE)) {
      try(actualizar_progreso_recoleccion(total_fuentes_ciclo, completadas, fuente, solicitudes_http), silent = TRUE)
    }
  }
  informar_solicitud <- function(url) {
    solicitudes_http <<- solicitudes_http + 1L
    informar_progreso(fuentes_completadas, fuente_actual)
  }
  callback_preexistente <- exists("informar_solicitud_recoleccion", envir = .GlobalEnv, inherits = FALSE)
  if (callback_preexistente) {
    callback_anterior <- get("informar_solicitud_recoleccion", envir = .GlobalEnv, inherits = FALSE)
  }
  assign("informar_solicitud_recoleccion", informar_solicitud, envir = .GlobalEnv)
  on.exit({
    if (callback_preexistente) {
      assign("informar_solicitud_recoleccion", callback_anterior, envir = .GlobalEnv)
    } else if (exists("informar_solicitud_recoleccion", envir = .GlobalEnv, inherits = FALSE)) {
      rm("informar_solicitud_recoleccion", envir = .GlobalEnv)
    }
  }, add = TRUE)
  resumir_fuente <- function(item) list(
    id = item$id,
    url = item$url,
    estado = item$estado,
    motivo = item$motivo %||% "",
    revisadas = as.integer(item$revisadas %||% 0L),
    oportunidades_encontradas = as.integer(item$oportunidades_encontradas %||% length(item$oportunidades %||% list())),
    precios_observados = as.integer(item$precios_observados %||% length(item$precios %||% list())),
    solicitudes_http = as.integer(item$solicitudes_http %||% 0L),
    duracion_segundos = round(as.numeric(item$duracion_segundos %||% 0), 2),
    revisado_en = as.character(item$revisado_en %||% Sys.time())
  )
  guardar_avance <- function(fuente, resultado = NULL, forzar = !is.null(resultado)) {
    if (!forzar && as.numeric(difftime(Sys.time(), ultimo_guardado, units = "secs")) < 20) return(invisible(NULL))
    ultimo_guardado <<- Sys.time()
    fuentes_parciales <- lapply(informes, resumir_fuente)
    if (!is.null(resultado)) fuentes_parciales <- c(fuentes_parciales, list(resumir_fuente(resultado)))
    parcial <- conservar_catalogo(list(
      oportunidades = mezclar_oportunidades(anteriores, nuevas),
      observaciones_precios = mezclar_precios(anterior$observaciones_precios %||% list(), nuevos_precios),
      fuentes = fuentes_parciales,
      actualizado_en = as.character(Sys.time()),
      ejecucion_iniciada = as.character(inicio)
    ))
    guardar_json(parcial, ARCHIVO_CATALOGO)
    invisible(parcial)
  }
  barreras_persistentes <- c("requiere_javascript", "requiere_autenticacion", "bloqueada_por_el_portal", "robots.txt bloqueado")
  total_fuentes_ciclo <- length(fuentes)
  id_barrera_reciente <- vapply(fuentes, function(fuente) {
    previos <- Filter(function(item) identical(as.character(item$id %||% ""), as.character(fuente$id %||% "")), anterior$fuentes %||% list())
    if (!length(previos)) return(FALSE)
    previo <- previos[[length(previos)]]
    fecha <- hora_publicada(as.character(previo$revisado_en %||% ""))
    texto <- paste(texto_seguro(previo$estado), texto_seguro(previo$motivo))
    barrera_confirmada <- any(vapply(barreras_persistentes, grepl, logical(1), x = texto, fixed = TRUE))
    robots_no_verificable <- grepl("robots.txt no_verificable", texto, fixed = TRUE)
    espera <- if (barrera_confirmada) 7 * 24 * 60 * 60 else if (robots_no_verificable) 6 * 60 * 60 else 0
    texto_seguro(previo$estado) %in% c("omitida", "pospuesta_por_barrera") && espera > 0 &&
      length(fecha) == 1L && !is.na(fecha) && as.numeric(difftime(Sys.time(), fecha, units = "secs")) < espera
  }, logical(1))
  pospuestas <- fuentes[id_barrera_reciente]
  fuentes <- fuentes[!id_barrera_reciente]
  fuentes_completadas <- length(pospuestas)
  informar_progreso(length(pospuestas))

  for (indice_fuente in seq_along(fuentes)) {
    if (red_abortada()) {
      registrar("Ciclo interrumpido: ", RED$motivo, ". Quedaron ", length(fuentes) - indice_fuente + 1L, " fuentes sin revisar.", nivel = "ERROR")
      break
    }
    fuente <- fuentes[[indice_fuente]]
    fuentes_completadas <- length(pospuestas) + indice_fuente - 1L
    fuente_actual <- texto_seguro(fuente$nombre, fuente$url)
    informar_progreso(fuentes_completadas, fuente_actual)
    solicitudes_inicio <- solicitudes_http
    inicio_fuente <- Sys.time()
    publicar <- function(oportunidades = list(), precios = list()) {
      nuevas <<- c(nuevas, oportunidades)
      nuevos_precios <<- c(nuevos_precios, precios)
      if (length(oportunidades) || length(precios)) guardar_avance(fuente)
      invisible(NULL)
    }
    informe <- tryCatch(recopilar_fuente(fuente, publicar), error = function(e) {
      list(id = fuente$id, url = fuente$url, estado = "error", motivo = conditionMessage(e), oportunidades = list(), precios = list(), revisadas = 0L)
    })
    informe$revisado_en <- as.character(Sys.time())
    informe$oportunidades_encontradas <- as.integer(length(informe$oportunidades %||% list()))
    informe$precios_observados <- as.integer(length(informe$precios %||% list()))
    informe$solicitudes_http <- as.integer(solicitudes_http - solicitudes_inicio)
    informe$duracion_segundos <- as.numeric(difftime(Sys.time(), inicio_fuente, units = "secs"))
    informes[[length(informes) + 1L]] <- informe
    nuevas <- c(nuevas, informe$oportunidades %||% list())
    nuevos_precios <- c(nuevos_precios, informe$precios %||% list())
    if (informe$estado %in% c("error", "no_disponible", "html_no_interpretable", "feed_no_interpretable", "mapa_no_interpretable")) {
      registrar("Fallo en ", fuente$nombre %||% fuente$url, ": ", informe$motivo %||% informe$estado, nivel = "ERROR")
    }
    registrar("Resultado ", fuente$id, ": ", informe$estado, "; oportunidades: ", length(informe$oportunidades %||% list()))
    guardar_avance(fuente, informe)
    fuentes_completadas <- length(pospuestas) + indice_fuente
    fuente_actual <- if (indice_fuente < length(fuentes)) texto_seguro(fuentes[[indice_fuente + 1L]]$nombre, fuentes[[indice_fuente + 1L]]$url) else if (length(pospuestas)) paste("Omitiendo", length(pospuestas), "fuentes con barreras recientes; guardando el catálogo") else "Guardando el catálogo"
    informar_progreso(fuentes_completadas, fuente_actual)
  }

  oportunidades <- mezclar_oportunidades(anteriores, nuevas)
  claves_nuevas <- unique(vapply(nuevas, function(item) clave_url(item$url %||% ""), character(1)))
  pendientes <- which(!vapply(oportunidades, function(item) {
    clave_url(item$url %||% "") %in% claves_nuevas || identical(item$categoria, "normativa") ||
      identical(texto_seguro(item$estado), "cerrada")
  }, logical(1)))
  if (length(pendientes) && !MODO_CONSULTA) {
    pendientes <- head(pendientes, 40L)
    for (indice in pendientes) {
      item <- oportunidades[[indice]]
      limite <- fecha_segura(item$fecha_limite %||% "")
      verificacion <- tryCatch(verificar_publicacion(item, fuentes), error = function(e) list(estado = "por_verificar", confirmado = FALSE))
      item$estado <- verificacion$estado
      if (identical(item$estado, "abierta") && !is.na(limite) && limite < Sys.Date()) item$estado <- "vencida"
      if (isTRUE(verificacion$confirmado)) item$verificado_en <- as.character(Sys.time())
      if (identical(item$estado, "cerrada")) item$motivo_cierre <- verificacion$motivo %||% "Cierre confirmado en la fuente."
      oportunidades[[indice]] <- item
    }
  }

  observaciones <- mezclar_precios(anterior$observaciones_precios %||% list(), nuevos_precios)
  noticias_bloqueos <- tryCatch(escanear_noticias_bloqueos(fuentes_archivo), error = function(e) {
    registrar("No se pudo consultar los feeds de noticias: ", conditionMessage(e), nivel = "ERROR")
    anterior$alertas_bloqueos %||% list(consultado_en = "", ventana_horas = 72L, hallazgos = list(), fuentes = list())
  })

  resultado <- conservar_catalogo(list(
    oportunidades = oportunidades,
    observaciones_precios = observaciones,
    alertas_bloqueos = noticias_bloqueos,
    fuentes = lapply(c(informes, lapply(fuentes_fuera_de_consulta, function(fuente) {
      previos <- Filter(function(item) identical(as.character(item$id %||% ""), as.character(fuente$id %||% "")), anterior$fuentes %||% list())
      if (length(previos)) previos[[length(previos)]] else list(id = fuente$id, url = fuente$url, estado = "sin_revisar")
    }), lapply(pospuestas, function(fuente) {
      previos <- Filter(function(item) identical(as.character(item$id %||% ""), as.character(fuente$id %||% "")), anterior$fuentes %||% list())
      previo <- if (length(previos)) previos[[length(previos)]] else list()
      c(previo, list(id = fuente$id, url = fuente$url, estado = "pospuesta_por_barrera", motivo = texto_seguro(previo$motivo), revisado_en = texto_seguro(previo$revisado_en)))
    })), resumir_fuente),
    actualizado_en = as.character(Sys.time()),
    ejecucion_iniciada = as.character(inicio),
    ejecucion_finalizada = as.character(Sys.time())
  ))
  guardar_json(resultado, ARCHIVO_CATALOGO)
  registrar("Ciclo completo. Oportunidades vigentes: ", sum(vapply(resultado$oportunidades, function(item) identical(item$estado, "abierta"), logical(1))), "; observaciones de precios: ", length(resultado$observaciones_precios))
  invisible(resultado)
}

run_daily_collection <- ejecutar_recoleccion_diaria

if (sys.nframe() == 0L) ejecutar_recoleccion_diaria()
