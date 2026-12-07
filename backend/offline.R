# =====================================================================
# offline.R  -  Modo sin conexion para La Pala
#
# Tres capas, de la mas fresca a la mas segura:
#   1. En linea : tu funcion `fuente()` (scraping / API) -> se guarda snapshot
#   2. Cache    : data/cache/catalogo.rds  (ultimo snapshot bueno)
#   3. Semilla  : data/semilla/catalogo.rds|csv  (va dentro del repo/imagen)
#
# Las PETICIONES del chat nunca salen a internet: solo leen disco/memoria.
# Se refresca con lp_refrescar() al iniciar o desde un job programado.
# =====================================================================

lp_cfg <- function() list(
  dir_cache = Sys.getenv("LA_PALA_CACHE", "data/cache"),
  dir_semilla = Sys.getenv("LA_PALA_SEMILLA", "data/semilla"),
  ttl_h = suppressWarnings(as.numeric(Sys.getenv("LA_PALA_TTL_HORAS", "6"))),
  offline = tolower(Sys.getenv("LA_PALA_OFFLINE", "")) %in% c("1", "true", "si", "s\u00ed"),
  timeout = suppressWarnings(as.numeric(Sys.getenv("LA_PALA_FUENTE_TIMEOUT", "20")))
)

.lp_env <- new.env(parent = emptyenv())

lp_leer_tabla <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch({
    d <- if (grepl("\\.rds$", path, ignore.case = TRUE)) readRDS(path)
         else utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8")
    if (is.data.frame(d) && nrow(d) > 0) d else NULL
  }, error = function(e) NULL)
}

lp_ruta_cache <- function() file.path(lp_cfg()$dir_cache, "catalogo.rds")

lp_guardar_snapshot <- function(df, ruta = lp_ruta_cache()) {
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(ruta, ".tmp")
  saveRDS(df, tmp)
  file.rename(tmp, ruta)           # escritura atomica: nunca queda un archivo a medias
  invisible(ruta)
}

lp_leer_semilla <- function() {
  d <- lp_cfg()$dir_semilla
  for (f in c("catalogo.rds", "catalogo.csv")) {
    x <- lp_leer_tabla(file.path(d, f))
    if (!is.null(x)) return(list(datos = x, fecha = file.mtime(file.path(d, f))))
  }
  NULL
}

# Carga con prioridad: en linea -> cache -> semilla -> vacio
lp_cargar_catalogo <- function(fuente = NULL) {
  cfg <- lp_cfg(); ruta <- lp_ruta_cache(); err <- NULL
  cache_ok <- file.exists(ruta)
  edad_h <- if (cache_ok) as.numeric(difftime(Sys.time(), file.mtime(ruta), units = "hours")) else Inf
  intentar <- !cfg$offline && is.function(fuente) && (edad_h > cfg$ttl_h)

  if (intentar) {
    nuevo <- tryCatch({
      setTimeLimit(elapsed = cfg$timeout, transient = TRUE)
      on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
      fuente()
    }, error = function(e) { err <<- conditionMessage(e); NULL })
    if (is.data.frame(nuevo) && nrow(nuevo) > 0) {
      lp_guardar_snapshot(nuevo)
      return(list(datos = nuevo, origen = "en_linea", fecha = Sys.time(), error = NULL))
    }
    if (is.null(err)) err <- "la fuente devolvio una tabla vacia"
  }
  if (cache_ok) {
    d <- lp_leer_tabla(ruta)
    if (!is.null(d)) return(list(datos = d,
      origen = if (is.null(err) && !cfg$offline) "cache" else "cache_sin_conexion",
      fecha = file.mtime(ruta), error = err))
  }
  s <- lp_leer_semilla()
  if (!is.null(s)) return(list(datos = s$datos, origen = "semilla", fecha = s$fecha, error = err))
  list(datos = data.frame(), origen = "vacio", fecha = Sys.time(), error = err)
}

# Reconstruye el indice en memoria
lp_refrescar <- function(fuente = NULL) {
  cat <- lp_cargar_catalogo(fuente)
  cat$idx <- lp_indexar(cat$datos)
  cat$firma <- if (file.exists(lp_ruta_cache())) as.character(file.mtime(lp_ruta_cache())) else ""
  assign("cat", cat, envir = .lp_env)
  invisible(cat)
}

lp_iniciar <- function(fuente = NULL) {
  options(lp.fuente = fuente)
  lp_refrescar(fuente)
}

# Para las peticiones: nunca sale a internet; solo recarga si el job
# programado dejo un snapshot nuevo en disco.
lp_catalogo <- function() {
  cat <- get0("cat", envir = .lp_env)
  if (is.null(cat)) return(lp_refrescar(NULL))
  ruta <- lp_ruta_cache()
  firma <- if (file.exists(ruta)) as.character(file.mtime(ruta)) else ""
  # si un job dejo un snapshot nuevo (o lo borraron), recargar desde disco
  if (!identical(firma, cat$firma)) return(lp_refrescar(NULL))
  cat
}

lp_aviso_origen <- function(cat) {
  f <- format(as.POSIXct(cat$fecha), "%d/%m/%Y %H:%M")
  switch(cat$origen,
    en_linea = NULL,
    cache = sprintf("Datos actualizados el %s.", f),
    cache_sin_conexion = sprintf("Modo sin conexi\u00f3n: muestro los datos guardados el %s.", f),
    semilla = sprintf("Modo sin conexi\u00f3n: muestro el cat\u00e1logo de respaldo (%s).", f),
    vacio = "No hay datos disponibles por ahora.",
    NULL)
}

# ---------------------------------------------------------------------
# PUNTO DE ENTRADA PARA EL CHAT
# ---------------------------------------------------------------------
lp_responder <- function(consulta, n = 10) {
  tryCatch({
    cat <- lp_catalogo()
    res <- lp_buscar(consulta, cat$idx, n)
    res$tarjetas <- lp_a_tarjetas(res, cat$idx)
    res$origen <- cat$origen
    res$fecha_datos <- cat$fecha
    res$aviso_origen <- lp_aviso_origen(cat)
    res$texto <- paste(c(res$mensaje, res$aviso_origen), collapse = " ")
    res
  }, error = function(e) {
    # Ultimo recurso: jamas devolver un error al usuario
    list(resultados = data.frame(), tarjetas = list(), nivel = "error_recuperado",
         origen = "error", aviso_origen = NULL, error = conditionMessage(e),
         mensaje = "Tuve un problema al buscar. Intenta reformular la consulta o vuelve a intentarlo en un momento.",
         texto = "Tuve un problema al buscar. Intenta reformular la consulta o vuelve a intentarlo en un momento.")
  })
}
