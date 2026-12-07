# =====================================================================
# red_segura.R - Proteccion de red/DNS para el recolector de La Pala
#
# Problema que resuelve: el recolector consulta ~22 dominios (varios sin DNS
# o caidos) y reintenta, lo que puede saturar el resolvedor DNS del router o
# del proveedor y dejarte sin navegacion mientras corre.
#
# Que hace:
#   1. Comprueba que hay DNS/internet ANTES de empezar; si no, no intenta nada.
#   2. Resuelve cada dominio UNA vez por ciclo y registra cuanto tarda
#      (logs/recoleccion.log: "DNS host: ok en 35 ms"). Evidencia para diagnosticar.
#   3. Pone en CUARENTENA 24 h los dominios sin DNS (logs/hosts_caidos.json):
#      no vuelve a consultarlos en cada ciclo.
#   4. Pausa GLOBAL entre solicitudes (antes la pausa era solo por dominio).
#   5. Freno de emergencia: 5 fallos DNS seguidos, o DNS caido -> aborta el ciclo.
#   6. Tope de solicitudes por ciclo.
#
# Variables (todas opcionales):
#   LA_PALA_PAUSA_GLOBAL=2          segundos minimos entre dos solicitudes cualesquiera
#   LA_PALA_MAX_SOLICITUDES=400     tope por ciclo
#   LA_PALA_CUARENTENA_HORAS=24     cuanto se evita un dominio sin DNS
#   LA_PALA_MAX_DNS_SEGUIDOS=5      fallos DNS seguidos que abortan el ciclo
#   LA_PALA_HOSTS_PRUEBA=www.google.com,www.cloudflare.com   para comprobar internet
# =====================================================================

RED <- new.env(parent = emptyenv())
RED$solicitudes <- 0L; RED$abortada <- FALSE; RED$motivo <- ""
RED$ultima <- NULL; RED$hosts_vistos <- character(); RED$caidos <- NULL
RED$dns_seguidos <- 0L; RED$conectividad <- list(t = NULL, ok = NA); RED$avisados <- character()

red_num <- function(nombre, defecto, minimo, maximo) {
  v <- suppressWarnings(as.numeric(Sys.getenv(nombre, unset = as.character(defecto))))
  if (!is.finite(v)) v <- defecto
  min(maximo, max(minimo, v))
}
RED_PAUSA_GLOBAL     <- red_num("LA_PALA_PAUSA_GLOBAL", 2, 0, 60)
RED_MAX_SOLICITUDES  <- red_num("LA_PALA_MAX_SOLICITUDES", 400, 10, 5000)
RED_CUARENTENA_HORAS <- red_num("LA_PALA_CUARENTENA_HORAS", 24, 1, 720)
RED_MAX_DNS_SEGUIDOS <- red_num("LA_PALA_MAX_DNS_SEGUIDOS", 5, 2, 50)
RED_HOSTS_PRUEBA <- trimws(strsplit(Sys.getenv("LA_PALA_HOSTS_PRUEBA", "www.google.com,www.cloudflare.com"), ",")[[1L]])

red_ahora_utc <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")

# --- Resolucion DNS (una consulta, medida) ---------------------------------
red_resolver <- function(host) {
  t0 <- proc.time()[["elapsed"]]
  ip <- tryCatch(curl::nslookup(host, ipv4_only = TRUE, error = FALSE), error = function(e) NULL)
  list(ok = length(ip) > 0L && !is.na(ip[[1L]]), ms = round((proc.time()[["elapsed"]] - t0) * 1000))
}

red_hay_internet <- function(forzar = FALSE) {
  c0 <- RED$conectividad
  if (!forzar && !is.null(c0$t) && as.numeric(difftime(Sys.time(), c0$t, units = "secs")) < 60) return(isTRUE(c0$ok))
  ok <- FALSE
  for (h in RED_HOSTS_PRUEBA) if (isTRUE(red_resolver(h)$ok)) { ok <- TRUE; break }
  RED$conectividad <- list(t = Sys.time(), ok = ok)
  ok
}

# --- Cuarentena de dominios sin DNS ----------------------------------------
red_archivo_caidos <- function() file.path(DIR_LOGS, "hosts_caidos.json")

red_leer_caidos <- function() {
  if (!is.null(RED$caidos)) return(RED$caidos)
  x <- tryCatch(jsonlite::fromJSON(red_archivo_caidos(), simplifyVector = TRUE), error = function(e) list())
  RED$caidos <- if (is.list(x)) x else as.list(x)
  RED$caidos
}

red_guardar_caidos <- function() {
  try({
    dir.create(dirname(red_archivo_caidos()), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(RED$caidos, red_archivo_caidos(), auto_unbox = TRUE)
  }, silent = TRUE)
}

red_en_cuarentena <- function(host) {
  t <- red_leer_caidos()[[host]]
  if (is.null(t)) return(FALSE)
  desde <- suppressWarnings(as.POSIXct(as.character(t), tz = "UTC"))
  !is.na(desde) && as.numeric(difftime(Sys.time(), desde, units = "hours")) < RED_CUARENTENA_HORAS
}

red_abortar <- function(motivo) {
  if (!RED$abortada) {
    RED$abortada <- TRUE; RED$motivo <- motivo
    registrar("RECOLECCION DETENIDA: ", motivo, ". No insisto para no saturar tu DNS; se reintentara en el proximo ciclo.", nivel = "ERROR")
  }
  invisible(FALSE)
}

red_abortada <- function() isTRUE(RED$abortada)

red_fallo_dns <- function(host) {
  RED$dns_seguidos <- RED$dns_seguidos + 1L
  if (red_hay_internet(forzar = TRUE)) {
    caidos <- red_leer_caidos(); caidos[[host]] <- red_ahora_utc(); RED$caidos <- caidos
    red_guardar_caidos()
    registrar("Dominio sin DNS: ", host, ". En cuarentena ", RED_CUARENTENA_HORAS, " h (no se vuelve a consultar).", nivel = "ERROR")
    if (RED$dns_seguidos >= RED_MAX_DNS_SEGUIDOS)
      red_abortar(paste0(RED$dns_seguidos, " dominios seguidos sin resolver; el DNS podria estar degradado"))
  } else {
    red_abortar("el DNS/internet dejo de responder")
  }
  invisible(FALSE)
}

red_exito <- function() { RED$dns_seguidos <- 0L; invisible(TRUE) }

# --- Control de cada solicitud ------------------------------------------------
# Devuelve NULL si se puede continuar o un texto con el motivo si no.
red_permitir <- function(host) {
  if (RED$abortada) return(RED$motivo)
  if (RED$solicitudes >= RED_MAX_SOLICITUDES) {
    red_abortar(paste0("se alcanzo el tope de ", RED_MAX_SOLICITUDES, " solicitudes por ciclo"))
    return(RED$motivo)
  }
  if (red_en_cuarentena(host)) {
    if (!(host %in% RED$avisados)) { RED$avisados <- c(RED$avisados, host); registrar("Omito ", host, ": en cuarentena por DNS caido.") }
    return(paste("dominio en cuarentena:", host))
  }
  if (!(host %in% RED$hosts_vistos)) {
    RED$hosts_vistos <- c(RED$hosts_vistos, host)
    r <- red_resolver(host)
    registrar(sprintf("DNS %s: %s en %d ms", host, if (r$ok) "ok" else "FALLO", r$ms),
              nivel = if (!r$ok) "ERROR" else if (r$ms > 2000) "WARN" else "INFO")
    if (!r$ok) { red_fallo_dns(host); return(if (RED$abortada) RED$motivo else paste("sin DNS:", host)) }
    red_exito()
  }
  NULL
}

# Pausa global entre solicitudes y conteo. Llamar justo antes de cada GET.
red_pausa_global <- function() {
  if (!is.null(RED$ultima)) {
    falta <- RED_PAUSA_GLOBAL - as.numeric(difftime(Sys.time(), RED$ultima, units = "secs"))
    if (is.finite(falta) && falta > 0) Sys.sleep(falta)
  }
  RED$ultima <- Sys.time()
  RED$solicitudes <- RED$solicitudes + 1L
  invisible(NULL)
}

# Opciones de libcurl: solo IPv4 (mitad de consultas DNS), cache DNS de 1 h, conexion corta.
red_opciones_curl <- function() httr::config(followlocation = FALSE, ipresolve = 1L,
                                              dns_cache_timeout = 3600L, connecttimeout = 8L)

# Inicio de ciclo: reinicia contadores y comprueba que hay DNS.
red_iniciar_ciclo <- function() {
  RED$solicitudes <- 0L; RED$abortada <- FALSE; RED$motivo <- ""; RED$ultima <- NULL
  RED$hosts_vistos <- character(); RED$caidos <- NULL; RED$dns_seguidos <- 0L; RED$avisados <- character()
  ok <- red_hay_internet(forzar = TRUE)
  if (!ok) red_abortar("no hay DNS/internet al iniciar (no se intenta ninguna solicitud)")
  ok
}
