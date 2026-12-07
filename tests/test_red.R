# Pruebas de la proteccion de red/DNS (sin red real: el DNS se simula).
# Uso desde la raiz:  Rscript tests/test_red.R
Sys.setenv(LA_PALA_DATA_DIR = tempfile("lp_data"), LA_PALA_LOG_DIR = tempfile("lp_logs"),
           LA_PALA_PAUSA_GLOBAL = "0.4", LA_PALA_MAX_SOLICITUDES = "12", LA_PALA_MAX_DNS_SEGUIDOS = "3")
source("scraping/collect.R", local = FALSE)
fallos <- 0L
verificar <- function(nombre, condicion) {
  ok <- isTRUE(condicion); if (!ok) fallos <<- fallos + 1L
  cat(sprintf("[%s] %s\n", if (ok) "OK " else "FALLA", nombre))
}

# --- DNS simulado -------------------------------------------------------------
consultas <- character(); internet <- TRUE
red_resolver <- function(host) {
  consultas <<- c(consultas, host)
  ok <- internet && (grepl("^(bueno|www\\.google|www\\.cloudflare)", host))
  list(ok = ok, ms = 5)
}

# 1) Con internet: dominio bueno pasa, dominio sin DNS se pone en cuarentena
verificar("inicio de ciclo con internet", red_iniciar_ciclo())
verificar("dominio bueno permitido", is.null(red_permitir("bueno1.gob.bo")))
verificar("dominio sin DNS bloqueado", !is.null(red_permitir("malo1.gob.bo")))
verificar("dominio sin DNS queda en cuarentena y persiste en disco", red_en_cuarentena("malo1.gob.bo") && file.exists(red_archivo_caidos()))
verificar("un dominio caido NO aborta el ciclo", !red_abortada())

# 2) Cuarentena: no se vuelve a consultar el DNS del dominio caido (ni en otro ciclo)
invisible(red_iniciar_ciclo()); consultas <- character()
verificar("dominio en cuarentena se omite sin consultar DNS", !is.null(red_permitir("malo1.gob.bo")) && !("malo1.gob.bo" %in% consultas))
red_permitir("bueno1.gob.bo"); red_permitir("bueno1.gob.bo"); red_permitir("bueno1.gob.bo")
verificar("cada dominio se resuelve UNA sola vez por ciclo", sum(consultas == "bueno1.gob.bo") == 1L)

# 3) Freno de emergencia: varios dominios seguidos sin DNS
invisible(red_iniciar_ciclo()); unlink(red_archivo_caidos()); RED$caidos <- NULL
for (h in c("malo2.bo", "malo3.bo", "malo4.bo")) red_permitir(h)
verificar("3 fallos DNS seguidos abortan el ciclo", red_abortada())
verificar("tras abortar, ninguna solicitud pasa", !is.null(red_permitir("bueno1.gob.bo")))

# 4) Un exito intercalado reinicia el contador
invisible(red_iniciar_ciclo()); RED$caidos <- list()
invisible(lapply(c("malo5.bo","malo6.bo","bueno9.gob.bo","malo7.bo","malo8.bo"), red_permitir))
verificar("un exito intercalado reinicia el contador", !red_abortada())

# 5) Sin internet al iniciar: no se intenta nada
internet <- FALSE
verificar("sin DNS al iniciar: el ciclo no arranca", !red_iniciar_ciclo() && red_abortada())
internet <- TRUE
invisible(red_iniciar_ciclo()); internet <- FALSE; RED$caidos <- list()
invisible(red_permitir("malo10.bo"))
verificar("si cae el DNS a mitad: aborta y NO pone en cuarentena", red_abortada() && !red_en_cuarentena("malo10.bo"))
internet <- TRUE

# 6) Pausa global entre solicitudes de dominios DISTINTOS
invisible(red_iniciar_ciclo()); t0 <- Sys.time()
for (i in 1:4) { red_permitir(paste0("bueno", i, ".bo")); red_pausa_global() }
dur <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
verificar(sprintf("pausa global: 4 solicitudes tardan >= 1.2 s (tardaron %.1f)", dur), dur >= 1.2)

# 7) Tope de solicitudes por ciclo
invisible(red_iniciar_ciclo()); for (i in 1:12) red_pausa_global()
verificar("al llegar al tope de solicitudes se aborta", !is.null(red_permitir("bueno1.bo")) && red_abortada())

# 8) obtener() real: sin red no reintenta ni cuelga, y respeta el freno
internet <- FALSE
t0 <- Sys.time(); r <- obtener("https://bueno1.gob.bo/"); dur <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
verificar(sprintf("obtener() con ciclo abortado devuelve NULL al instante (%.2f s)", dur), is.null(r) && dur < 1)
internet <- TRUE
verificar("ejecutar_recoleccion_diaria falla limpio sin internet",
  { internet <<- FALSE; r <- tryCatch(ejecutar_recoleccion_diaria(), error = function(e) conditionMessage(e)); internet <<- TRUE; is.character(r) && grepl("Sin DNS", r) })

cat(if (fallos == 0L) "\nTodas las pruebas pasaron\n" else sprintf("\n%d prueba(s) fallaron\n", fallos))
if (fallos > 0L) quit(status = 1)
