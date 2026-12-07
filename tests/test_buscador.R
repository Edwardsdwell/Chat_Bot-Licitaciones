# Ejecutar desde la raiz del repo:  Rscript tests/test_buscador.R
source("backend/buscador.R"); source("backend/offline.R")

demo <- data.frame(
  titulo = c("Construcci\u00f3n de colegio en Achacachi", "Adquisici\u00f3n de medicamentos e insumos m\u00e9dicos",
             "Mantenimiento de carretera Oruro - Challapata", "Servicio de vigilancia para oficinas",
             "Compra de computadoras port\u00e1tiles", "Provisi\u00f3n de desayuno escolar", "Consultor\u00eda para estudio de riego"),
  entidad = c("Gobierno Aut\u00f3nomo Municipal de Achacachi","Hospital Obrero","ABC","Ministerio de Justicia","UMSA","Municipio de Sucre","Gobernaci\u00f3n de Cochabamba"),
  region = c("La Paz","Santa Cruz","Oruro","La Paz","La Paz","Chuquisaca","Cochabamba"),
  rubro = c("Obras","Salud","Obras viales","Servicios","Tecnolog\u00eda","Alimentos","Consultor\u00eda"),
  monto = c("1.500.000","350.000","8.200.000","90.000","420.000","60.000","2.000.000"),
  fecha_publicacion = c("2026-11-20","2026-11-25","2026-11-10","2026-12-01","2026-11-28","2026-12-03","2026-11-15"),
  fecha_cierre = c("2027-01-10","2026-12-20","2026-11-30","2027-02-01","2026-12-15","2027-01-05","2026-12-01"),
  url = paste0("https://ejemplo.bo/", 1:7), stringsAsFactors = FALSE)
idx <- lp_indexar(demo, sinonimos = lp_cargar_sinonimos("data/sinonimos.csv"))

ok <- function(cond, msg) { if (!isTRUE(cond)) stop("FALLO: ", msg, call. = FALSE); cat("  ok -", msg, "\n") }
titulos <- function(r) r$resultados$titulo

cat("Busqueda\n")
r <- lp_buscar("licitaciones de construccion de colegio", idx)
ok(r$nivel == "exacta" && grepl("colegio", titulos(r)[1]), "busca sin tildes y quita palabras vacias")
r <- lp_buscar("CONSTRUCCI\u00d3N", idx);          ok(grepl("colegio", titulos(r)[1]), "mayusculas/tildes")
r <- lp_buscar("construcsion de colejio", idx);    ok(grepl("colegio", titulos(r)[1]), "errores de tipeo")
r <- lp_buscar("obra civil", idx);                 ok(grepl("colegio|carretera", titulos(r)[1]), "sinonimos (obra civil -> construccion/carretera)")
r <- lp_buscar("medicinas", idx);                  ok(length(titulos(r)) > 0, "nunca vacio con palabra desconocida")
r <- lp_buscar("remedios hospital", idx);          ok(grepl("medicamentos", titulos(r)[1]), "sinonimo hospital -> medicamentos")
r <- lp_buscar("computadora", idx);                ok(grepl("computadoras", titulos(r)[1]), "singular/plural")

cat("Filtros\n")
r <- lp_buscar("obras en La Paz", idx);            ok(all(r$resultados$region == "La Paz") && r$nivel %in% c("exacta","parcial","aproximada"), "filtro de region")
r <- lp_buscar("licitaciones de mas de 1 millon", idx); ok(all(lp_num(r$resultados$monto) >= 1e6) && r$nivel == "filtros", "monto minimo con 'millon'")
r <- lp_buscar("menos de 100.000", idx);           ok(all(lp_num(r$resultados$monto) <= 1e5), "monto maximo")
r <- lp_buscar("servicios abiertos", idx);         ok(all(lp_fecha(r$resultados$fecha_cierre) >= Sys.Date()), "solo abiertas")

cat("Relajacion (siempre devuelve algo)\n")
r <- lp_buscar("medicamentos en Oruro", idx);      ok(r$nivel == "sin_filtro" && "region" %in% r$relajados && grepl("medicamentos", titulos(r)[1]), "relaja la region y avisa")
r <- lp_buscar("zzzz qqqq", idx);                  ok(r$nivel == "recientes" && nrow(r$resultados) > 0 && grepl("recientes|m\u00e1s recientes", r$mensaje), "sin coincidencias -> recientes")
r <- lp_buscar("", idx);                           ok(r$nivel == "recientes" && nrow(r$resultados) > 0, "consulta vacia -> recientes")
r <- lp_buscar("licitaciones", idx);               ok(nrow(r$resultados) > 0, "solo palabras genericas -> recientes")
r <- lp_buscar("ultimas licitaciones", idx);       ok(grepl("Chuquisaca", r$resultados$region[1]) , "ordena por fecha mas reciente")
r <- lp_buscar("hospital en Pando", idx);          ok(nrow(r$resultados) > 0, "region inexistente no rompe")
ok(nrow(lp_buscar("x", lp_indexar(demo[0, ]))$resultados) == 0 && lp_buscar("x", lp_indexar(demo[0, ]))$nivel == "vacio", "catalogo vacio -> mensaje claro")

cat("Offline\n")
td <- tempfile(); dir.create(td)
Sys.setenv(LA_PALA_CACHE = file.path(td, "cache"), LA_PALA_SEMILLA = file.path(td, "semilla"), LA_PALA_OFFLINE = "")
c0 <- lp_cargar_catalogo(NULL);                    ok(c0$origen == "vacio", "sin nada -> vacio (no revienta)")
r <- { lp_refrescar(NULL); lp_responder("colegio") }; ok(r$nivel == "vacio" && nzchar(r$texto), "responder con catalogo vacio devuelve mensaje")
dir.create(file.path(td, "semilla")); saveRDS(demo, file.path(td, "semilla", "catalogo.rds"))
c1 <- lp_cargar_catalogo(NULL);                    ok(c1$origen == "semilla", "usa la semilla")
c2 <- lp_cargar_catalogo(function() demo);         ok(c2$origen == "en_linea", "fuente en linea guarda snapshot")
Sys.setenv(LA_PALA_TTL_HORAS = "0")
c3 <- lp_cargar_catalogo(function() stop("sin internet")); ok(c3$origen == "cache_sin_conexion" && nrow(c3$datos) == 7, "fuente cae -> usa cache")
c4 <- lp_cargar_catalogo(function() data.frame());  ok(c4$origen == "cache_sin_conexion", "fuente vacia -> usa cache")
Sys.setenv(LA_PALA_OFFLINE = "1")
c5 <- lp_cargar_catalogo(function() stop("no deberia llamarse")); ok(c5$origen == "cache_sin_conexion", "LA_PALA_OFFLINE=1 no toca la red")
unlink(file.path(td, "cache"), recursive = TRUE)
c6 <- lp_cargar_catalogo(function() stop("x"));    ok(c6$origen == "semilla", "sin cache -> semilla")
Sys.setenv(LA_PALA_OFFLINE = "", LA_PALA_TTL_HORAS = "6")
lp_iniciar(function() demo)
r <- lp_responder("hospital en Santa Cruz");       ok(grepl("medicamentos", r$tarjetas[[1]]$titulo) && is.null(r$aviso_origen), "lp_responder end-to-end en linea")
Sys.setenv(LA_PALA_OFFLINE = "1"); unlink(file.path(td, "cache"), recursive = TRUE)
r <- lp_responder("colegio");                      ok(grepl("sin conexi", r$texto) && nrow(r$resultados) > 0, "lp_responder sin conexion avisa el origen")
cat("\nTodos los tests pasaron\n")
