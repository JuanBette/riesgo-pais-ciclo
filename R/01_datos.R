# =====================================================================
# 01_datos.R
# Proyecto Final Macro III - Volatilidad del riesgo país y actividad en Argentina
#
# Arma las bases del trabajo siguiendo a Fernández-Villaverde et al. (2011):
#   - Riesgo país (EMBI) diario  -> ArgentinaDatos (J.P. Morgan vía Ámbito)
#   - Tasa de EE.UU. e inflación -> FRED (TB3MS, CPIAUCSL)
#   - Actividad                  -> INDEC / Min. Capital Humano, API Series de Tiempo (datos.gob.ar)
#
# Tasa que enfrenta Argentina (FV 2011): r = r_tb + spread
#   r_tb   = T-bill a 3 meses - inflación esperada (promedio de los últimos 12 meses)
#   spread = EMBI / 100
#
# Salidas (en dir_datos):
#   riesgo_pais_diario.csv, catalogo_series.csv, base_mensual.csv, base_trimestral.csv
# =====================================================================

library(jsonlite)

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"
api        <- "https://apis.datos.gob.ar/series/api"
desde_tasa <- as.Date("1999-01-01")   # tasas: desde el inicio del EMBI
desde_act  <- as.Date("2004-01-01")   # actividad: inicio de las series base 2004 del INDEC
hasta      <- as.Date("2026-11-30")   # hasta el último mes completo de 2026

# Trimestre en formato "AAAA-Tq"
a_trim <- function(f) paste0(format(f, "%Y"), "-T", (as.numeric(format(f, "%m")) - 1) %/% 3 + 1)


# =====================================================================
# 1. RIESGO PAÍS (EMBI) - ArgentinaDatos
# =====================================================================
rp <- fromJSON("https://api.argentinadatos.com/v1/finanzas/indices/riesgo-pais")
rp$fecha <- as.Date(rp$fecha)
rp <- rp[order(rp$fecha), c("fecha", "valor")]
rp <- rp[rp$fecha >= desde_tasa & rp$fecha <= hasta, ]
rp$var  <- c(NA, diff(rp$valor))          # variación diaria (pb)
rp$mes  <- format(rp$fecha, "%Y-%m")
rp$trim <- a_trim(rp$fecha)

# Canjes de deuda: saltos del índice por cambio de bonos, no por riesgo
meses_canje <- c("2005-06", "2020-09")
trim_canje  <- c("2005-T2", "2020-T3")
rp$var[rp$mes %in% meses_canje] <- NA
write.csv(rp, file.path(dir_datos, "riesgo_pais_diario.csv"), row.names = FALSE)

# Nivel promedio y volatilidad realizada (desvío de las variaciones diarias)
agregar_rp <- function(clave) {
  data.frame(periodo  = names(tapply(rp$valor, rp[[clave]], mean)),
             embi     = as.numeric(tapply(rp$valor, rp[[clave]], mean)),
             vol_embi = as.numeric(tapply(rp$var,   rp[[clave]], sd, na.rm = TRUE)),
             n_dias   = as.numeric(tapply(rp$valor, rp[[clave]], length)))
}
rp_mes  <- agregar_rp("mes");  rp_mes$canje  <- as.integer(rp_mes$periodo  %in% meses_canje)
rp_trim <- agregar_rp("trim"); rp_trim$canje <- as.integer(rp_trim$periodo %in% trim_canje)


# =====================================================================
# 2. BUSCADOR DE IDs (API Series de Tiempo)
# =====================================================================
buscar <- function(q, n = 25) {
  url <- paste0(api, "/search/?q=", URLencode(q), "&limit=", n)
  r <- fromJSON(url, flatten = TRUE)$data
  if (length(r) == 0) return(NULL)
  g <- function(x) if (x %in% names(r)) as.character(r[[x]]) else NA
  data.frame(busqueda = q, id = g("field.id"), titulo = g("field.title"),
             desc = g("field.description"), frec = g("field.frequency"),   # R/P1M mensual, R/P3M trimestral
             desde = g("field.time_index_start"), hasta = g("field.time_index_end"),
             dataset = g("dataset.title"))
}
busquedas <- c("emae",
               "oferta y demanda global desestacionalizada",
               "indice de produccion industrial manufacturero",
               "isac indicador sintetico actividad construccion",
               "importaciones bienes de capital",
               "exportaciones intercambio comercial argentino",
               "importaciones intercambio comercial argentino",
               "trabajadores asalariados registrados sector privado sipa desestacionalizado")
cat_series <- do.call(rbind, lapply(busquedas, buscar))
write.csv(cat_series, file.path(dir_datos, "catalogo_series.csv"), row.names = FALSE)
print(cat_series[, c("busqueda", "id", "titulo", "frec", "desde", "hasta")])


# =====================================================================
# 3. ACTIVIDAD (INDEC / SIPA)
# =====================================================================
# Baja solo los IDs ya completados: saltea los que empiezan con "ID_"
bajar <- function(ids, nombres) {
  ok <- !grepl("^ID_", ids)
  if (!any(ok)) return(NULL)
  url <- paste0(api, "/series/?ids=", paste(ids[ok], collapse = ","),
                "&start_date=", desde_act, "&end_date=", hasta, "&limit=1000&format=csv")
  d <- read.csv(url)
  names(d) <- c("fecha", nombres[ok])
  d$fecha <- as.Date(d$fecha)
  d
}

# ---- Mensual ----  (completar los ID_ con catalogo_series.csv)
ids_mes <- c("143.3_NO_PR_2004_A_21",          # EMAE original
             "143.3_NO_PR_2004_A_31",          # EMAE desestacionalizado
             "11.3_VMASD_2004_M_23",           # EMAE industria manufacturera
             "33.2_ISAC_SIN_EDAD_0_M_23_56",   # ISAC (construcción) desestacionalizado
             "74.3_IIBCA_0_M_32",              # Importaciones de bienes de capital (ICA, USD)
             "74.3_IET_0_M_16",                # Exportaciones totales (ICA, USD)
             "74.3_ISC_0_M_19")                # Saldo comercial (ICA, USD)
nom_mes <- c("emae", "emae_sa", "industria", "isac_sa", "impo_bk", "expo", "saldo")
act_mes <- bajar(ids_mes, nom_mes)
if (!is.null(act_mes)) act_mes$periodo <- format(act_mes$fecha, "%Y-%m")

# ---- Trimestral: oferta y demanda globales (desest., precios constantes de 2004) ----
ids_trim <- c("3.2_OGP_D_2004_T_17",    # PIB
              "3.2_DGCP_D_2004_T_27",   # Consumo privado
              "3.2_DGCP_D_2004_T_30",   # Consumo público
              "3.2_DGI_D_2004_T_19",    # Inversión (IBIF)
              "3.2_DGE_D_2004_T_26",    # Exportaciones
              "3.2_OGI_D_2004_T_25")    # Importaciones
nom_trim <- c("pib", "c_priv", "c_pub", "inv", "expo", "impo")

oyd <- bajar(ids_trim, nom_trim)
if (!is.null(oyd)) oyd$periodo <- a_trim(oyd$fecha)


# =====================================================================
# 4. FRED: TASA REAL DE EE.UU. (como Fernández-Villaverde et al., 2011)
# =====================================================================
fred <- function(id) {
  d <- read.csv(paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", id))
  names(d) <- c("fecha", id)
  d$fecha <- as.Date(d$fecha)
  d[[id]] <- suppressWarnings(as.numeric(d[[id]]))
  d
}
us <- merge(fred("TB3MS"), fred("CPIAUCSL"), by = "fecha")
us <- us[order(us$fecha), ]
# El IPC de octubre de 2025 no se publicó (cierre del gobierno de EE.UU.): se interpola
falta <- is.na(us$CPIAUCSL)
us$CPIAUCSL[falta] <- approx(us$fecha[!falta], us$CPIAUCSL[!falta], us$fecha[falta])$y
# Inflación mensual anualizada; esperada = promedio del mes actual y los 11 anteriores
us$infl_m   <- c(NA, 1200 * diff(log(us$CPIAUCSL)))
us$infl_esp <- as.numeric(stats::filter(us$infl_m, rep(1/12, 12), sides = 1))
us$r_tb     <- us$TB3MS - us$infl_esp       # tasa real de los T-bills, % anual
us <- us[us$fecha >= desde_tasa & us$fecha <= hasta, ]
us$periodo  <- format(us$fecha, "%Y-%m")
us$trim     <- a_trim(us$fecha)


# =====================================================================
# 5. BASES FINALES
# =====================================================================
# ---- Mensual (base principal, como FV) ----
base_mes <- merge(rp_mes, us[, c("periodo", "TB3MS", "infl_esp", "r_tb")], by = "periodo", all.x = TRUE)
base_mes$spread <- base_mes$embi / 100                 # spread EMBI, % anual
base_mes$r_arg  <- base_mes$r_tb + base_mes$spread     # r = r_tb + spread (FV: eps_tb + eps_r)
if (!is.null(act_mes)) {
  base_mes <- merge(base_mes, act_mes[, names(act_mes) != "fecha"], by = "periodo", all.x = TRUE)
}
base_mes <- base_mes[base_mes$periodo >= format(desde_tasa, "%Y-%m") &
                     base_mes$periodo <= format(hasta, "%Y-%m"), ]
write.csv(base_mes, file.path(dir_datos, "base_mensual.csv"), row.names = FALSE)

# ---- Trimestral (momentos del ciclo y hechos de Neumeyer y Perri) ----
us_trim <- aggregate(cbind(TB3MS, r_tb) ~ trim, data = us, FUN = mean)
names(us_trim)[1] <- "periodo"
base_trim <- merge(rp_trim, us_trim, by = "periodo", all.x = TRUE)
base_trim$spread <- base_trim$embi / 100
base_trim$r_arg  <- base_trim$r_tb + base_trim$spread
if (!is.null(oyd)) {
  oyd$c_total <- oyd$c_priv + oyd$c_pub
  oyd$nx_y    <- (oyd$expo - oyd$impo) / oyd$pib       # exportaciones netas / PIB
  base_trim <- merge(base_trim, oyd[, names(oyd) != "fecha"], by = "periodo", all.x = TRUE)
}
base_trim <- base_trim[base_trim$periodo >= "1999-T1" & base_trim$periodo <= "2026-T4", ]
write.csv(base_trim, file.path(dir_datos, "base_trimestral.csv"), row.names = FALSE)


# =====================================================================
# 6. CHEQUEO: primer y último dato de cada serie
# =====================================================================
rango <- function(b) {
  t(sapply(b[, -1], function(x) {
    i <- which(!is.na(x))
    if (length(i) == 0) c(desde = NA, hasta = NA) else c(desde = b$periodo[min(i)], hasta = b$periodo[max(i)])
  }))
}
cat("\n--- Base mensual:", nrow(base_mes), "meses ---\n");          print(rango(base_mes))
cat("\n--- Base trimestral:", nrow(base_trim), "trimestres ---\n"); print(rango(base_trim))


extra <- do.call(rbind, lapply(c("producto interno bruto desestacionalizado",
                                 "consumo privado desestacionalizado",
                                 "consumo publico desestacionalizado",
                                 "formacion bruta de capital fijo desestacionalizada",
                                 "exportaciones bienes servicios desestacionalizadas",
                                 "importaciones bienes servicios desestacionalizadas"),
                               buscar, n = 40))
extra <- extra[extra$frec == "R/P3M" & grepl("2004", extra$id), ]
print(unique(extra[, c("id", "titulo", "hasta")]))


q <- c("oferta global pib desestacionalizado",
       "demanda global formacion bruta de capital fijo",
       "demanda global exportaciones",
       "oferta global importaciones",
       "demanda global consumo")
x <- do.call(rbind, lapply(q, buscar, n = 50))
x <- x[grepl("^3\\.2_", x$id), ]
print(unique(x[, c("id", "titulo", "desc", "hasta")]))



codigos <- c("DGIT", "DGI", "DGIB", "DGE", "DGX", "DGEX", "OGI", "OGM", "OGIM")
largos  <- 18:32
encontrados <- c()
for (cod in codigos) for (l in largos) {
  id  <- paste0("3.2_", cod, "_D_2004_T_", l)
  url <- paste0(api, "/series/?ids=", id, "&limit=1&format=csv")
  r <- tryCatch(read.csv(url), error = function(e) NULL)
  if (!is.null(r)) { cat("OK:", id, "->", names(r)[2], "\n"); encontrados <- c(encontrados, id) }
}
encontrados