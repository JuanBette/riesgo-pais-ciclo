# =====================================================================
# 00_correr_todo.R
# Replica todos los resultados empiricos del paper corriendo los scripts en orden.
#
# Uso: fijar como directorio de trabajo la carpeta raiz del repositorio y correr
#   setwd("ruta/al/repositorio")
#   source("R/00_correr_todo.R")
#
# Las bases (datos/base_mensual.csv y datos/base_trimestral.csv) ya estan en el
# repositorio. Para volver a descargarlas de las fuentes oficiales (BCRA, INDEC,
# FRED), poner descargar <- TRUE (requiere conexion a internet).
# El modelo se corre aparte en MATLAB/Octave con modelo/replicar_modelo.m; este
# script solo dibuja su Figura 3 a partir de modelo/irf_2011.csv.
# =====================================================================

descargar <- FALSE

if (!dir.exists("datos") || !dir.exists("R")) {
  stop("Fijar como directorio de trabajo la carpeta raiz del repositorio (la que tiene R/, datos/ y modelo/).")
}
dir.create("figuras", showWarnings = FALSE)

scripts <- c(
  if (descargar) "01_datos.R",          # descarga y arma las bases
  "02_figura_motivacion.R",             # Figura 1: riesgo pais, volatilidad y actividad
  "06_figura_riesgo_ciclo.R",           # Figura A1: ciclo del PBI vs. nivel y volatilidad
  "09_regresiones_avila.R",             # Cuadro 1: replica de Avila (1998)
  "12_granger.R",                       # Cuadro A2: causalidad de Granger
  "04_proyecciones_locales.R",          # Figura 2: proyecciones locales
  "08_proyecciones_componentes.R",      # Cuadro A3: proyecciones por componente
  "03_hechos_ciclo.R",                  # Cuadro 2: hechos estilizados del ciclo
  "07_robustez.R",                      # Cuadro A4: robustez
  "10_corte_2016.R",                    # Cuadro A5: antes y despues de 2016
  "05_calibracion_riesgo_pais.R",       # Proceso del riesgo pais para el modelo (VOL=2026)
  "11_figura_irf_modelo.R"              # Figura 3: impulso-respuesta del modelo
)

for (s in scripts) {
  cat("\n================  ", s, "  ================\n")
  source(file.path("R", s), echo = FALSE, local = new.env())
}
cat("\nListo. Resultados en datos/ y figuras en figuras/.\n")
