# ¿Nivel o incertidumbre? El riesgo país y el ciclo argentino, 2004–2026

Código y datos para replicar el trabajo final de Macroeconomía III (Maestría en Economía, UCEMA, primavera 2026).
Autor: Juan Beterette.

## Pregunta

¿El riesgo país sigue moviendo el ciclo argentino? ¿Importa, además de su nivel, su volatilidad?

## Estructura

| Carpeta / archivo | Contenido |
|---|---|
| `R/00_correr_todo.R` | Corre todos los scripts de R en orden y replica los resultados empíricos |
| `R/01_datos.R` | Descarga y arma las bases: EMBI diario (ArgentinaDatos), INDEC (API de Series de Tiempo), FRED. Genera `base_mensual.csv` y `base_trimestral.csv` |
| `R/02_figura_motivacion.R` | Figura 1: riesgo país, su volatilidad y el EMAE, 1999–2026 |
| `R/03_hechos_ciclo.R` | Cuadro 2: hechos de Neumeyer y Perri (2005) con datos 2006–2026 (filtro HP) y adelanto de la tasa |
| `R/04_proyecciones_locales.R` | Figura 2: proyecciones locales mensuales del EMAE sobre nivel y volatilidad |
| `R/05_calibracion_riesgo_pais.R` | Calibración del proceso del riesgo país con el EMBI (calibración `VOL=2026` del modelo) |
| `R/06_figura_riesgo_ciclo.R` | Figura A1 (apéndice): ciclo del PBI contra nivel y volatilidad del riesgo país |
| `R/07_robustez.R` | Cuadro A4: intervalos por bootstrap por bloques, hechos sin 2020 y robustez de las proyecciones locales |
| `R/08_proyecciones_componentes.R` | Cuadro A3: proyecciones locales trimestrales por componente (PIB, consumo, inversión, exportaciones netas) |
| `R/09_regresiones_avila.R` | Cuadro 1: réplica de Ávila (1998) con datos 2004–2026 y extensión con la volatilidad |
| `R/10_corte_2016.R` | Cuadro A5: comparación 2004–2015 contra 2016–2026 (vuelta a los mercados) |
| `R/11_figura_irf_modelo.R` | Figura 3: funciones de impulso-respuesta del modelo (lee `modelo/irf_2011.csv`) |
| `R/12_granger.R` | Cuadro A2: causalidad de Granger entre riesgo país y actividad |
| `modelo/RBC_SOE_vol.mod` | Modelo RBC de economía pequeña y abierta con capital de trabajo y volatilidad estocástica (Dynare) |
| `modelo/replicar_modelo.m` | Corre el modelo con las dos calibraciones, imprime el Cuadro 3 y exporta las IRF (`irf_2011.csv`, `irf_2026.csv`, `cuadro3_modelo.csv`) |
| `datos/` | Bases mensual y trimestral y resultados que generan los scripts |
| `figuras/` | Las figuras del paper (1 a 3 y A1) |
| `paper/paper.pdf` | El paper |

## Cómo replicar

**Resultados empíricos (R).** Solo hace falta R base; `jsonlite` únicamente para volver a descargar los datos.

```r
setwd("ruta/al/repositorio")   # la carpeta que tiene R/, datos/ y modelo/
source("R/00_correr_todo.R")
```

Las bases ya están en `datos/`, así que no hace falta descargarlas. Para volver a bajarlas de las fuentes, poner `descargar <- TRUE` en `00_correr_todo.R`. Cada script también se puede correr por separado desde la misma carpeta raíz.

**Modelo (MATLAB u Octave + Dynare 4.6 o posterior).**

```matlab
addpath C:\dynare\4.6.4\matlab      % ruta a Dynare
cd modelo
replicar_modelo
```

Resuelve el modelo a tercer orden con *pruning* con las dos calibraciones del riesgo país, imprime el Cuadro 3 y guarda las IRF que dibuja `R/11_figura_irf_modelo.R`. Tarda unos minutos; la semilla está fija en el `.mod`, así que los resultados son replicables. Para correr una sola versión: `dynare RBC_SOE_vol` (opciones `-DCAPTRAB=0` y `-DVOL=2026`).

## Fuentes de datos

- EMBI de J.P. Morgan para Argentina, vía la API de ArgentinaDatos: https://api.argentinadatos.com/v1/finanzas/indices/riesgo-pais
- INDEC, vía la API de Series de Tiempo de datos.gob.ar: https://apis.datos.gob.ar/series/api
- FRED (Reserva Federal de St. Louis): TB3MS y CPIAUCSL.

## Uso de IA

Usé Claude (Anthropic) como asistente para buscar datos, escribir y depurar el código y revisar la redacción.
