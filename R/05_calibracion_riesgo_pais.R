# 04_calibracion.R
# Calibración del proceso del riesgo país con el EMBI (para el .mod de Dynare)
#   Nivel:       m_t     = rho_m * m_{t-1} + exp(sigma_t) * u_m
#   Volatilidad: sigma_t = (1-rho_sig)*sig_bar + rho_sig*sigma_{t-1} + eta*u_sig
# Se estima con AR(1) mensuales y se pasa a frecuencia anual (el modelo es anual).

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"
b <- read.csv(file.path(dir_datos, "base_mensual.csv"))
b <- b[b$periodo <= "2026-11", ]

calibrar <- function(d, nombre) {
  # 1. Nivel: AR(1) del spread (en decimales, tasa anual)
  s <- d$embi / 10000
  n <- length(s)
  rho_m <- coef(lm(s[-1] ~ s[-n]))[2]
  
  # 2. Volatilidad: AR(1) del log del desvío mensual del shock
  #    desvío mensual = desvío de las variaciones diarias * raíz(días hábiles)
  dd <- d[d$canje == 0 & !is.na(d$vol_embi) & d$n_dias >= 10, ]
  lsig <- log(dd$vol_embi / 10000 * sqrt(dd$n_dias))
  k <- length(lsig)
  m <- lm(lsig[-1] ~ lsig[-k])
  rho_sig <- coef(m)[2]
  sig_bar <- coef(m)[1] / (1 - rho_sig)
  eta     <- sd(resid(m))
  
  # 3. Paso a anual (muestreo de una observación por año)
  rho_m_a   <- rho_m^12
  sig_bar_a <- sig_bar + 0.5 * log(sum(rho_m^(2*(0:11))))
  rho_sig_a <- rho_sig^12
  eta_a     <- eta * sqrt(sum(rho_sig^(2*(0:11))))
  
  data.frame(muestra = nombre,
             rho_m_mens = rho_m, sig_bar_mens = sig_bar, rho_sig_mens = rho_sig, eta_mens = eta,
             rho_m = rho_m_a, sig_bar = sig_bar_a, desvio_pp = 100*exp(sig_bar_a),
             rho_sig = rho_sig_a, eta_sig = eta_a)
}

res <- rbind(calibrar(b, "1999-2026"),
             calibrar(b[b$periodo >= "2006-01", ], "2006-2026"))
print(round(res[, -1], 3)); print(res$muestra)
write.csv(res, file.path(dir_datos, "calibracion_riesgo_pais.csv"), row.names = FALSE)