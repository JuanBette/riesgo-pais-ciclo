# 02_figura_motivacion.R
# Figura 1: riesgo país, su volatilidad y la actividad, 1999-2026
if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"


b <- read.csv(file.path(dir_datos, "base_mensual.csv"))
b <- b[b$periodo <= "2026-11", ]
b$fecha <- as.Date(paste0(b$periodo, "-01"))
b$vol_embi[b$canje == 1 | b$n_dias < 10] <- NA

# Episodios
ev <- data.frame(f = as.Date(c("2001-12-01", "2005-06-01", "2008-09-01", "2014-07-01",
                               "2018-05-01", "2019-08-01", "2020-09-01", "2025-07-01")),
                 t = c("Default", "Canje", "Lehman", "Holdouts", "Crisis 2018", "PASO", "Reestruct.", "Fin LEFI"))
marcar <- function(lab = FALSE) {
  abline(v = ev$f, col = "grey75", lty = 3)
  if (lab) text(ev$f, if (par("ylog")) 10^par("usr")[4] else par("usr")[4], ev$t, srt = 90, adj = c(1.05, -0.4), cex = 0.7, col = "grey35")
}
xl <- range(b$fecha)
col1 <- "#1F3A68"; col2 <- "#C55A11"; col3 <- "#2E7D4F"

png(file.path(dir_fig, "fig1_riesgo_pais_vol_actividad.png"), width = 3300, height = 1050, res = 250)
par(mfrow = c(1, 3), mar = c(2.5, 4.2, 3.2, 0.8), oma = c(1.5, 0, 0, 0), las = 1, cex.main = 0.95)

plot(b$fecha, b$embi, type = "l", lwd = 1.6, col = col1, log = "y", xlim = xl,
     xlab = "", ylab = "pb (escala log)", main = "A. Riesgo país (EMBI), pb")
marcar(TRUE)

plot(b$fecha, b$vol_embi, type = "h", lwd = 0.5, col = col2, log = "y", xlim = xl,
     xlab = "", ylab = "pb (escala log)", main = "B. Volatilidad del riesgo país, pb")
lines(b$fecha, stats::filter(b$vol_embi, rep(1/12, 12), sides = 1), lwd = 2, col = "black")
legend("topright", c("Mensual", "Promedio móvil 12 meses"), col = c(col2, "black"), lwd = c(1.2, 2), bty = "n", cex = 0.8)
marcar()

plot(b$fecha, b$emae_sa, type = "l", lwd = 1.6, col = col3, xlim = xl,
     xlab = "", ylab = "Índice 2004 = 100", main = "C. Actividad (EMAE desest.)")
marcar()
mtext("Fuente: ArgentinaDatos (J.P. Morgan vía Ámbito) e INDEC. Excluye los meses de canje (jun-2005 y sep-2020).",
      side = 1, outer = TRUE, adj = 0, cex = 0.65, col = "grey30")
dev.off()
