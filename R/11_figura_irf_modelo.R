# 11_figura_irf_modelo.R
# Funciones de impulso-respuesta del modelo (RBC_SOE_vol.mod) ante un shock de volatilidad y uno de nivel.
# Lee irf_2011.csv, que exporta modelo/replicar_modelo.m (MATLAB/Octave + Dynare).

if (!exists("dir_modelo")) dir_modelo <- "modelo"   # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))    dir_fig    <- "figuras"

d <- read.csv(file.path(dir_modelo, "irf_2011.csv"))
vars <- c(y_pct = "Producto (%)", c_pct = "Consumo (%)", inv_pct = "Inversión (%)",
          tb_y = "Balanza comercial / PIB (pp)", r = "Tasa de interés (pp)")
shocks <- c(u_sig = "Shock de volatilidad", u_m = "Shock de nivel")
cols   <- c(u_sig = "#C55A11", u_m = "#1F3A68")

png(file.path(dir_fig, "fig_irf_modelo.png"), width = 3300, height = 1350, res = 250)
par(mfrow = c(2, 5), mar = c(3, 3.6, 2.4, 0.6), oma = c(1.2, 2.2, 0, 0), las = 1, cex.main = 1, mgp = c(2.2, 0.6, 0))
for (s in names(shocks)) for (v in names(vars)) {
  x <- d[[paste0(v, "_", s)]]
  if (v == "r") x <- 100 * x                       # tasa en puntos porcentuales
  plot(d$periodo, x, type = "l", lwd = 2.2, col = cols[s], xlab = "", ylab = "",
       main = vars[v], ylim = range(c(0, x)))
  abline(h = 0, col = "grey70")
  if (v == "y_pct") mtext(shocks[s], side = 2, line = 3.6, las = 0, font = 2, col = cols[s], cex = 0.85)
}
mtext("Años después del shock", side = 1, outer = TRUE, line = 0, cex = 0.85)
dev.off()
