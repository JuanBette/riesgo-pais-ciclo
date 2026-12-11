# 06_figura_riesgo_ciclo.R
# Figura: ciclo del PBI contra el nivel y la volatilidad del riesgo país (trimestral, 2004-2026)
# Versión actual del "trade-off" entre riesgo país y PBI de Ávila (1998).

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"
b <- read.csv(file.path(dir_datos, "base_trimestral.csv"))
b <- b[!is.na(b$pib), ]

# Filtro de Hodrick-Prescott: devuelve el componente cíclico
hp <- function(x, lambda = 1600) {
  n <- length(x)
  D <- diff(diag(n), differences = 2)
  x - solve(diag(n) + lambda * crossprod(D), x)
}

b$ciclo <- hp(100 * log(b$pib))                       # % de desvío de la tendencia
b$lemb  <- log(b$embi)                                  # nivel
b$lvol  <- log(ifelse(b$canje == 1, NA, b$vol_embi))    # volatilidad (sin trimestres de canje)
ok <- !grepl("^2020", b$periodo)                        # la pandemia queda fuera del ajuste

png(file.path(dir_fig, "fig_riesgo_ciclo.png"), width = 2200, height = 950, res = 220)
par(mfrow = c(1, 2), las = 1, mar = c(4.5, 4.5, 3, 1))
for (v in c("lemb", "lvol")) {
  col <- if (v == "lemb") "#1F3A68" else "#C55A11"
  x <- b[[v]]
  plot(x[ok], b$ciclo[ok], pch = 19, col = col, ylim = range(b$ciclo),
       xlab = if (v == "lemb") "log EMBI (promedio del trimestre)" else "log volatilidad del EMBI",
       ylab = "Ciclo del log del PBI (%)",
       main = if (v == "lemb") "A. Nivel del riesgo país" else "B. Volatilidad del riesgo país")
  points(x[!ok], b$ciclo[!ok], col = "grey60")
  abline(h = 0, col = "grey85")
  abline(lm(b$ciclo[ok] ~ x[ok]), col = col, lwd = 2)
  legend("topright", bty = "n", text.col = col,
         legend = sprintf("correlación = %.2f", cor(x[ok], b$ciclo[ok], use = "complete.obs")))
}
dev.off()
