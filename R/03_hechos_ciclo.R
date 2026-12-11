# 02_hechos.R
# Hechos estilizados de Neumeyer y Perri (2005) con datos de Argentina 2006-2026
# Series trimestrales desestacionalizadas, filtro HP (lambda = 1600), como en NP.

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"

b <- read.csv(file.path(dir_datos, "base_trimestral.csv"))
b <- b[b$periodo >= "2006-T1" & !is.na(b$pib), ]

# Filtro de Hodrick-Prescott: devuelve el componente cíclico
hp <- function(x, lambda = 1600) {
  n <- length(x)
  D <- diff(diag(n), differences = 2)
  tendencia <- solve(diag(n) + lambda * crossprod(D), x)
  x - tendencia
}

y   <- hp(100*log(b$pib))          # % desvío de la tendencia
c   <- hp(100*log(b$c_total))
cp  <- hp(100*log(b$c_priv))
inv <- hp(100*log(b$inv))
nx  <- hp(100*b$nx_y)              # puntos porcentuales del PIB
r   <- hp(b$r_arg)                 # tasa real argentina (r_tb + EMBI), puntos porcentuales

tabla <- data.frame(
  Estadistico = c("Desvío del PIB (%)", "Desvío de la tasa real (pp)", "Desvío de nx/PIB (pp)",
                  "Desvío del consumo total / desvío del PIB", "Desvío del consumo privado / desvío del PIB",
                  "Desvío de la inversión / desvío del PIB",
                  "Correlación tasa real - PIB", "Correlación nx/PIB - PIB", "Correlación tasa real - inversión"),
  NP_1983_2001 = c(4.22, 3.87, 1.42, 1.17, NA, 2.95, -0.63, -0.89, -0.59),
  Argentina_2006_2026 = round(c(sd(y), sd(r), sd(nx), sd(c)/sd(y), sd(cp)/sd(y), sd(inv)/sd(y),
                                cor(r, y), cor(nx, y), cor(r, inv)), 2))
print(tabla, row.names = FALSE)
write.csv(tabla, file.path(dir_datos, "tabla_hechos_NP.csv"), row.names = FALSE)

# ¿La tasa se adelanta al ciclo? Correlación de r(t+k) con y(t)
# k < 0: la tasa va adelante del PIB
n <- length(y)
cc <- sapply(-4:4, function(k) {
  if (k < 0) cor(r[1:(n+k)], y[(1-k):n]) else cor(r[(1+k):n], y[1:(n-k)])
})
names(cc) <- paste0("k=", -4:4)
cat("\nCorrelación de la tasa real en t+k con el PIB en t (k<0: la tasa adelanta)\n")
print(round(cc, 2))
