# 12_granger.R
# Causalidad de Granger entre la prima de riesgo país y la actividad, como en Ávila (1998).
# Trimestral 2004-2026. Variables: log EMBI y ciclo HP del log de PIB, consumo e inversión.
# Para cada rezago p = 1..6: test F de que los p rezagos de X no ayudan a predecir Y (con p rezagos de Y
# y una variable binaria para 2020). Se reportan los valores p en ambas direcciones.

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"

hp <- function(x, lambda = 1600) {
  n <- length(x); D <- diff(diag(n), differences = 2)
  x - solve(diag(n) + lambda * crossprod(D), x)
}
b <- read.csv(file.path(dir_datos, "base_trimestral.csv"))
b <- b[!is.na(b$pib), ]
n <- nrow(b)
d2020 <- as.integer(grepl("^2020", b$periodo))
prima <- log(b$embi)
act <- list(PIB = hp(100*log(b$pib)), Consumo = hp(100*log(b$c_priv)), Inversion = hp(100*log(b$inv)))
rez <- function(x, k) c(rep(NA, k), x[1:(n-k)])

granger_p <- function(y, x, p) {
  Y <- sapply(1:p, function(k) rez(y, k)); X <- sapply(1:p, function(k) rez(x, k))
  ok <- complete.cases(Y, X)
  r <- lm(y[ok] ~ Y[ok, ] + d2020[ok]); u <- lm(y[ok] ~ Y[ok, ] + X[ok, ] + d2020[ok])
  anova(r, u)$`Pr(>F)`[2]
}
res <- NULL
for (v in names(act)) for (p in 1:6) {
  res <- rbind(res, data.frame(variable = v, rezagos = p,
    p_prima_causa_act = round(granger_p(act[[v]], prima, p), 3),
    p_act_causa_prima = round(granger_p(prima, act[[v]], p), 3)))
}
print(res, row.names = FALSE)
write.csv(res, file.path(dir_datos, "resultados_granger.csv"), row.names = FALSE)
