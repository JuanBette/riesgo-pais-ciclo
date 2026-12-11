# 09_regresiones_avila.R
# Réplica de Ávila (1998) con datos 2004-2026 y extensión con la volatilidad del riesgo país.
# Ávila (1998), 1985-1997: log(X) = a + b0 log(prima_t) + b4 log(prima_{t-4}) + c tendencia
# para X = PIB, consumo privado, inversión. Acá se agrega log(vol_t) y log(vol_{t-4}).
# Trimestral, desestacionalizado. Dummy para 2020 (pandemia). Errores Newey-West (4 rezagos).

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"

newey_west <- function(m, L) {
  X <- model.matrix(m); e <- resid(m); nn <- nrow(X); S <- crossprod(X*e)
  for (l in 1:L) {
    G <- crossprod(X[(l+1):nn, , drop = FALSE]*e[(l+1):nn], X[1:(nn-l), , drop = FALSE]*e[1:(nn-l)])
    S <- S + (1 - l/(L+1))*(G + t(G))
  }
  B <- solve(crossprod(X)); sqrt(diag(B %*% S %*% B))
}

b <- read.csv(file.path(dir_datos, "base_trimestral.csv"))
b <- b[!is.na(b$pib), ]
n <- nrow(b)
rez <- function(x, k) c(rep(NA, k), x[1:(n-k)])
b$lprima  <- log(b$embi); b$lprima4 <- rez(b$lprima, 4)
b$lvol    <- log(ifelse(b$canje == 1, NA, b$vol_embi)); b$lvol4 <- rez(b$lvol, 4)
b$tend    <- 1:n
b$d2020   <- as.integer(grepl("^2020", b$periodo))
dep <- list(PIB = log(b$pib), Consumo = log(b$c_priv), Inversion = log(b$inv))

fila <- function(m, v) { se <- newey_west(m, 4); sprintf("%.3f (%.1f)", coef(m)[v], coef(m)[v]/se[v]) }
out <- NULL
for (nm in names(dep)) {
  b$Y <- dep[[nm]]
  m1 <- lm(Y ~ lprima + lprima4 + tend + d2020, data = b)                    # Ávila
  m2 <- lm(Y ~ lprima + lprima4 + lvol + lvol4 + tend + d2020, data = b)     # + volatilidad
  m3 <- lm(Y ~ lvol + lvol4 + tend + d2020, data = b)                        # solo volatilidad
  for (k in list(list("Ávila", m1), list("+ volatilidad", m2), list("Solo volatilidad", m3))) {
    m <- k[[2]]; cf <- names(coef(m))
    out <- rbind(out, data.frame(variable = nm, modelo = k[[1]],
      prima = if ("lprima" %in% cf) fila(m, "lprima") else "",
      prima_4 = if ("lprima4" %in% cf) fila(m, "lprima4") else "",
      vol = if ("lvol" %in% cf) fila(m, "lvol") else "",
      vol_4 = if ("lvol4" %in% cf) fila(m, "lvol4") else "",
      R2 = round(summary(m)$r.squared, 2), DW = round(sum(diff(resid(m))^2)/sum(resid(m)^2), 2),
      obs = nobs(m)))
  }
}
print(out, row.names = FALSE)
write.csv(out, file.path(dir_datos, "resultados_regresiones_avila.csv"), row.names = FALSE)
