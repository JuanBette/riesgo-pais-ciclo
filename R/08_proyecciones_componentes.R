# 08_proyecciones_componentes.R
# Proyecciones locales trimestrales: efecto del nivel y de la volatilidad del riesgo país
# sobre el PIB, el consumo privado, la inversión y las exportaciones netas / PIB.
#   x_{t+h} - x_{t-1} = a_h + b_h log(vol_t) + g_h log(EMBI_t) + dx_{t-1} + log(vol_{t-1}) + log(EMBI_{t-1}) + e
# Trimestral 2004-2026, sin las ventanas que tocan 2020. Errores Newey-West.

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
b$lvol  <- log(ifelse(b$canje == 1, NA, b$vol_embi))
b$lembi <- log(b$embi)
b$covid <- as.integer(grepl("^2020", b$periodo))
vars <- list(PIB = 100*log(b$pib), Consumo = 100*log(b$c_priv), Inversion = 100*log(b$inv),
             NX_PIB = 100*b$nx_y)
n <- nrow(b)
mover <- function(x, h) if (h >= 0) c(x[(1+h):n], rep(NA, h)) else c(rep(NA, -h), x[1:(n+h)])

res <- NULL
for (v in names(vars)) for (h in c(1, 2, 4, 8)) {
  x <- vars[[v]]
  d <- data.frame(dx = mover(x, h) - mover(x, -1), lvol = b$lvol, lembi = b$lembi,
                  dx1 = mover(x, -1) - mover(x, -2), lvol1 = mover(b$lvol, -1), lembi1 = mover(b$lembi, -1),
                  covid = sapply(1:n, function(i) max(b$covid[max(1, i-1):min(n, i+h)])))
  d <- na.omit(d[d$covid == 0, ])
  m <- lm(dx ~ lvol + lembi + dx1 + lvol1 + lembi1, data = d)
  se <- newey_west(m, h + 1)
  res <- rbind(res, data.frame(variable = v, h = h,
    nivel_10pct = round(coef(m)["lembi"]*log(1.1), 2), t_nivel = round(coef(m)["lembi"]/se["lembi"], 1),
    vol_10pct = round(coef(m)["lvol"]*log(1.1), 2), t_vol = round(coef(m)["lvol"]/se["lvol"], 1), obs = nrow(d)))
}
print(res, row.names = FALSE)
write.csv(res, file.path(dir_datos, "resultados_proyecciones_componentes.csv"), row.names = FALSE)
