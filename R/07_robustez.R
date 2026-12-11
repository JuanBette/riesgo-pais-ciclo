# 07_robustez.R
# (1) Intervalos de confianza por bootstrap por bloques para los hechos del ciclo
# (2) Hechos sin 2020
# (3) Proyecciones locales: tabla de coeficientes y robustez (con 2020; desde 2006)

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"

hp <- function(x, lambda = 1600) {
  n <- length(x); D <- diff(diag(n), differences = 2)
  x - solve(diag(n) + lambda * crossprod(D), x)
}

# ---------------------------------------------------------------- (1) y (2)
bt <- read.csv(file.path(dir_datos, "base_trimestral.csv"))
bt <- bt[bt$periodo >= "2006-T1" & !is.na(bt$pib), ]

momentos_ciclo <- function(d) {
  y <- hp(100*log(d$pib)); c <- hp(100*log(d$c_total)); inv <- hp(100*log(d$inv))
  nx <- hp(100*d$nx_y); r <- hp(d$r_arg)
  list(y = y, c = c, inv = inv, nx = nx, r = r)
}
estad <- function(s, i) {
  y <- s$y[i]; c <- s$c[i]; inv <- s$inv[i]; nx <- s$nx[i]; r <- s$r[i]
  c(sd_y = sd(y), sd_r = sd(r), sd_nx = sd(nx), c_y = sd(c)/sd(y), inv_y = sd(inv)/sd(y),
    cor_ry = cor(r, y), cor_nxy = cor(nx, y), cor_rinv = cor(r, inv))
}

s <- momentos_ciclo(bt); n <- length(s$y)
set.seed(1); L <- 4; B <- 2000
boot <- t(replicate(B, {
  ini <- sample(1:(n - L + 1), ceiling(n / L), replace = TRUE)
  idx <- unlist(lapply(ini, function(k) k:(k + L - 1)))[1:n]
  estad(s, idx)
}))
tab <- rbind(estimado = estad(s, 1:n), apply(boot, 2, quantile, c(0.025, 0.975)))
cat("\n(1) Hechos del ciclo 2006-2026 con IC 95% (bootstrap por bloques de 4 trimestres)\n")
print(round(t(tab), 2))

# Sin 2020: el ciclo se calcula con toda la muestra y se descartan los trimestres de 2020
sin20 <- !grepl("^2020", bt$periodo)
cat("\n(2) Hechos sin 2020\n")
print(round(estad(s, which(sin20)), 2))

# Adelanto de la tasa: correlación de r(t+k) con y(t)
cc <- sapply(-3:2, function(k) if (k < 0) cor(s$r[1:(n+k)], s$y[(1-k):n]) else cor(s$r[(1+k):n], s$y[1:(n-k)]))
names(cc) <- paste0("k=", -3:2); cat("\nAdelanto de la tasa\n"); print(round(cc, 2))

# ---------------------------------------------------------------- (3)
bm <- read.csv(file.path(dir_datos, "base_mensual.csv"))
newey_west <- function(m, L) {
  X <- model.matrix(m); e <- resid(m); nn <- nrow(X); S <- crossprod(X*e)
  for (l in 1:L) {
    G <- crossprod(X[(l+1):nn, , drop = FALSE]*e[(l+1):nn], X[1:(nn-l), , drop = FALSE]*e[1:(nn-l)])
    S <- S + (1 - l/(L+1))*(G + t(G))
  }
  B <- solve(crossprod(X)); sqrt(diag(B %*% S %*% B))
}
proyecciones <- function(desde = "2004-01", sacar_covid = TRUE, H = 24) {
  b <- bm[bm$periodo >= desde & !is.na(bm$emae_sa), ]
  b$lvol <- log(ifelse(b$canje == 1 | b$n_dias < 10, NA, b$vol_embi))
  b$lembi <- log(b$embi); b$y <- 100*log(b$emae_sa)
  b$covid <- as.integer(b$periodo >= "2020-03" & b$periodo <= "2020-12")
  n <- nrow(b)
  mover <- function(x, h) if (h >= 0) c(x[(1+h):n], rep(NA, h)) else c(rep(NA, -h), x[1:(n+h)])
  out <- NULL
  for (h in 0:H) {
    d <- data.frame(dy = mover(b$y, h) - mover(b$y, -1), lvol = b$lvol, lembi = b$lembi,
                    dy1 = mover(b$y, -1) - mover(b$y, -2), dy2 = mover(b$y, -2) - mover(b$y, -3),
                    lvol1 = mover(b$lvol, -1), lembi1 = mover(b$lembi, -1),
                    covid = sapply(1:n, function(i) max(b$covid[max(1, i-1):min(n, i+h)])))
    if (sacar_covid) d <- d[d$covid == 0, ]
    d <- na.omit(d)
    m <- lm(dy ~ lvol + lembi + dy1 + dy2 + lvol1 + lembi1, data = d)
    se <- newey_west(m, h + 1)
    out <- rbind(out, data.frame(h = h, b_vol = coef(m)["lvol"], se_vol = se["lvol"],
                                 b_emb = coef(m)["lembi"], se_emb = se["lembi"], obs = nrow(d)))
  }
  out
}
resumen <- function(x, nombre) {
  sel <- x[x$h %in% c(3, 6, 12, 24), ]
  data.frame(spec = nombre, h = sel$h,
             nivel_10pct = round(sel$b_emb * log(1.1), 2), t_nivel = round(sel$b_emb / sel$se_emb, 1),
             vol_10pct = round(sel$b_vol * log(1.1), 2), t_vol = round(sel$b_vol / sel$se_vol, 1),
             obs = sel$obs)
}
cat("\n(3) Proyecciones locales: efecto de +10% en el nivel y en la volatilidad (puntos % del EMAE)\n")
print(rbind(resumen(proyecciones(), "Base: 2004-2026 sin 2020"),
            resumen(proyecciones(sacar_covid = FALSE), "Con 2020"),
            resumen(proyecciones(desde = "2006-01"), "Desde 2006, sin 2020")), row.names = FALSE)
