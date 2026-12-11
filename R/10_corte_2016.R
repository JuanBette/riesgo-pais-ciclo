# 10_corte_2016.R
# Corte en 2016: Argentina vuelve a los mercados internacionales (acuerdo con los holdouts, abril de 2016).
# Compara 2004/2006-2015 contra 2016-2026 en:
#   (1) hechos del ciclo (Neumeyer y Perri), con IC por bootstrap por bloques y diferencia entre períodos
#   (2) proyecciones locales mensuales del EMAE sobre nivel y volatilidad
#   (3) regresiones de Ávila (1998) con volatilidad

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"

hp <- function(x, lambda = 1600) {
  n <- length(x); D <- diff(diag(n), differences = 2)
  x - solve(diag(n) + lambda * crossprod(D), x)
}
newey_west <- function(m, L) {
  X <- model.matrix(m); e <- resid(m); nn <- nrow(X); S <- crossprod(X*e)
  for (l in 1:L) {
    G <- crossprod(X[(l+1):nn, , drop = FALSE]*e[(l+1):nn], X[1:(nn-l), , drop = FALSE]*e[1:(nn-l)])
    S <- S + (1 - l/(L+1))*(G + t(G))
  }
  B <- solve(crossprod(X)); sqrt(diag(B %*% S %*% B))
}

# ------------------------------------------------------------ (1) Hechos del ciclo
bt <- read.csv(file.path(dir_datos, "base_trimestral.csv"))
bt <- bt[bt$periodo >= "2006-T1" & !is.na(bt$pib), ]
# El ciclo se calcula con toda la muestra y después se parte (evita los problemas del HP en los bordes)
s <- list(y = hp(100*log(bt$pib)), c = hp(100*log(bt$c_total)), inv = hp(100*log(bt$inv)),
          nx = hp(100*bt$nx_y), r = hp(bt$r_arg))
estad <- function(i) with(s, c(sd_y = sd(y[i]), sd_r = sd(r[i]), sd_nx = sd(nx[i]),
  c_y = sd(c[i])/sd(y[i]), inv_y = sd(inv[i])/sd(y[i]),
  cor_ry = cor(r[i], y[i]), cor_nxy = cor(nx[i], y[i]), cor_rinv = cor(r[i], inv[i])))
pre  <- which(bt$periodo <  "2016-T1")
post <- which(bt$periodo >= "2016-T1" & !grepl("^2020", bt$periodo))   # sin la pandemia
post20 <- which(bt$periodo >= "2016-T1")                               # con la pandemia

boot_idx <- function(idx, L = 4) {
  n <- length(idx); ini <- sample(1:(n - L + 1), ceiling(n / L), replace = TRUE)
  idx[unlist(lapply(ini, function(k) k:(k + L - 1)))[1:n]]
}
set.seed(1); B <- 2000
bd <- t(replicate(B, estad(boot_idx(post)) - estad(boot_idx(pre))))
tab <- data.frame(pre_2006_2015 = estad(pre), post_2016_2026 = estad(post),
                  post_con_2020 = estad(post20), diferencia = estad(post) - estad(pre),
                  ic_inf = apply(bd, 2, quantile, 0.025), ic_sup = apply(bd, 2, quantile, 0.975))
cat("\n(1) Hechos del ciclo antes y después de 2016 (diferencia = post sin 2020 - pre; IC 95%)\n")
print(round(tab, 2))
cat("Trimestres: pre =", length(pre), "| post sin 2020 =", length(post), "\n")

# ------------------------------------------------------------ (2) Proyecciones locales
bm <- read.csv(file.path(dir_datos, "base_mensual.csv"))
proy <- function(desde, hasta, H = 18) {
  b <- bm[bm$periodo >= "2004-01" & !is.na(bm$emae_sa), ]
  b$lvol <- log(ifelse(b$canje == 1 | b$n_dias < 10, NA, b$vol_embi))
  b$lembi <- log(b$embi); b$y <- 100*log(b$emae_sa)
  b$covid <- as.integer(b$periodo >= "2020-03" & b$periodo <= "2020-12")
  n <- nrow(b)
  mover <- function(x, h) if (h >= 0) c(x[(1+h):n], rep(NA, h)) else c(rep(NA, -h), x[1:(n+h)])
  out <- NULL
  for (h in c(3, 6, 12, 18)) {
    d <- data.frame(periodo = b$periodo, dy = mover(b$y, h) - mover(b$y, -1), lvol = b$lvol, lembi = b$lembi,
                    dy1 = mover(b$y, -1) - mover(b$y, -2), dy2 = mover(b$y, -2) - mover(b$y, -3),
                    lvol1 = mover(b$lvol, -1), lembi1 = mover(b$lembi, -1),
                    covid = sapply(1:n, function(i) max(b$covid[max(1, i-1):min(n, i+h)])))
    d <- na.omit(d[d$covid == 0 & d$periodo >= desde & d$periodo <= hasta, ])
    m <- lm(dy ~ lvol + lembi + dy1 + dy2 + lvol1 + lembi1, data = d)
    se <- newey_west(m, h + 1)
    out <- rbind(out, data.frame(h = h,
      nivel_10pct = round(coef(m)["lembi"]*log(1.1), 2), t_nivel = round(coef(m)["lembi"]/se["lembi"], 1),
      vol_10pct = round(coef(m)["lvol"]*log(1.1), 2), t_vol = round(coef(m)["lvol"]/se["lvol"], 1), obs = nrow(d)))
  }
  out
}
cat("\n(2) Proyecciones locales del EMAE: efecto de +10% (puntos %)\n")
cat("2004-2015\n"); print(proy("2004-01", "2015-12"), row.names = FALSE)
cat("2016-2026 (sin 2020)\n"); print(proy("2016-01", "2026-12"), row.names = FALSE)

# ------------------------------------------------------------ (3) Ávila con volatilidad
bq <- read.csv(file.path(dir_datos, "base_trimestral.csv")); bq <- bq[!is.na(bq$pib), ]
n <- nrow(bq); rez <- function(x, k) c(rep(NA, k), x[1:(n-k)])
bq$lprima <- log(bq$embi); bq$lprima4 <- rez(bq$lprima, 4)
bq$lvol <- log(ifelse(bq$canje == 1, NA, bq$vol_embi)); bq$lvol4 <- rez(bq$lvol, 4)
bq$tend <- 1:n; bq$d2020 <- as.integer(grepl("^2020", bq$periodo))
cat("\n(3) Ávila + volatilidad, coeficiente (t)\n")
for (per in list(c("2004-T1", "2015-T4"), c("2016-T1", "2026-T4"))) {
  d <- bq[bq$periodo >= per[1] & bq$periodo <= per[2], ]
  for (v in c("pib", "c_priv", "inv")) {
    d$Y <- log(d[[v]])
    f <- if (per[1] == "2016-T1") Y ~ lprima + lprima4 + lvol + lvol4 + tend + d2020 else Y ~ lprima + lprima4 + lvol + lvol4 + tend
    m <- lm(f, data = d); se <- newey_west(m, 4)
    k <- c("lprima", "lprima4", "lvol", "lvol4")
    cat(sprintf("%s %-7s %s  R2=%.2f n=%d\n", paste(per, collapse = "/"), v,
        paste(sprintf("%s %.3f (%.1f)", k, coef(m)[k], coef(m)[k]/se[k]), collapse = " | "),
        summary(m)$r.squared, nobs(m)))
  }
}
