# 03_proyecciones_locales.R
# Efecto de la volatilidad y del nivel del riesgo país sobre la actividad (EMAE)
# Proyecciones locales (Jordà, 2005), mensual 2004-2026, excluye 2020-03 a 2020-12 (pandemia)
#   y_{t+h} - y_{t-1} = a_h + b_h*log(vol_t) + g_h*log(EMBI_t) + rezagos + e
# Errores estándar Newey-West (h+1 rezagos). Bandas al 90%.

if (!exists("dir_datos")) dir_datos <- "datos"     # rutas relativas a la raiz del repositorio
if (!exists("dir_fig"))   dir_fig   <- "figuras"

b <- read.csv(file.path(dir_datos, "base_mensual.csv"))
b <- b[b$periodo >= "2004-01" & !is.na(b$emae_sa), ]
b$lvol  <- log(ifelse(b$canje == 1 | b$n_dias < 10, NA, b$vol_embi))
b$lembi <- log(b$embi)
b$y     <- 100*log(b$emae_sa)
b$covid <- as.integer(b$periodo >= "2020-03" & b$periodo <= "2020-12")
n <- nrow(b)

# Desplaza una serie h períodos (h > 0 adelanta, h < 0 rezaga)
mover <- function(x, h) if (h >= 0) c(x[(1+h):n], rep(NA, h)) else c(rep(NA, -h), x[1:(n+h)])

# Errores estándar de Newey-West
newey_west <- function(m, L) {
  X <- model.matrix(m); e <- resid(m); nn <- nrow(X)
  S <- crossprod(X*e)
  for (l in 1:L) {
    G <- crossprod(X[(l+1):nn, , drop = FALSE]*e[(l+1):nn], X[1:(nn-l), , drop = FALSE]*e[1:(nn-l)])
    S <- S + (1 - l/(L+1))*(G + t(G))
  }
  B <- solve(crossprod(X))
  sqrt(diag(B %*% S %*% B))
}

H <- 24
res <- data.frame(h = 0:H, b_vol = NA, se_vol = NA, b_emb = NA, se_emb = NA, obs = NA)
for (h in 0:H) {
  d <- data.frame(dy     = mover(b$y, h) - mover(b$y, -1),
                  lvol   = b$lvol,  lembi  = b$lembi,
                  dy1    = mover(b$y, -1) - mover(b$y, -2),
                  dy2    = mover(b$y, -2) - mover(b$y, -3),
                  lvol1  = mover(b$lvol, -1), lembi1 = mover(b$lembi, -1),
                  # descarta las ventanas que tocan la pandemia
                  covid  = sapply(1:n, function(i) max(b$covid[max(1, i-1):min(n, i+h)])))
  d <- na.omit(d[d$covid == 0, ])
  m <- lm(dy ~ lvol + lembi + dy1 + dy2 + lvol1 + lembi1, data = d)
  se <- newey_west(m, h + 1)
  res[h+1, 2:6] <- c(coef(m)["lvol"], se["lvol"], coef(m)["lembi"], se["lembi"], nrow(d))
}

# Respuestas a +1 desvío estándar de cada variable
s_vol <- sd(b$lvol[b$covid == 0], na.rm = TRUE)
s_emb <- sd(b$lembi[b$covid == 0], na.rm = TRUE)
print(round(res, 2))
write.csv(res, file.path(dir_datos, "resultados_proyecciones_locales.csv"), row.names = FALSE)

png(file.path(dir_fig, "fig2_proyecciones_locales.png"), width = 2200, height = 1000, res = 250)
par(mfrow = c(1, 2), mar = c(4, 4.5, 3, 1), las = 1)
panel <- function(beta, se, s, titulo, col) {
  m <- beta*s; lo <- (beta - 1.645*se)*s; hi <- (beta + 1.645*se)*s
  plot(res$h, m, type = "n", ylim = range(lo, hi, 0), xlab = "Meses después del shock",
       ylab = "EMAE, % acumulado", main = titulo, cex.main = 0.95)
  polygon(c(res$h, rev(res$h)), c(lo, rev(hi)), col = adjustcolor(col, 0.2), border = NA)
  abline(h = 0, col = "grey40"); lines(res$h, m, lwd = 2.2, col = col)
}
panel(res$b_vol, res$se_vol, s_vol, "A. Volatilidad del riesgo país (+1 desvío)\ncontrolando por el nivel", "#C55A11")
panel(res$b_emb, res$se_emb, s_emb, "B. Nivel del riesgo país (+1 desvío)\ncontrolando por la volatilidad", "#1F3A68")
dev.off()
