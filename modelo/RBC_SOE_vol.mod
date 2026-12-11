// =====================================================================
// RBC_SOE_vol.mod
// RBC de pequena economia abierta con capital de trabajo y
// volatilidad estocastica de la prima de riesgo
// Base: RBC_SOE de la practica (UCEMA) + prima por deuda y shock de riesgo pais
// de Garcia-Cicco, Pancrazi y Uribe (2010) + volatilidad de
// Fernandez-Villaverde et al. (2011).
// Frecuencia: ANUAL. Calibracion: la de la practica para Argentina.
//
// Uso (Dynare 4.6 o posterior):
//       dynare RBC_SOE_vol                  -> con capital de trabajo, volatilidad FV (2011)
//       dynare RBC_SOE_vol -DCAPTRAB=0      -> sin capital de trabajo
//       dynare RBC_SOE_vol -DVOL=2026       -> volatilidad calibrada con EMBI 2006-2026
// =====================================================================

@#ifndef CAPTRAB
  @#define CAPTRAB = 1
@#endif
@#ifndef VOL
  @#define VOL = 2011
@#endif

var
    c y inv k h d r      // consumo, producto, inversion, capital, horas, deuda, tasa
    a A                  // log PTF y PTF
    mu                   // utilidad marginal del consumo (GHH)
    m                    // shock (log) a la prima de riesgo: NIVEL
    sig                  // log del desvio del shock de prima: VOLATILIDAD
    adj tb tb_y          // costo de ajuste, balanza comercial, tb/y (%)
    y_pct c_pct inv_pct h_pct
;

varexo eps_a u_m u_sig;

parameters sigma beta omega alpha delta phi psi1 rstar eta_k dbar dy ybar kh_ss h_ss
           rho_a sig_a rho_m sig_bar rho_sig eta_sig;

// ---- Calibracion de la practica (Argentina, anual) ----
sigma = 2;          // aversion al riesgo
omega = 1.6;        // GHH: Frisch = 1/(omega-1)
alpha = 0.32;       // participacion del capital
delta = 0.1255;     // depreciacion
rstar = 0.10;       // tasa mundial
beta  = 1/(1+rstar);
dy    = 0.037;      // deuda / PIB de estado estacionario
phi   = 5.6;        // costo de ajuste del capital
psi1  = 1.4;        // sensibilidad de la prima a la deuda
rho_a = 0.84;  sig_a = 0.032;     // PTF
@#if CAPTRAB == 1
eta_k = 0.42;       // capital de trabajo (fraccion de la masa salarial)
@#else
eta_k = 0;
@#endif

// ---- Proceso del riesgo pais ----
@#if VOL == 2011
rho_m   = 0.91;        // persistencia del shock de prima
sig_bar = log(0.12);   // desvio medio del shock: 12 pp
rho_sig = 0.476;       // Fernandez-Villaverde et al. (2011), Argentina, pasado a anual
eta_sig = 1.19;
@#else
rho_m   = 0.627;       // EMBI Argentina 2006-2026 (AR(1) mensuales pasados a anual; 05_calibracion_riesgo_pais.R)
sig_bar = -3.72;
rho_sig = 0.038;
eta_sig = 0.77;
@#endif

// dbar consistente con d/y = 0.037 (el producto de EE no depende de d)
kh_ss = ((rstar+delta)/alpha)^(1/(alpha-1));
h_ss  = ((1-alpha)*kh_ss^alpha/(1+eta_k*rstar/(1+rstar)))^(1/(omega-1));
ybar  = kh_ss^alpha*h_ss;      // producto de estado estacionario
dbar  = dy*ybar;

predetermined_variables k;

model;
    // (1) Tecnologia
    y = A*k^alpha*h^(1-alpha);
    // (2) Acumulacion de capital
    inv = k(+1) - (1-delta)*k;
    // (3) Costo de ajuste (forma de GPU)
    adj = (phi/2)*(k(+1)/k - 1)^2*k;
    // (4) Restriccion de recursos (convencion de la practica)
    y + d = c + inv + adj + (1+r(-1))*d(-1);
    // (5) Mercado de trabajo con capital de trabajo:
    //     oferta GHH h^(omega-1) = w ; demanda w*(1+eta_k*r/(1+r)) = (1-alpha)y/h
    h^(omega-1) = (1-alpha)*y/h / (1 + eta_k*r/(1+r));
    // (6) Utilidad marginal GHH
    mu = (c - h^omega/omega)^(-sigma);
    // (7) Euler de la deuda
    mu = beta*(1+r)*mu(+1);
    // (8) Euler del capital
    mu*(1 + phi*(k(+1)/k - 1)) = beta*mu(+1)*(alpha*y(+1)/k(+1) + 1 - delta
         + phi*(k(+2)/k(+1) - 1)*k(+2)/k(+1) - (phi/2)*(k(+2)/k(+1) - 1)^2);
    // (9) Tasa (GPU 2010): r = r* + psi*[exp((d - dbar)/ybar) - 1] + exp(mu - 1) - 1,  con mu = exp(m)
    r = rstar + psi1*(exp((d - dbar)/ybar) - 1) + exp(exp(m) - 1) - 1;
    // (10) Shock de prima con volatilidad estocastica (FV 2011)
    m = rho_m*m(-1) + exp(sig)*u_m;
    // (11) Volatilidad
    sig = (1-rho_sig)*sig_bar + rho_sig*sig(-1) + eta_sig*u_sig;
    // (12) PTF
    a = rho_a*a(-1) + sig_a*eps_a;
    A = exp(a);
    // (13) Balanza comercial
    tb   = y - c - inv - adj;
    tb_y = 100*tb/y;
    // (14) Variables en % (IRF)
    y_pct   = 100*log(y);
    c_pct   = 100*log(c);
    inv_pct = 100*log(inv);
    h_pct   = 100*log(h);
end;

steady_state_model;
    a = 0; A = 1; m = 0; sig = sig_bar;
    r = rstar; d = dbar;
    kh = ((rstar+delta)/alpha)^(1/(alpha-1));
    h  = ((1-alpha)*kh^alpha/(1+eta_k*rstar/(1+rstar)))^(1/(omega-1));
    k  = kh*h;
    y  = k^alpha*h^(1-alpha);
    inv = delta*k; adj = 0;
    c  = y - inv - rstar*dbar;
    mu = (c - h^omega/omega)^(-sigma);
    tb = rstar*dbar; tb_y = 100*tb/y;
    y_pct = 100*log(y); c_pct = 100*log(c); inv_pct = 100*log(inv); h_pct = 100*log(h);
end;

shocks;
    var eps_a; stderr 1;
    var u_m;   stderr 1;
    var u_sig; stderr 1;
end;

steady;
check;

// Tercer orden: con primer orden la volatilidad no tiene efecto (equivalencia cierta).
// A tercer orden las IRF son simuladas: se fija la semilla para que sean replicables.
set_dynare_seed(1);
stoch_simul(order=3, pruning, irf=12, replic=30000) y_pct c_pct inv_pct h_pct tb_y r;
