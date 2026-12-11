function residual = dynamic_resid(T, y, x, params, steady_state, it_, T_flag)
% function residual = dynamic_resid(T, y, x, params, steady_state, it_, T_flag)
%
% File created by Dynare Preprocessor from .mod file
%
% Inputs:
%   T             [#temp variables by 1]     double   vector of temporary terms to be filled by function
%   y             [#dynamic variables by 1]  double   vector of endogenous variables in the order stored
%                                                     in M_.lead_lag_incidence; see the Manual
%   x             [nperiods by M_.exo_nbr]   double   matrix of exogenous variables (in declaration order)
%                                                     for all simulation periods
%   steady_state  [M_.endo_nbr by 1]         double   vector of steady state values
%   params        [M_.param_nbr by 1]        double   vector of parameter values in declaration order
%   it_           scalar                     double   time period for exogenous variables for which
%                                                     to evaluate the model
%   T_flag        boolean                    boolean  flag saying whether or not to calculate temporary terms
%
% Output:
%   residual
%

if T_flag
    T = RBC_SOE_vol.dynamic_resid_tt(T, y, x, params, steady_state, it_);
end
residual = zeros(19, 1);
lhs = y(8);
rhs = T(1)*T(7);
residual(1) = lhs - rhs;
lhs = y(9);
rhs = y(10)-(1-params(5))*y(1);
residual(2) = lhs - rhs;
lhs = y(19);
rhs = y(1)*T(8);
residual(3) = lhs - rhs;
lhs = y(8)+y(12);
rhs = y(19)+y(9)+y(7)+(1+y(3))*y(2);
residual(4) = lhs - rhs;
lhs = y(11)^(params(3)-1);
rhs = T(3)/T(4);
residual(5) = lhs - rhs;
lhs = y(16);
rhs = T(5)^(-params(1));
residual(6) = lhs - rhs;
lhs = y(16);
rhs = (1+y(13))*params(2)*y(28);
residual(7) = lhs - rhs;
lhs = y(16)*(1+params(6)*(y(10)/y(1)-1));
rhs = params(2)*y(28)*T(9);
residual(8) = lhs - rhs;
lhs = y(13);
rhs = params(8)+params(7)*(exp((y(12)-params(10))/params(12))-1)+exp(exp(y(17))-1)-1;
residual(9) = lhs - rhs;
lhs = y(17);
rhs = params(17)*y(5)+exp(y(18))*x(it_, 2);
residual(10) = lhs - rhs;
lhs = y(18);
rhs = (1-params(19))*params(18)+params(19)*y(6)+params(20)*x(it_, 3);
residual(11) = lhs - rhs;
lhs = y(14);
rhs = params(15)*y(4)+params(16)*x(it_, 1);
residual(12) = lhs - rhs;
lhs = y(15);
rhs = exp(y(14));
residual(13) = lhs - rhs;
lhs = y(20);
rhs = y(8)-y(7)-y(9)-y(19);
residual(14) = lhs - rhs;
lhs = y(21);
rhs = y(20)*100/y(8);
residual(15) = lhs - rhs;
lhs = y(22);
rhs = 100*log(y(8));
residual(16) = lhs - rhs;
lhs = y(23);
rhs = 100*log(y(7));
residual(17) = lhs - rhs;
lhs = y(24);
rhs = 100*log(y(9));
residual(18) = lhs - rhs;
lhs = y(25);
rhs = 100*log(y(11));
residual(19) = lhs - rhs;

end
