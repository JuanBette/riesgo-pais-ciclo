function T = dynamic_g2_tt(T, y, x, params, steady_state, it_)
% function T = dynamic_g2_tt(T, y, x, params, steady_state, it_)
%
% File created by Dynare Preprocessor from .mod file
%
% Inputs:
%   T             [#temp variables by 1]     double  vector of temporary terms to be filled by function
%   y             [#dynamic variables by 1]  double  vector of endogenous variables in the order stored
%                                                    in M_.lead_lag_incidence; see the Manual
%   x             [nperiods by M_.exo_nbr]   double  matrix of exogenous variables (in declaration order)
%                                                    for all simulation periods
%   steady_state  [M_.endo_nbr by 1]         double  vector of steady state values
%   params        [M_.param_nbr by 1]        double  vector of parameter values in declaration order
%   it_           scalar                     double  time period for exogenous variables for which
%                                                    to evaluate the model
%
% Output:
%   T           [#temp variables by 1]       double  vector of temporary terms
%

assert(length(T) >= 44);

T = RBC_SOE_vol.dynamic_g1_tt(T, y, x, params, steady_state, it_);

T(29) = getPowerDeriv(y(1),params(4),2);
T(30) = y(15)*T(29);
T(31) = getPowerDeriv(y(11),1-params(4),2);
T(32) = (-((-y(10))*(y(1)+y(1))))/(y(1)*y(1)*y(1)*y(1));
T(33) = T(2)*(T(14)*T(32)+T(13)*2*T(13));
T(34) = (-1)/(y(1)*y(1));
T(35) = T(2)*(T(14)*T(34)+T(13)*2*T(16));
T(36) = (-((params(9)*(1+y(13))-params(9)*y(13))*(1+y(13)+1+y(13))))/((1+y(13))*(1+y(13))*(1+y(13))*(1+y(13)));
T(37) = getPowerDeriv(T(5),(-params(1)),2);
T(38) = (-(getPowerDeriv(y(11),params(3),2)/params(3)));
T(39) = (-((-y(27))*(y(10)+y(10))))/(y(10)*y(10)*y(10)*y(10));
T(40) = y(10)*y(27)*params(6)*T(39);
T(41) = (-((-(params(4)*y(26)))*(y(10)+y(10))))/(y(10)*y(10)*y(10)*y(10))+(y(10)*y(10)*T(40)-T(19)*(y(10)+y(10)))/(y(10)*y(10)*y(10)*y(10))-T(2)*(T(20)*T(39)+T(18)*2*T(18));
T(42) = (-1)/(y(10)*y(10));
T(43) = (y(10)*(params(6)*T(18)+y(27)*params(6)*T(42))-T(23))/(y(10)*y(10))-T(2)*(T(20)*T(42)+T(18)*2*T(22));
T(44) = exp(y(17))*exp(exp(y(17))-1)+exp(y(17))*exp(y(17))*exp(exp(y(17))-1);

end
