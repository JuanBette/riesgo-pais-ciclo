function T = dynamic_g1_tt(T, y, x, params, steady_state, it_)
% function T = dynamic_g1_tt(T, y, x, params, steady_state, it_)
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

assert(length(T) >= 28);

T = RBC_SOE_vol.dynamic_resid_tt(T, y, x, params, steady_state, it_);

T(10) = getPowerDeriv(T(5),(-params(1)),1);
T(11) = getPowerDeriv(y(1),params(4),1);
T(12) = y(15)*T(11);
T(13) = (-y(10))/(y(1)*y(1));
T(14) = 2*(y(10)/y(1)-1);
T(15) = T(2)*T(13)*T(14);
T(16) = 1/y(1);
T(17) = T(2)*T(14)*T(16);
T(18) = (-y(27))/(y(10)*y(10));
T(19) = y(10)*y(27)*params(6)*T(18)-y(27)*params(6)*(y(27)/y(10)-1);
T(20) = 2*(y(27)/y(10)-1);
T(21) = (-(params(4)*y(26)))/(y(10)*y(10))+T(19)/(y(10)*y(10))-T(2)*T(18)*T(20);
T(22) = 1/y(10);
T(23) = params(6)*(y(27)/y(10)-1)+y(27)*params(6)*T(22);
T(24) = getPowerDeriv(y(11),1-params(4),1);
T(25) = (-(y(8)*(1-params(4))))/(y(11)*y(11));
T(26) = (-(getPowerDeriv(y(11),params(3),1)/params(3)));
T(27) = exp((y(12)-params(10))/params(12))*1/params(12);
T(28) = (params(9)*(1+y(13))-params(9)*y(13))/((1+y(13))*(1+y(13)));

end
