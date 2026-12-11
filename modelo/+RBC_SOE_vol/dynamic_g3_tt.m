function T = dynamic_g3_tt(T, y, x, params, steady_state, it_)
% function T = dynamic_g3_tt(T, y, x, params, steady_state, it_)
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

assert(length(T) >= 47);

T = RBC_SOE_vol.dynamic_g2_tt(T, y, x, params, steady_state, it_);

T(45) = (y(1)*y(1)*y(1)*y(1)*(-(2*(-y(10))))-(-((-y(10))*(y(1)+y(1))))*(y(1)*y(1)*(y(1)+y(1))+y(1)*y(1)*(y(1)+y(1))))/(y(1)*y(1)*y(1)*y(1)*y(1)*y(1)*y(1)*y(1));
T(46) = getPowerDeriv(T(5),(-params(1)),3);
T(47) = (y(10)*y(10)*y(10)*y(10)*(-(2*(-y(27))))-(-((-y(27))*(y(10)+y(10))))*(y(10)*y(10)*(y(10)+y(10))+y(10)*y(10)*(y(10)+y(10))))/(y(10)*y(10)*y(10)*y(10)*y(10)*y(10)*y(10)*y(10));

end
