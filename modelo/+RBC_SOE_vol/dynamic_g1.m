function g1 = dynamic_g1(T, y, x, params, steady_state, it_, T_flag)
% function g1 = dynamic_g1(T, y, x, params, steady_state, it_, T_flag)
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
%   g1
%

if T_flag
    T = RBC_SOE_vol.dynamic_g1_tt(T, y, x, params, steady_state, it_);
end
g1 = zeros(19, 31);
g1(1,8)=1;
g1(1,1)=(-(T(1)*T(12)));
g1(1,11)=(-(T(7)*T(24)));
g1(1,15)=(-(T(1)*T(6)));
g1(2,9)=1;
g1(2,1)=1-params(5);
g1(2,10)=(-1);
g1(3,1)=(-(T(8)+y(1)*T(15)));
g1(3,10)=(-(y(1)*T(17)));
g1(3,19)=1;
g1(4,7)=(-1);
g1(4,8)=1;
g1(4,9)=(-1);
g1(4,2)=(-(1+y(3)));
g1(4,12)=1;
g1(4,3)=(-y(2));
g1(4,19)=(-1);
g1(5,8)=(-((1-params(4))/y(11)/T(4)));
g1(5,11)=getPowerDeriv(y(11),params(3)-1,1)-T(25)/T(4);
g1(5,13)=(-((-(T(3)*T(28)))/(T(4)*T(4))));
g1(6,7)=(-T(10));
g1(6,11)=(-(T(10)*T(26)));
g1(6,16)=1;
g1(7,13)=(-(params(2)*y(28)));
g1(7,16)=1;
g1(7,28)=(-((1+y(13))*params(2)));
g1(8,26)=(-(params(2)*y(28)*params(4)/y(10)));
g1(8,1)=y(16)*params(6)*T(13);
g1(8,10)=y(16)*params(6)*T(16)-params(2)*y(28)*T(21);
g1(8,27)=(-(params(2)*y(28)*(T(23)/y(10)-T(2)*T(20)*T(22))));
g1(8,16)=1+params(6)*(y(10)/y(1)-1);
g1(8,28)=(-(params(2)*T(9)));
g1(9,12)=(-(params(7)*T(27)));
g1(9,13)=1;
g1(9,17)=(-(exp(y(17))*exp(exp(y(17))-1)));
g1(10,5)=(-params(17));
g1(10,17)=1;
g1(10,18)=(-(exp(y(18))*x(it_, 2)));
g1(10,30)=(-exp(y(18)));
g1(11,6)=(-params(19));
g1(11,18)=1;
g1(11,31)=(-params(20));
g1(12,4)=(-params(15));
g1(12,14)=1;
g1(12,29)=(-params(16));
g1(13,14)=(-exp(y(14)));
g1(13,15)=1;
g1(14,7)=1;
g1(14,8)=(-1);
g1(14,9)=1;
g1(14,19)=1;
g1(14,20)=1;
g1(15,8)=(-((-(y(20)*100))/(y(8)*y(8))));
g1(15,20)=(-(100/y(8)));
g1(15,21)=1;
g1(16,8)=(-(100*1/y(8)));
g1(16,22)=1;
g1(17,7)=(-(100*1/y(7)));
g1(17,23)=1;
g1(18,9)=(-(100*1/y(9)));
g1(18,24)=1;
g1(19,11)=(-(100*1/y(11)));
g1(19,25)=1;

end
