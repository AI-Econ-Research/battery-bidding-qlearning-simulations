sets
* the players
i(*)
* the hours
t                /t_1*t_24/

;

alias(ib,i) ;
alias(tb,t) ;

parameters

* reference price and consumption
p0(t)
q0(t)
* parameters of the cost function of the fringe
cost1(t)
cost2(t)
* elasticity
epsilon
* storage flow bounds
W(i)
* storage capacity (size)
L(i)
;


* data reading
$CALL GDXXRW.EXE data.xlsx @data.txt
$GDXIN data.GDX
$LOAD i p0 q0 cost1 cost2 W L epsilon

$GDXIN

display W;
display L;

parameters
* parameters of the inverse demand function
alpha(t)
beta(t)
* parameters of the residual inverse demand function
alphapr(t)
betapr(t)
;

alpha(t) = p0(t) * (1+1/epsilon) ;
beta(t) = p0(t) / (q0(t) * epsilon) ;

alphapr(t) = cost1(t) + 2*cost2(t)*(alpha(t) - cost1(t))/(beta(t) + 2*cost2(t)) ;
betapr(t) = 2* beta(t)*cost2(t)/(beta(t) + 2*cost2(t)) ;

positive variables

* charging variable of the batteries
ch(t,i)
* withdrawing variable of the batteries
dch(t,i)
* production of the fringe
q(t)
* level of the batteries
lev(t,i)



variables
* trading operations of the battery operators in the market
b(t,i)
* the objective function, here the industry profits
wel

;

* initial conditions (starting of the day)
parameters
init_lev(i)
;

init_lev(i) = 0 ;
init_lev('i_1') = 0.5 * L('i_1') * W('i_1') ;
init_lev('i_2') = 0.5 * L('i_2') * W('i_2') ;
init_lev('i_3') = 0.5 * L('i_3') * W('i_3') ;

lev.fx(t,i)$(ord(t) = 1) = init_lev(i) ;
equations
* definition of the objective function
eq1
* constraints linking the market operations to the physical actions done on the storages
eq7(t,i)
* withdrawal flow constraints
eq8(t,i)
* charging flow constraints
eq9(t,i)
* state equations
eq10(t,i)
* storages size constraints
eq11(t,i)
eq12(i)



;



eq1..
         Wel -(
                 sum(t ,
                         (
                          alphapr(t) * (   sum(ib , b(t,ib) ) )
                           -  betapr(t) * (   sum(ib , b(t,ib) ) ) * (   sum(ib , b(t,ib) ) )


                         )
                 )
             )
         =e= 0
;



eq7(t,i)..
          (b(t,i) - dch(t,i) + ch(t,i) ) =e= 0
;

eq8(t,i)..
          -( dch(t,i) - W(i) ) =g= 0
;

eq9(t,i)..
          -( ch(t,i) - W(i) ) =g= 0
;

eq10(t,i)$( ord(t)>1 )..
          ( lev(t,i) - sum( tb$ ( ord(tb) = ord(t)-1 ) , lev(tb,i)  -  b(tb,i) )  ) =e= 0
;


eq11(t,i)..
          -( lev(t,i) - L(i)*W(i) ) =g= 0
;

* Physical daily cycle: end-of-hour-24 inventory equals start-of-day inventory.
eq12(i)..
          lev('t_24',i) - b('t_24',i) =e= init_lev(i)
;


option qcp = cplex ;
model ppc_optim / all /  ;

solve ppc_optim maximizing Wel using qcp ;

parameter price(t), profit(i), profit_tot, profit_dyn(t,i), x(t), Welfare_tot;
price(t) = alphapr(t) - betapr(t) * sum(ib, b.l(t,ib));
profit(i) = sum(t, price(t) * b.l(t,i));
profit_tot = sum(i, profit(i));
profit_dyn(t,i) = price(t) * b.l(t,i);
x(t) = (alpha(t) - cost1(t))/(beta(t) + 2*cost2(t))
       - beta(t)/(beta(t) + 2*cost2(t)) * sum(ib, b.l(t,ib));
Welfare_tot = sum(t,
  alpha(t) * (sum(ib, b.l(t,ib)) + x(t))
  - 0.5 * beta(t) * sqr(sum(ib, b.l(t,ib)) + x(t))
  - cost1(t) * x(t) - cost2(t) * sqr(x(t))
);

parameter level_after(t,i), terminal_after(i), terminal_gap(i), terminal_max_abs_gap;
level_after(t,i) = lev.l(t,i) - b.l(t,i);
terminal_after(i) = level_after('t_24',i);
terminal_gap(i) = terminal_after(i) - init_lev(i);
terminal_max_abs_gap = smax(i, abs(terminal_gap(i)));

file bench / 'benchmark_Cartel_half.csv' /;
put bench;
put 'metric,value' /;
put 'modelstat,' ppc_optim.modelstat:0:0 /;
put 'solvestat,' ppc_optim.solvestat:0:0 /;
put 'objective,' wel.l:0:10 /;
put 'profit_total,' profit_tot:0:10 /;
put 'welfare_total,' Welfare_tot:0:10 /;
put 'terminal_max_abs_gap,' terminal_max_abs_gap:0:12 /;
loop(i,
  put 'profit_', i.tl, ',' profit(i):0:10 /;
  put 'initial_level_', i.tl, ',' init_lev(i):0:10 /;
  put 'terminal_level_', i.tl, ',' terminal_after(i):0:10 /;
);
putclose bench;

file terminal_file / 'terminal_check_Cartel_half.csv' /;
put terminal_file;
put 'agent,initial_level,terminal_level,gap' /;
loop(i, put i.tl ',' init_lev(i):0:10 ',' terminal_after(i):0:10 ',' terminal_gap(i):0:12 /;);
putclose terminal_file;

file schedule_file / 'schedule_Cartel_half.csv' /;
put schedule_file;
put 'hour,agent,action,level_before,level_after,price,profit' /;
loop((t,i),
  put t.tl ',' i.tl ',' b.l(t,i):0:10 ',' lev.l(t,i):0:10 ','
      level_after(t,i):0:10 ',' price(t):0:10 ',' profit_dyn(t,i):0:10 /;
);
putclose schedule_file;

execute_unload 'sortie_Cartel_half.gdx';
