:- module(z3_sat_test, [sat_int/0, unsat_int/0, model_int/0, model_negative/0,
    model_rational/0, model_bool/0, unsat_no_model/0, completion/0, vars/0],
    [assertions]).

:- use_module(ciao_z3(z3_sat)).

% (variables are '$VAR'(Name); names differ between tests of
% different sorts, since declarations are global)

:- test sat_int + not_fails.
sat_int :-
    X = '$VAR'(si_x),
    z3_sat([X > 0, X < 2], [(X,int)]).

:- test unsat_int + not_fails.
unsat_int :-
    X = '$VAR'(ui_x),
    z3_unsat([X > 0, X < 1], [(X,int)]),
    \+ z3_sat([X > 0, X < 1], [(X,int)]).

:- test model_int + not_fails.
model_int :-
    X = '$VAR'(mi_x), Y = '$VAR'(mi_y),
    z3_model_keepsubst([X + Y = 3, X >= 1, Y >= 1, X =< 1], [(X,int),(Y,int)], M),
    get_value_as_term(M, X, 1),
    get_value_as_term(M, Y, 2),
    get_value_as_term(M, X + Y, 3),
    true_in_model(X + Y = 3, M),
    \+ true_in_model(X = 2, M).

:- test model_negative + not_fails.
model_negative :-
    X = '$VAR'(mn_x),
    z3_model_keepsubst([X = -5], [(X,int)], M),
    get_value_as_term(M, X, -5).

:- test model_rational + not_fails.
model_rational :-
    R = '$VAR'(mr_r),
    z3_model_keepsubst([2*R = 1], [(R,real)], M),
    get_value_as_term(M, R, 1/2).

:- test model_bool + not_fails.
model_bool :-
    B = '$VAR'(mb_b), C = '$VAR'(mb_c),
    z3_model_keepsubst([B, neg(C)], [(B,bool),(C,bool)], M),
    get_value_as_term(M, B, true),
    get_value_as_term(M, C, false),
    true_in_model(B, M),
    \+ true_in_model(C, M).

:- test unsat_no_model + not_fails.
unsat_no_model :-
    X = '$VAR'(un_x),
    \+ z3_model([X > 0, X < 0], [(X,int)], _).

% A variable that the model leaves out: a value only with completion
:- test completion + not_fails.
completion :-
    X = '$VAR'(c_x), Z = '$VAR'(c_z),
    z3_model([X >= 0], [(X,int),(Z,int)], M0),
    catch((get_value_as_term(M0, Z, _), fail), error(z3_no_value(_), _), true),
    z3_model_keepsubst([X >= 0], [(X,int),(Z,int)], M1),
    get_value_as_term(M1, Z, V),
    integer(V).

:- test vars + not_fails.
vars :-
    z3_vars([a,b], int, VTs),
    VTs == [(a,int),(b,int)].
