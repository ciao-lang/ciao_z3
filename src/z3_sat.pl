:- module(z3_sat, [
    z3_sat/2,
    z3_unsat/2,
    z3_model/3,
    z3_model_keepsubst/3,
    true_in_model/2,
    get_value_as_term/3,
    z3_vars/3
   ], [assertions, isomodes, doccomments, datafacts]).

%! \title Higher level interface to Z3 SMT solver
%
%  \module
%    See `z3_expr/3` code for the accepted expressions.  Variables are
%    `'$VAR'(Name)` terms, declared in each call with a list of
%    `(Var,Tau)` pairs (`Tau`: `int`, `real`, `bool` or
%    `array(Domain,Range)`).
%
%    All calls share one Z3 context, made on first use: the
%    declarations of `ciao_z3` are global (see `z3_declare/4`), as are
%    those of Yices for `yices2_sat` (in chclibs).  `z3_reset_memory/0`
%    (and so `z3_init/0` and `z3_exit/0`) invalidates it.

:- use_module(ciao_z3(ciao_z3)).

:- data sat_ctx/1.

% The context of z3_sat (made on first use)
ctx(Ctx) :-
    ( current_fact(sat_ctx(Ctx0)) ->
        Ctx = Ctx0
    ; z3_mk_context(Ctx),
      assertz_fact(sat_ctx(Ctx))
    ).

%! z3_sat(E, Vars): `E` is satisfiable (`Vars`: list of `(Var,Tau)`)
z3_sat(E, Vars) :-
    check_formula(E, Vars, true).

%! z3_unsat(E, Vars): `E` is unsatisfiable (`Vars`: list of `(Var,Tau)`)
z3_unsat(E, Vars) :-
    check_formula(E, Vars, false).

% (fails for both when Z3 answers unknown)
check_formula(E, Vars, LBool) :-
    ctx(Ctx),
    declare_vars(Vars, Ctx),
    z3_expr(Ctx, E, T),
    new_solver(Ctx, T, S),
    z3_solver_check(Ctx, S, LBool0),
    z3_solver_dec_ref(Ctx, S),
    LBool = LBool0.

% A solver with the assertion T (its reference is the caller's)
new_solver(Ctx, T, S) :-
    z3_mk_solver(Ctx, S),
    z3_solver_inc_ref(Ctx, S),
    z3_solver_assert(Ctx, S, T).

%! z3_model(E, Vars, M): `M` is a model of `E`; a variable that the
%  model leaves out has no value in it (see `get_value_as_term/3`)
z3_model(E, Vars, M) :-
    model_(E, Vars, 0, M).

%! z3_model_keepsubst(E, Vars, M): `M` is a model of `E`, where every
%  variable has a value (Z3's model completion)
z3_model_keepsubst(E, Vars, M) :-
    model_(E, Vars, 1, M).

% (the model is kept for the rest of the process, as in yices2_sat)
model_(E, Vars, Completion, z3_model(Model, Completion)) :-
    ctx(Ctx),
    declare_vars(Vars, Ctx),
    z3_expr(Ctx, E, T),
    new_solver(Ctx, T, S),
    z3_solver_check(Ctx, S, LBool),
    ( LBool == true ->
        z3_solver_get_model(Ctx, S, Model),
        z3_model_inc_ref(Ctx, Model),
        z3_solver_dec_ref(Ctx, S)
    ; z3_solver_dec_ref(Ctx, S),
      fail
    ).

%! true_in_model(E, M): the formula `E` is true in the model `M`
true_in_model(E, z3_model(Model, Completion)) :-
    ctx(Ctx),
    z3_expr(Ctx, E, T),
    z3_model_eval(Ctx, Model, T, Completion, V, 1),
    z3_get_bool_value(Ctx, V, true).

%! get_value_as_term(M, E, Value): `Value` is the value of the
%  expression `E` in the model `M`: an integer, a rational `A/B`, or
%  `true` or `false` (as in the expressions of `z3_expr/3`); an error
%  when it has none (e.g., a variable that `M` leaves out, or an
%  irrational number)
get_value_as_term(z3_model(Model, Completion), E, Value) :-
    ctx(Ctx),
    z3_expr(Ctx, E, T),
    ( z3_model_eval(Ctx, Model, T, Completion, V, 1) ->
        value_term(Ctx, V, Value)
    ; throw(error(z3_no_value(E), get_value_as_term/3))
    ).

value_term(Ctx, V, Value) :-
    ( z3_get_bool_value(Ctx, V, B), B \== undef ->
        Value = B
    ; z3_is_numeral_ast(Ctx, V) ->
        z3_get_numeral_string(Ctx, V, Str),
        numeral_value(Str, Value)
    ; z3_term_to_string(Ctx, V, Str),
      atom_codes(A, Str),
      throw(error(z3_no_value(A), get_value_as_term/3))
    ).

% "N" or "N/D"
numeral_value(Str, Value) :-
    ( split_slash(Str, NStr, DStr) ->
        number_codes(N, NStr),
        number_codes(D, DStr),
        Value = N/D
    ; number_codes(Value, Str)
    ).

split_slash([0'/|D], [], D) :- !.
split_slash([C|Cs], [C|N], D) :-
    split_slash(Cs, N, D).

declare_vars([(V,Tau)|Vars], Ctx) :- !,
    nonvar(V), V = '$VAR'(Name),
    z3_declare_var(Tau, Ctx, Name),
    declare_vars(Vars, Ctx).
declare_vars([], _).

z3_declare_var(real, Ctx, V) :- z3_declare_real(Ctx, V).
z3_declare_var(int, Ctx, V) :- z3_declare_int(Ctx, V).
z3_declare_var(bool, Ctx, V) :- z3_declare_bool(Ctx, V).
z3_declare_var(array(Domain, Range), Ctx, V) :-
    z3_declare_array(Ctx, Domain, Range, V).

%! z3_vars(Vs, Tau, VTs): `VTs` pairs each variable of `Vs` with `Tau`
z3_vars([], _Type, []).
z3_vars([V|Vs], Type, [(V,Type)|VTs]):-
    z3_vars(Vs, Type, VTs).
