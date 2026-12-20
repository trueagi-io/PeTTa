:- use_module(library(nb_set), [empty_nb_set/1, add_nb_set/3]).
:- use_module(library(terms), [term_factorized/3]).
:- use_module(library(pairs), [map_list_to_pairs/3, group_pairs_by_key/2, pairs_values/2]).

%Pattern matching, structural and functional/relational constraints on arguments:
constrain_args(X, X, []) :- (var(X); atomic(X)), !.
constrain_args([F, A, B], Out, Goals) :- nonvar(F),
                                         F == cons,
                                         constrain_args(A, A1, G1),
                                         constrain_args(B, B1, G2),
                                         Out = [A1|B1],
                                         append(G1, G2, Goals), !.
constrain_args([F|Args], Var, Goals) :- atom(F),
                                        fun(F), !,
                                        translate_expr([F|Args], GoalsExpr, Var),
                                        flatten(GoalsExpr, Goals).
constrain_args(In, Out, Goals) :- maplist(constrain_args, In, Out, NestedGoalsList),
                                  flatten(NestedGoalsList, Goals), !.

%Flatten (= Head Body) MeTTa function into Prolog Clause. The equation is the source
%unit of the lambdas in its body. Its head fixes the arity: a function the body
%returns is a value of the call, so the body's choices and effects happen once per call.
translate_clause(Input, (Head :- BodyConj)) :- Input = [=, HeadExpr, BodyExpr],
                                               translating(unit(HeadExpr, BodyExpr, _),
                                                           translate_clause(Input, (Head :- BodyConj), true)).
translate_clause(Input, (Head :- BodyConj), ConstrainArgs) :-
                                               Input = [=, [F|Args0], BodyExpr],
                                               ( ConstrainArgs -> maplist(constrain_args, Args0, Args1, GoalsA),
                                                                  flatten(GoalsA,GoalsPrefix)
                                                                ; Args1 = Args0, GoalsPrefix = [] ),
                                               length(Args0, N),
                                               ( declared_output_type(F, 'Atom')
                                                 -> GoalsBody = [],
                                                    Out = BodyExpr
                                                  ; declared_arrow_result(F, N, Type)
                                                 -> translate_expr(BodyExpr, GoalsValue, Value),
                                                    arrow_adapter(Type, _),
                                                    append(GoalsValue, [checked_result(Type, Value, Out)], GoalsBody)
                                                  ; translate_expr(BodyExpr, GoalsBody, Out) ),
                                               append(Args1, [Out], FinalArgs),
                                               Head =.. [F|FinalArgs],
                                               length(FinalArgs, CompiledArity),
                                               (arity(F, CompiledArity) -> true ; assertz(arity(F, CompiledArity))),
                                               append(GoalsPrefix, GoalsBody, Goals),
                                               goals_list_to_conj(Goals, BodyConj).

%Translate within a source unit (an equation or a query), restoring the enclosing one:
translating(Unit, Goal) :- ( nb_current(petta_translation, Previous) -> true ; Previous = '$absent' ),
                           setup_call_cleanup(nb_linkval(petta_translation, Unit), once(Goal),
                                              ( Previous == '$absent' -> nb_delete(petta_translation)
                                                                       ; nb_linkval(petta_translation, Previous) )).

%Record atoms compiled as plain symbol heads, so late function registrations can be flagged:
:- dynamic symbol_head/1.
note_symbol_head(HV) :- atom(HV), \+ symbol_head(HV), !, assertz(symbol_head(HV)).
note_symbol_head(_).

%Print compiled clause:
maybe_print_compiled_clause(_, _, _) :- silent(true), !.
maybe_print_compiled_clause(Label, FormTerm, Clause) :-
    swrite(FormTerm, FormStr),
    format("\e[33m-->  ~w  -->~n\e[36m~w~n\e[33m--> prolog clause -->~n\e[32m", [Label, FormStr]),
    portray_clause(current_output, Clause),
    format("\e[33m^^^^^^^^^^^^^^^^^^^^^~n\e[0m").

%Conjunction builder, turning goals list to a flat conjunction:
goals_list_to_conj([], true)      :- !.
goals_list_to_conj([G], G)        :- !.
goals_list_to_conj([G|Gs], (G,R)) :- goals_list_to_conj(Gs, R).

resolve_memoization(Fun, Args, Out, Goal) :-
    ( metta_memoized_dispatch_call(Fun, Args, Out, Goal)
    -> true
    ; append(Args, [Out], DirectArgs),
      Goal =.. [Fun|DirectArgs]
    ).
incomplete_application_kind(Fun, Arity, partial) :- ( arity(Fun, KnownArity), KnownArity >= Arity
                                                     ; \+ arity(Fun, _) ), !.
incomplete_application_kind(_, _, overapplied).

throw_function_overapplication(Fun, ActualInputArity) :-
    findall(InputArity, (arity(Fun, Arity), InputArity is Arity - 1), InputArities),
    sort(InputArities, KnownInputArities),
    throw(error(domain_error(function_input_arities(Fun, KnownInputArities), ActualInputArity), none)).

% Runtime dispatcher: call F if it's a registered fun/1, else keep as list:
reduce([F|Args], Out) :- nonvar(F), atom(F), fun(F)
                         -> % --- Case 1: callable predicate ---
                            length(Args, N),
                            Arity is N + 1,
                            ( current_predicate(F/Arity) , \+ (current_op(_, _, F), Arity =< 2)
                              -> resolve_memoization(F, Args, Out, Goal),
                                 catch(call(Goal), _, fail)
                            ; incomplete_application_kind(F, Arity, partial)
                              -> Out = partial(F,Args)
                            ; throw_function_overapplication(F, N) )
                          ; % --- Case 2: partial closure ---
                            compound(F), F = partial(Base, Bound) -> append(Bound, Args, NewArgs),
                                                                     reduce([Base|NewArgs], Out)
                          ; % --- Case 3: leave unevaluated ---
                            Out = [F|Args],
                            \+ cyclic_term(Out).

%Calling reduce from aggregate function foldall needs this argument wrapping
agg_reduce(AF, Acc, Val, NewAcc) :- reduce([AF, Acc, Val], NewAcc).

%Combined expr translation to goals list
translate_expr_to_conj(Input, Conj, Out) :- translate_expr_to_conj(Input, Conj, Out, _).
translate_expr_to_conj(Input, Conj, Out, Evidence) :- translate_expr(Input, Goals, Out, Evidence),
                                                      goals_list_to_conj(Goals, Conj).

%Special stream operation rewrite rules before main translation
rewrite_streamops(['trace!', Arg1, Arg2],
                  [progn, ['println!', Arg1], Arg2]).
rewrite_streamops([unique, Arg],
                  [call, [superpose, ['unique-atom', [collapse, Arg]]]]).
rewrite_streamops(['alpha-unique', Arg],
                  [call, [superpose, ['alpha-unique-atom', [collapse, Arg]]]]).
rewrite_streamops([union, [superpose|A], [superpose|B]],
                  [call, [superpose, ['union-atom', [collapse, [superpose|A]],
                                                    [collapse, [superpose|B]]]]]).
rewrite_streamops([intersection, [superpose|A], [superpose|B]],
                  [call, [superpose, ['intersection-atom', [collapse, [superpose|A]],
                                                           [collapse, [superpose|B]]]]]).
rewrite_streamops([subtraction, [superpose|A], [superpose|B]],
                  [call, [superpose, ['subtraction-atom', [collapse, [superpose|A]],
                                                          [collapse, [superpose|B]]]]]).
rewrite_streamops(X, X).

%Guarded stream ops rewrite rule application, successfully avoiding copy_term:
safe_rewrite_streamops(In, Out) :- ( compound(In), In = [Op|_], atom(Op) -> rewrite_streamops(In, Out)
                                                                          ; Out = In).

%Turn MeTTa code S-expression into goals list:
translate_expr(In, Goals, Out) :- translate_expr(In, Goals, Out, _).
translate_expr(X, [], X, none)          :- ((var(X) ; atomic(X)) ; X = partial(_,_)), !.
translate_expr([H0|T0], Goals, Out, Evidence) :-
        safe_rewrite_streamops([H0|T0],[H|T]),
        translate_expr(H, GsH, HV, HeadEvidence),
        %--- Translator rules ---:
        ( nonvar(HV), translator_rule(HV) -> ( catch(match('&self', [':', HV, TypeChain], TypeChain, TypeChain), _, fail)
                                               -> TypeChain = [->|Xs],
                                                  append(ArgTypes, [_], Xs),
                                                  translate_args_by_type(T, ArgTypes, GsT, T1)
                                                ; translate_args(T, GsT, T1) ),
                                             append(T1,[Gs],Args),
                                             HookCall =.. [HV|Args],
                                             call(HookCall),
                                             translate_expr(Gs, GsE, Out, Evidence),
                                             append([GsH,GsT,GsE],Goals)
        %--- Non-determinism ---:
        ; HV == superpose, T = [Args], is_list(Args) -> build_superpose_branches(Args, Out, Branches),
                                                        disj_list(Branches, Disj),
                                                        append(GsH, [Disj], Goals)
        ; HV == collapse, T = [E] -> translate_expr_to_conj(E, Conj, EV),
                                     append(GsH, [findall(EV, Conj, Out)], Goals)
        ; HV == cut, T = [] -> append(GsH, [(!)], Goals),
                               Out = true
        ; HV == test, T = [Expr, Expected] -> translate_expr_to_conj(Expr, Conj, Val),
                                              translate_expr(Expected, GsE, ExpVal),
                                              Goal1 = ( findall(Val, Conj, Results),
                                                        (Results = [Actual] -> true
                                                                             ; Actual = Results ) ),
                                              append(GsH, [Goal1], G1),
                                              append(G1, GsE, G2),
                                              append(G2, [test(Actual, ExpVal, Out)], Goals)
        ; HV == once, T = [X] -> translate_expr_to_conj(X, Conj, Out, Evidence),
                                 append(GsH, [once(Conj)], Goals)
        ; HV == hyperpose, T = [L]
          -> ( nonvar(L), is_list(L)
               -> build_hyperpose_branches(L, Branches),
                  append(GsH, [concurrent_and(member((Goal,Res), Branches), (call(Goal), Out = Res))], Goals)
               ; translate_expr(L, GsL, LV),
                 append(GsH, GsL, Inner),
                 append(Inner, [hyperpose_runtime(LV, Out)], Goals) )
        ; HV == with_mutex, T = [M,X] -> translate_expr_to_conj(X, Conj, Out, Evidence),
                                         append(GsH, [with_mutex(M,Conj)], Goals)
        ; HV == transaction, T = [X] -> translate_expr_to_conj(X, Conj, Out, Evidence),
                                        append(GsH, [transaction(Conj)], Goals)
        %--- Sequential execution ---:
        ; HV == progn, T = Exprs -> translate_progn(Exprs, GsList, Outs, Evidence),
                                    append(GsH, GsList, Tmp),
                                    last(Outs, Out),
                                    Goals = Tmp
        ; HV == prog1, T = Exprs -> Exprs = [First|Rest],
                                    translate_expr(First, GsF, Out, Evidence),
                                    translate_args(Rest, GsRest, _),
                                    append(GsH, GsF, Tmp1),
                                    append(Tmp1, GsRest, Goals)
        %--- Conditionals ---:
        ; HV == if, T = [Cond, Then] -> translate_expr_to_conj(Cond, ConC, Cv),
                                        translate_expr_to_conj(Then, ConT, Tv),
                                        build_branch(ConT, Tv, Out, BT),
                                        ( ConC == true -> append(GsH, [ ( Cv == true -> BT ) ], Goals)
                                                        ; append(GsH, [ ( ConC, ( Cv == true -> BT ) ) ], Goals) )
        ; HV == if, T = [Cond, Then, Else] -> translate_expr_to_conj(Cond, ConC, Cv),
                                              translate_expr_to_conj(Then, ConT, Tv),
                                              translate_expr_to_conj(Else, ConE, Ev),
                                              build_branch(ConT, Tv, Out, BT),
                                              build_branch(ConE, Ev, Out, BE),
                                              ( ConC == true -> append(GsH, [ (Cv == true -> BT ; BE) ], Goals)
                                                              ; append(GsH, [ (ConC, (Cv == true -> BT ; BE)) ], Goals) )
        ; HV == case, T = [KeyExpr, PairsExpr] -> ( select(Found0, PairsExpr, Rest0),
                                                    subsumes_term(['Empty', _], Found0),
                                                    Found0 = ['Empty', DefaultExpr],
                                                    NormalCases = Rest0
                                                    -> translate_expr_to_conj(KeyExpr, GkConj, Kv),
                                                       translate_case(NormalCases, Kv, Out, CaseGoal, KeyGoal),
                                                       translate_expr_to_conj(DefaultExpr, ConD, DOut),
                                                       build_branch(ConD, DOut, Out, DefaultThen),
                                                       case_with_empty(GkConj, CaseGoal, DefaultThen, Combined),
                                                       append([GsH, KeyGoal, [Combined]], Goals)
                                                     ; translate_expr(KeyExpr, Gk, Kv),
                                                       translate_case(PairsExpr, Kv, Out, IfGoal, KeyGoal),
                                                       append([GsH, Gk, KeyGoal, [IfGoal]], Goals) )
        %--- Short-circuit boolean operators ---:
        ; HV == 'and-then', T = [A, B] -> translate_expr_to_conj(A, ConjA, Av),
                                           translate_expr_to_conj(B, ConjB, Bv),
                                           append(GsH, [(ConjA, (Av == true -> (ConjB, Out = Bv) ; Out = false))], Goals)
        ; HV == 'or-else', T = [A, B] -> translate_expr_to_conj(A, ConjA, Av),
                                          translate_expr_to_conj(B, ConjB, Bv),
                                          append(GsH, [(ConjA, (Av == true -> Out = true ; (ConjB, Out = Bv)))], Goals)
        %--- Unification constructs ---:
        ; (HV == let ; HV == chain), T = [Pat, Val, In] -> translate_expr(Pat, Gp, Pv),
                                                           translate_expr(Val, Gv, V),
                                                           translate_expr(In,  Gi, Out, Evidence),
                                                           append([GsH,[(Pv=V)],Gp,Gv,Gi], Goals)
        ; HV == 'let*', T = [Binds, Body] -> letstar_to_rec_let(Binds,Body,RecLet),
                                             translate_expr(RecLet, Goals, Out, Evidence)
        ; HV == sealed, T = [Vars, Expr] -> translate_expr_to_conj(Expr, Con, Val),
                                            Goals = [copy_term(Vars,[Con,Val],_,[Ncon,Out]),Ncon]
        %--- Iterating over non-deterministic generators without reification ---:
        ; HV == 'forall', T = [GF, TF]
          -> ( is_list(GF) -> GF = [GFH|GFA],
                              translate_expr(GFH, GsGFH, GFHV),
                              translate_args(GFA, GsGFA, GFAv),
                              append(GsGFH, GsGFA, GsGF),
                              GenList = [GFHV|GFAv]
                            ; translate_expr(GF, GsGF, GFHV),
                              GenList = [GFHV] ),
             translate_expr(TF, GsTF, TFHV),
             TestList = [TFHV, V],
             goals_list_to_conj(GsGF, GPre),
             GenGoal = (GPre, reduce(GenList, V)),
             append(GsH, GsTF, Tmp0),
             append(Tmp0, [( forall(GenGoal, ( reduce(TestList, Truth), Truth == true )) -> Out = true ; Out = false )], Goals)
        ; HV == 'foldall', T = [AF, GF, InitS]
          -> translate_expr_to_conj(InitS, ConjInit, Init),
             translate_expr(AF, GsAF, AFV),
             ( GF = [M|_], (M==match ; M==let ; M=='let*') -> LambdaGF = ['|->', [], GF],
                                                              translate_expr(LambdaGF, GsGF, GFHV),
                                                              GenList = [GFHV]
             ; is_list(GF) -> GF = [GFH|GFA],
                              translate_expr(GFH, GsGFH, GFHV),
                              translate_args(GFA, GsGFA, GFAv),
                              append(GsGFH, GsGFA, GsGF),
                              GenList = [GFHV|GFAv]
                            ; translate_expr(GF, GsGF, GFHV),
                              GenList = [GFHV] ),
             append(GsH, GsAF, Tmp1),
             append(Tmp1, GsGF, Tmp2),
             append(Tmp2, [ConjInit, foldall(agg_reduce(AFV, V), reduce(GenList, V), Init, Out)], Goals)
        %--- Higher-order functions with pseudo-lambdas and lambdas ---:
        ; HV == 'foldl-atom', T = [List, Init, AccVar, XVar, Body]
          -> translate_expr_to_conj(List, ConjList, L),
             translate_expr_to_conj(Init, ConjInit, InitV),
             translate_expr_to_conj(Body, BodyConj, BG),
             exclude(==(true), [ConjList, ConjInit], CleanConjs),
             append(GsH, CleanConjs, GsMid),
             append(GsMid, [foldl([XVar, AccVar, NewAcc]>>(BodyConj, ( number(BG) -> NewAcc is BG ; NewAcc = BG )), L, InitV, Out)], Goals)
        ; HV == 'map-atom', T = [List, XVar, Body]
          -> translate_expr_to_conj(List, ConjList, L),
             translate_expr_to_conj(Body, BodyCallConj, BodyCall),
             exclude(==(true), [ConjList], CleanConjs),
             append(GsH, CleanConjs, GsMid),
             append(GsMid, [maplist([XVar, Y]>>(BodyCallConj, ( number(BodyCall) -> Y is BodyCall ; Y = BodyCall )), L, Out)], Goals)
        ; HV == 'filter-atom', T = [List, XVar, Cond]
          -> translate_expr_to_conj(List, ConjList, L),
             translate_expr_to_conj(Cond, CondConj, CondGoal),
             exclude(==(true), [ConjList], CleanConjs),
             append(GsH, CleanConjs, GsMid),
             append(GsMid, [include([XVar]>>(CondConj, CondGoal), L, Out)], Goals)
        ; HV == '|->', T = [Args, Body] -> next_lambda_name(F),
                                           % capture the free variables shared with the source unit
                                           lambda_captures(Args, Body, FreeVars),
                                           append(FreeVars, Args, FullArgs),
                                           % compile clause with all bound + free vars
                                           translate_clause([=, [F|FullArgs], Body], Clause),
                                           %translate_clause records arities; keep the function marker idempotent.
                                           ( fun(F) -> true ; assertz(fun(F)) ),
                                           assertz(Clause),
                                           format(atom(Label), "metta lambda (~w)", [F]),
                                           maybe_print_compiled_clause(Label, ['|->', Args, Body], Clause),
                                           length(FullArgs, N),
                                           Arity is N + 1,
                                           (arity(F, Arity) -> true ; assertz(arity(F, Arity))),
                                           % emit closure capturing the environment (free vars)
                                           ( FreeVars == [] -> Out = F
                                                             ; Out = partial(F, FreeVars) ),
                                           Goals = GsH
        %--- Spaces ---:
        ; ( HV == 'add-atom' ; HV == 'remove-atom' ), T = [Space,Atom] ->
                                                                   translate_expr(Space, G1, S),
                                                                   Goal =.. [HV,S,Atom,Out],
                                                                   append([GsH,G1,[Goal]], Goals)
        ; HV == match, T = [Space, Pattern, Body] -> translate_expr(Space, G1, S),
                                                     translate_expr(Body, GsB, Out, Evidence),
                                                     append(G1, [match(S, Pattern, Out, Out)], G2),
                                                     append(G2, GsB, Goals)
        %--- Predicate to compiled goal ---:
        ; HV == translatePredicate, T = [Expr] -> Expr = [S|Args],
                                                  translate_args(Args, GsArgs, ArgsOut),
                                                  Goal =.. [S|ArgsOut],
                                                  append(GsH, GsArgs, Inner),
                                                  append(Inner, [Goal], Goals)
        %--- Manual dispatch options: ---
        %Generate a predicate call on compilation, translating Args for nesting:
        ; HV == call,  T = [Expr] -> Expr = [F|Args],
                                     translate_args(Args, GsArgs, ArgsOut),
                                     append(GsH, GsArgs, Inner),
                                     append(ArgsOut, [Out], CallArgs),
                                     Goal =.. [F|CallArgs],
                                     append(Inner, [Goal], Goals)
        %Produce a dynamic dispatch, translating Args for nesting:
        ; HV == reduce, T = [Expr] -> ( var(Expr) -> translate_expr(Expr, GsH, ExprOut),
                                                     Goals = [reduce(ExprOut, Out)|GsH]
                                                   ; Expr = [F|Args],
                                                     translate_args(Args, GsArgs, ArgsOut),
                                                     append(GsH, GsArgs, Inner),
                                                     ExprOut = [F|ArgsOut],
                                                     append(Inner, [reduce(ExprOut, Out)], Goals) )
        %Invoke translator to evaluate MeTTa code as data/list:
        ; HV == eval, T = [Arg] -> append(GsH, [], Inner),
                                   Goal = eval(Arg, Out),
                                   append(Inner, [Goal], Goals)
        %Force arg to remain data/list:
        ; HV == quote, T = [Expr] -> append(GsH, [], Inner),
                                     Out = Expr,
                                     Goals = Inner
        ; HV == 'catch', T = [Expr] ->
          translate_expr(Expr, GsExpr, ExprOut),
          append(GsH, [], Inner),
          goals_list_to_conj(GsExpr, Conj),
          Goal = catch((Conj, Out = ExprOut),
                       Exception,
                       (Exception = error(Type, Ctx) -> Out = ['Error', Type, Ctx]
                                                      ; Out = ['Error', Exception])),
          append(Inner, [Goal], Goals)
        %--- Automatic 'smart' dispatch, translator deciding when to create a predicate call, data list, or dynamic dispatch: ---
        % Leave declared inputs to translate_args_by_type. A preliminary
        % pass would run translator rules even inside held Atom arguments.
        ; ( nonvar(HV), declared_head(HV, TypeChains)
            -> is_of_type(list_or_partial_list, T), once(length(T, _)), AVs = T, GsT = [], Deferred = true
             ; translate_args(T, GsT, AVs), Deferred = false ),
          append(GsH, GsT, Inner),
          % A rule in an operand can have defined a previously unknown head.
          ( is_list(AVs),
            ( atom(HV), fun(HV), Fun = HV, Bound = [], AllAVs = AVs, IsPartial = false
            ; compound(HV), HV = partial(Fun, Bound), append(Bound,AVs,AllAVs), IsPartial = true
            ) % Check for type definition [:,HV,TypeChain]
            -> ( Deferred == true -> true ; declarations(Fun, TypeChains) -> true ; TypeChains = [] ),
               list_to_set(TypeChains, DeclaredChains),
               length(AllAVs, InputArity),
               exclude(type_chain_too_short(InputArity), DeclaredChains, LongEnoughChains),
               Arity is InputArity + 1,
               ( arity(Fun, Arity)
                 -> exclude(type_chain_too_long(InputArity), LongEnoughChains, UniqueTypeChains)
                  ; UniqueTypeChains = LongEnoughChains ),
               ( UniqueTypeChains \= []
                 -> ( incomplete_application_kind(Fun, Arity, ApplicationKind), ApplicationKind == overapplied
                      -> append(GsH, [throw_function_overapplication(Fun, InputArity)], Goals)
                       ; typed_functioncall(Fun, UniqueTypeChains, T, GsH, IsPartial, Bound, HeadEvidence, Out, Goal, Evidence),
                         Goals = [Goal] )
              ; Deferred == true
                -> % No declaration fits. Translate only the new arguments, leaving bound values alone.
                   translate_args(T, ArgGoals, Args), append(GsH, ArgGoals, CallGoals),
                   append(Bound, Args, Inputs),
                   build_call_or_partial(Fun, Inputs, Out, CallGoals, [], Goals)
              ; build_call_or_partial(Fun, AllAVs, Out, Inner, [], Goals))
          %Literals (numbers, strings, etc.), known non-function atom => data:
          ; ( atomic(HV), \+ atom(HV) ; atom(HV), \+ fun(HV) ) -> note_symbol_head(HV),
                                                                  Out = [HV|AVs],
                                                                  Goals = Inner
          %Plain data list: evaluate inner fun-sublists
          ; is_list(HV) -> eval_data_term(HV, Gd, HV1),
                           append(Inner, Gd, Goals),
                           Out = [HV1|AVs]
          %Unknown head (var/compound) => runtime dispatch:
          ; append(Inner, [reduce([HV|AVs], Out)], Goals) ),
        %Other expressions conservatively recheck captured values.
        ( var(Evidence) -> Evidence = none ; true ) ).

declared_head(F, Types) :- atom(F), fun(F), declarations(F, Types).
declared_head(partial(F, _), Types) :- declarations(F, Types).

declarations(F, Types) :-
    once(space_call('&self'(':', F, _))),
    findall(C, catch(match('&self', [':', F, C], C, C), _, fail), Types),
    Types \== [].

%Generate actual function call or partial if arity not complete:
build_call_or_partial(Fun, AVs, Out, Inner, Extra, Goals) :-
    build_call_or_partial(Fun, AVs, Out, Out, Inner, Extra, Goals).

% A result check can wrap the value returned by the body. Only a body call writes Result.
build_call_or_partial(Fun, AVs, Result, Out, Inner, Extra, Goals) :-
    length(AVs, N), Arity is N + 1,
    ( arity(Fun, Arity) ->
         resolve_memoization(Fun, AVs, Result, Goal),
         append(Inner, [Goal|Extra], Goals)
    ; incomplete_application_kind(Fun, Arity, partial)
      -> Out = partial(Fun, AVs), append(Inner, Extra, Goals)
    ; append(Inner, [throw_function_overapplication(Fun, N)], Goals)
    ).
%A declaration with fewer inputs than the call has arguments does not describe that call:
type_chain_too_short(N, TypeChain) :- is_list(TypeChain), TypeChain = [Arrow|Xs], Arrow == (->),
                                      length(Xs, L), L =< N.

%A declaration with more inputs than a complete call has arguments does not describe that call:
type_chain_too_long(N, TypeChain) :- is_list(TypeChain), TypeChain = [Arrow|Xs], Arrow == (->),
                                     length(Xs, L), L > N + 1.

%A typed call runs its body once for each tuple of argument values: the declarations
%decide whether it runs and which results it keeps, but never multiply them.
%Only a complete, non-partial call with one ground declaration keeps the direct translation:
typed_functioncall(Fun, [TypeChain], T, GsH, false, _, _, Out, Goal, _) :-
    ground(TypeChain), length(T, NA), Arity is NA + 1, arity(Fun, Arity), !,
    typed_functioncall_branch(Fun, TypeChain, T, GsH, Out, Goal).
%Otherwise each argument is evaluated once and checked at that point, carrying the
%surviving declarations and type-variable bindings forward to the call and output check:
typed_functioncall(Fun, TypeChains, T, GsH, IsPartial, Bound, TypeEvidence, Out, Goal, Evidence) :-
    maplist(initial_type_chain, TypeChains, Chains0),
    ( ground(TypeChains) -> GroundChains = true ; GroundChains = false ),
    length(Bound, NB), length(T, NA), Arity is NB + NA + 1,
    ( arity(Fun, Arity) -> Complete = true ; Complete = false ),
    maplist(drop_arg_specs(NB), Chains0, RemainingChains),
    ( TypeEvidence = evidence(Partial, EvidenceChains, Seen1), Partial == partial(Fun, Bound)
      -> CapturedGoals = [evidence_chains_for_call(RemainingChains, EvidenceChains, CapturedChains)]
       ; captured_type_checks(Bound, GroundChains, Chains0, [], Seen1, CapturedChains, CapturedGoals) ),
    translate_args_chain(T, 0, GroundChains, RemainingChains, CapturedChains, Seen1, SeenFinal, GsT, AVs0, FinalChains),
    ( IsPartial -> append(Bound, AVs0, AVs) ; AVs = AVs0 ),
    append(GsH, CapturedGoals, HeadGoals), append(HeadGoals, GsT, Inner),
    ( Complete == false -> Extra = [], Result = Out
    ; result_checks(Chains0, SeenFinal, FinalChains, Result, Out, Extra) ),
    build_call_or_partial(Fun, AVs, Result, Out, Inner, Extra, GoalsList),
    goals_list_to_conj(GoalsList, Goal),
    ( Complete == false
      -> Evidence = evidence(Out, FinalChains, SeenFinal)
       ; true ).

% Named functions and returned callables use the same result policy.
result_checks(Chains, Seen, Final, Result, Out, Extra) :-
    ( forall(member(chain(_, Spec), Chains), unchecked_spec(Spec))
      -> Extra = [], Result = Out
    ; member(chain(_, checked(T)), Chains), \+ atomic(T)
      -> Extra = [output_chains_accept(Result, Seen, Final, Out)]
    ; Result = Out, Extra = [output_chains_accept(Out, Seen, Final)] ).

initial_type_chain([->|Xs], chain(ArgSpecs, OutSpec)) :-
    append(ArgTypes, [OutType], Xs),
    maplist(type_spec, ArgTypes, ArgSpecs),
    type_spec(OutType, OutSpec).

drop_arg_specs(N, chain(ArgSpecs, OutSpec), chain(Rest, OutSpec)) :-
    length(Captured, N), append(Captured, Rest, ArgSpecs).

evidence_chains_for_call(RemainingChains, EvidenceChains, CapturedChains) :-
    maplist(chain_remaining_arity, RemainingChains, Arities0),
    sort(Arities0, Arities),
    include(evidence_remaining_arity(Arities), EvidenceChains, CapturedChains),
    CapturedChains = [_|_].

chain_remaining_arity(chain(Specs, _), N) :- length(Specs, N).
evidence_remaining_arity(Arities, Chain) :- chain_remaining_arity(Chain, N), memberchk(N, Arities).

%Captured expressions were evaluated when the closure was created. At completion,
%recheck their values to restore declaration correlations before checking new args.
captured_type_checks([], _, Chains, Seen, Seen, Chains, []).
captured_type_checks([AV|AVs], GroundChains, InChains, Seen0, SeenFinal, OutChains, [StepGoal|Goals]) :-
    ( Seen0 == [] -> Seen1 = AV ; Seen1 = [AV|Seen0] ),
    ( GroundChains == true
      -> StepGoal = step_ground_type_chains(AV, Seen1, InChains, NextChains)
       ; StepGoal = step_type_chains(AV, Seen1, InChains, NextChains) ),
    captured_type_checks(AVs, GroundChains, NextChains, Seen1, SeenFinal, OutChains, Goals).

type_spec(T, atom) :- T == 'Atom', !.
type_spec(T, unchecked) :- ( T == '%Undefined%' ; T == '_' ), !.
type_spec(T, checked(T)).

unchecked_spec(atom).
unchecked_spec(unchecked).

%Each argument is evaluated once and steps the surviving declaration chains in place:
translate_args_chain([], _, _, _, Chains, Seen, Seen, [], [], Chains).
translate_args_chain([A|As], I, GroundChains, Chains0, InChains, Seen0, SeenFinal, Gs, [AV|AVs], OutChains) :-
    ( forall(member(chain(ArgSpecs, _), Chains0), ( nth0(I, ArgSpecs, Spec), Spec == atom ))
      -> AV = A, GsA = []
       ; translate_expr(A, GsA, AV) ),
    ( Seen0 == [] -> Seen1 = AV ; Seen1 = [AV|Seen0] ),
    ( GroundChains == true
      -> StepGoal = step_ground_type_chains(AV, Seen1, InChains, NextChains)
       ; StepGoal = step_type_chains(AV, Seen1, InChains, NextChains) ),
    I1 is I + 1,
    translate_args_chain(As, I1, GroundChains, Chains0, NextChains, Seen1, SeenFinal, GsRest, AVs, OutChains),
    append(GsA, [StepGoal|GsRest], Gs).

step_ground_type_chains(AV, SeenAVs, Chains, NextChains) :-
    ground(SeenAVs), !,
    filter_ground_chains(Chains, AV, NextChains),
    NextChains = [_|_].
step_ground_type_chains(AV, SeenAVs, Chains, NextChains) :-
    step_open_type_chains(AV, SeenAVs, Chains, NextChains).

step_type_chains(AV, SeenAVs, Chains, NextChains) :-
    ground(SeenAVs), ground(Chains), !,
    filter_ground_chains(Chains, AV, NextChains),
    NextChains = [_|_].
step_type_chains(AV, SeenAVs, Chains, NextChains) :-
    ground(SeenAVs), !,
    findall(chain(Specs, OutSpec),
            ( member(chain([Spec|Specs], OutSpec), Chains),
              value_type_matches(AV, Spec) ),
            NextChains0),
    NextChains0 = [_|_],
    unique_chains(SeenAVs, NextChains0, NextChains).
step_type_chains(AV, SeenAVs, Chains, NextChains) :-
    step_open_type_chains(AV, SeenAVs, Chains, NextChains).

step_open_type_chains(AV, SeenAVs, Chains, NextChains) :-
    findall(SeenAVs-chain(Specs, OutSpec),
            ( member(chain([Spec|Specs], OutSpec), Chains),
              value_type_matches(AV, Spec) ),
            Pairs),
    group_arg_chains(Pairs, SeenAVs, NextChains0),
    unique_chains(SeenAVs, NextChains0, NextChains).

filter_ground_chains([], _, []).
filter_ground_chains([chain([Spec|Specs], OutSpec)|Chains], AV, Next) :-
    ( value_type_matches(AV, Spec)
      -> Next = [chain(Specs, OutSpec)|Rest]
       ; Next = Rest ),
    filter_ground_chains(Chains, AV, Rest).

group_arg_chains([AV-Chain], AV, [Chain]) :- !.
group_arg_chains(Pairs, AV, Chains) :-
    Pairs = [_|_],
    key_arg_pairs(Pairs, 0, Keyed),
    ordered_arg_groups(Keyed, Groups),
    member(_-Group, Groups),
    bind_arg_chains(Group, AV, Chains).

% Hash only the keys; retain the original payloads and restore first-seen
% order after grouping. Exact variant checks separate any hash collisions.
key_arg_pairs([], _, []).
key_arg_pairs([AV-Chain|Pairs], I, [Hash-(I-(AV-Chain))|Keyed]) :-
    variant_key_hash(AV, Hash), J is I+1,
    key_arg_pairs(Pairs, J, Keyed).

ordered_arg_groups(Keyed, Groups) :-
    keysort(Keyed, Sorted), group_pairs_by_key(Sorted, Buckets),
    maplist(arg_bucket_groups, Buckets, GroupLists), append(GroupLists, Unordered),
    keysort(Unordered, Groups).

arg_bucket_groups(_-[], []) :- !.
arg_bucket_groups(Hash-[I-(AV-Chain)|Pairs], [I-[AV-Chain|Same]|Groups]) :-
    partition(same_arg_variant(AV), Pairs, Matches, Rest),
    pairs_values(Matches, Same),
    arg_bucket_groups(Hash-Rest, Groups).

same_arg_variant(AV, _-(Other-_)) :- AV =@= Other.

bind_arg_chains([], _, []).
bind_arg_chains([AV-Chain|Pairs], AV, [Chain|Chains]) :-
    bind_arg_chains(Pairs, AV, Chains).

variant_key_hash(Key, Hash) :-
    ( acyclic_term(Key)
      -> variant_hash(Key, Hash)
       ; term_factorized(Key, Skeleton, Substitution),
         variant_hash(Skeleton+Substitution, Hash) ).

unique_chains(_, [], []) :- !.
unique_chains(_, [C], [C]) :- !.
unique_chains(Context, [A,B], Unique) :- !,
    ( Context-A =@= Context-B -> Unique = [A] ; Unique = [A,B] ).
unique_chains(Context, Chains, Unique) :-
    empty_nb_set(Seen),
    keep_unique_chains(Chains, Context, Seen, Unique).

keep_unique_chains([], _, _, []).
keep_unique_chains([C|Cs], Context, Seen, Unique) :-
    add_nb_set(Context-C, Seen, New),
    ( New == true -> Unique = [C|Rest] ; Unique = Rest ),
    keep_unique_chains(Cs, Context, Seen, Rest).

% Fixed atomic result types can only filter a value. One witness suffices on ground inputs.
output_chains_accept(Out, SeenAVs, Chains) :-
    ( ground(Out), ground(SeenAVs)
      -> ( member(chain(_, OutSpec), Chains),
           value_type_matches(Out, OutSpec) -> true )
       ; output_chains_accept(Out, SeenAVs, Chains, Out) ).

% Group the bindings of one body answer before wrapping it. Two guards
% on the same returned value describe alternatives for its next call.
output_chains_accept(Result, SeenAVs, Chains, Out) :-
    % Only a callable can be wrapped. Any other result meets the caller's pattern before its check.
    ( ( atom(Result) ; nonvar(Result), Result = partial(_, _) ) -> true ; Out = Result ),
    ( ground(Result), ground(SeenAVs)
      -> ( Chains = [chain(_, Spec)]
           -> once(result_guard(Spec, Result, Guard)), Guards = [Guard]
           ; findall(G, (member(chain(_, S), Chains), result_guard(S, Result, G)), Guards),
             Guards = [_|_] )
       ; Binding = Result-SeenAVs,
         findall(Binding-G, (member(chain(_, S), Chains), result_guard(S, Result, G)), Pairs),
         group_arg_chains(Pairs, Binding, Guards) ),
    ( memberchk(plain, Guards) -> Out = Result
    ; unique_chains([], Guards, Types),
      ( Types = [Only] -> Type = Only ; Type = overloads(Types) ),
      arrow_adapter(Type, F), Out = partial(F, [Result]) ).

value_type_matches(_, atom) :- !.
value_type_matches(_, unchecked) :- !.
value_type_matches(V, checked(T)) :-
    ( ground(V), ground(T)
      -> ('get-type'(V, T) -> true ; 'get-metatype'(V, T))
       ; ('get-type'(V, T) *-> true ; 'get-metatype'(V, T)) ).

ground_type_check(V, T, (ground(V) -> ('get-type'(V, T) -> true ; 'get-metatype'(V, T))
                                    ; unique_type_match(V, T))).

unique_type_match(V, T) :-
    findall(V, ('get-type'(V, T) *-> true ; 'get-metatype'(V, T)), Vs0),
    unique_chains([], Vs0, Vs),
    member(V, Vs).

%Type function call generation, returns function call plus typechecks for input and output:
typed_functioncall_branch(Fun, TypeChain, T, GsH, Out, BranchGoal) :-
    TypeChain = [->|Xs],
    append(ArgTypes, [OutType], Xs),
    translate_args_by_type(T, ArgTypes, GsT2, AVsTmp),
    append(GsH, GsT2, InnerTmp),
    length(AVsTmp, InputArity),
    CallArity is InputArity + 1,
    ( (OutType == '%Undefined%' ; OutType == '_' ; OutType == 'Atom')
       -> Extra = [], Result = Out
     ; arrow_type(OutType), arity(Fun, CallArity)
       -> ( ground(OutType) -> arrow_adapter(OutType, _) ; true ),
          Extra = [checked_result(OutType, Result, Out)]
     ; Extra = [('get-type'(Out, OutType) *-> true ; 'get-metatype'(Out, OutType))], Result = Out ),
    build_call_or_partial(Fun, AVsTmp, Result, Out, InnerTmp, Extra, GoalsList),
    goals_list_to_conj(GoalsList, BranchGoal).

% A concrete result common to every declaration at this arity can be
% checked in the function's clause. A typed call checks the result after
% its input types have been matched, including any still open parameters.
arrow_type(T) :- is_list(T), T = [Arrow, _|_], Arrow == (->).

declared_arrow_result(F, N, Type) :-
    atom(F),
    findall(R, ( catch(match('&self', [':', F, Row], Row, Row), _, fail),
                 is_list(Row), Row = [Arrow|Ts], Arrow == (->), length(Ts, L), L =:= N + 1, last(Ts, R) ), Rs),
    sort(Rs, [Type]),
    ground(Type), arrow_type(Type).

checked_result(Type, Value, Out) :-
    result_guard(checked(Type), Value, Guard),
    ( Guard == plain -> Out = Value
    ; arrow_adapter(Guard, F), Out = partial(F, [Value]) ).

% A compatible declaration or an unchecked alternative preserves the
% value itself. Only a callable without its own type needs a guard.
result_guard(checked(Type), Value, Guard) :-
    arrow_type(Type), !,
    ( get_type_candidate(Value, First)
      -> ( First == Type -> true ; once(get_type_candidate(Value, Type)) ), Guard = plain
       ; Type = [->|Ts], length(Ts, Arity),
         ( atom(Value) -> arity(Value, Arity)
         ; nonvar(Value), Value = partial(Base, Bound), atom(Base), is_list(Bound),
           \+ arrow_adapter_for(_, Base),
           length(Bound, K), BaseArity is Arity + K, arity(Base, BaseArity),
           partial_has_type(Base, Bound, Ts) ),
         Guard = Type ).
result_guard(Spec, Value, plain) :- value_type_matches(Value, Spec).

%A partial application of a declared function has what a declaration at that arity leaves after
%the bound arguments. The bound arguments' types stay open to backtracking until all of them agree:
partial_has_type(Base, Bound, Ts) :-
    length(Bound, K), length(Ts, R), A is K + R,
    findall(Types, ( catch(match('&self', [':', Base, Row], Row, Row), _, fail),
                     is_list(Row), Row = [Arrow|Types], Arrow == (->), length(Types, A) ), Rows),
    ( Rows == [] -> true
                  ; once(( member(Types, Rows), append(Used, Ts, Types),
                           maplist(has_type, Bound, Used) )) ).

has_type(V, T) :- ( (T == '%Undefined%' ; T == '_' ; T == 'Atom') -> true
                                                                  ; ('get-type'(V, T) *-> true ; 'get-metatype'(V, T)) ).

% The hash selects candidates. Compare types up to variable renaming
% without binding any parameters. Each call gets fresh clause variables.
:- dynamic arrow_checker/3.
arrow_adapter_for(Type, F) :- arrow_checker(_, F, Type).

arrow_adapter(Type, F) :-
    variant_hash(Type, Key),
    ( arrow_checker(Key, F, Known), Known =@= Type -> true
    ; with_mutex(petta_arrow_adapters,
                 ( arrow_checker(Key, F, Known), Known =@= Type -> true ; install_arrow_adapter(Key, Type, F) )) ).

% Compile one clause per accepted arity, then publish the callable.
install_arrow_adapter(Key, Type, F) :-
    ( Type = overloads(Types)
      -> map_list_to_pairs(length, Types, Pairs),
         keysort(Pairs, Sorted), group_pairs_by_key(Sorted, Groups)
       ; Groups = [_-[Type]] ),
    maplist(arrow_clause, Groups, Clauses),
    next_lambda_name(F),
    maplist(install_guard_clause(F), Clauses),
    assertz(fun(F)),
    assertz(arrow_checker(Key, F, Type)).

install_guard_clause(F, HeadArgs-Body) :-
    Head =.. [F|HeadArgs],
    assertz((Head :- Body)),
    length(HeadArgs, Arity), assertz(arity(F, Arity)).

arrow_clause(_-Types, [Callable|Tail]-Body) :-
    arrow_checks(Types, Args, Checks, Result, Out, Extra),
    append(Args, [Out], Tail),
    append(Checks, [reduce([Callable|Args], Result)|Extra], Goals),
    goals_list_to_conj(Goals, Body).

% A single arrow with independent inputs needs only inline tests.
arrow_checks([[->|Ts]], Args, Checks, Result, Out, [Check]) :-
    append(Inputs, [Type], Ts),
    term_singletons(Ts, Singles),
    maplist(independent_input(Singles), Inputs, Args, Checks), !,
    ( arrow_type(Type)
      -> arrow_adapter(Type, _), Check = checked_result(Type, Result, Out)
       ; Result = Out, type_check(Out, Type, Check) ).
% Otherwise use the normal overload machinery on the supplied values.
% Each surviving output is tied to the inputs that admitted it.
arrow_checks(Types, Args, Checks, Result, Out, Extra) :-
    maplist(initial_type_chain, Types, Chains),
    Chains = [chain(Inputs,_)|_], same_length(Inputs, Args),
    ( ground(Types) -> Ground = true ; Ground = false ),
    captured_type_checks(Args, Ground, Chains, [], Seen, Final, Checks),
    result_checks(Chains, Seen, Final, Result, Out, Extra).

independent_input(Singles, T, V, Check) :-
    ( ground(T) -> type_check(V, T, Check)
    ; var(T), member(X, Singles), X == T, Check = true ).

%Whether a value has a type is a yes or no, however many type facts confirm it:
type_check(V, T, Goal) :- ( (T == '%Undefined%' ; T == '_' ; T == 'Atom') -> Goal = true
                                                                          ; Goal = once(('get-type'(V, T) *-> true ; 'get-metatype'(V, T))) ).


%Selectively apply translate_args for non-Expression args while Expression args stay as data input:
translate_args_by_type([], _, [], []) :- !.
translate_args_by_type([A|As], [T|Ts], GsOut, [AV|AVs]) :-
                      ( T == 'Atom' -> AV = A, GsA = []
                                           ; translate_expr(A, GsA1, AV),
                                             ( (T == '%Undefined%' ; T == '_')
                                               -> GsA = GsA1
                                                ; ground(T)
                                               -> ground_type_check(AV, T, ArgCheck),
                                                  append(GsA1, [ArgCheck], GsA)
                                                ; append(GsA1, [('get-type'(AV, T) *-> true ; 'get-metatype'(AV, T))], GsA))),
                                             translate_args_by_type(As, Ts, GsRest, AVs),
                                             append(GsA, GsRest, GsOut).

%Handle data list:
eval_data_term(X, [], X) :- (var(X); atomic(X)), !.
eval_data_term([F|As], Goals, Val) :- ( atom(F), fun(F) -> translate_expr([F|As], Goals, Val)
                                                         ; eval_data_list([F|As], Goals, Val) ).

%Handle data list entry:
eval_data_list([], [], []).
eval_data_list([E|Es], Goals, [V|Vs]) :- ( is_list(E) -> eval_data_term(E, G1, V) ; V = E, G1 = [] ),
                                         eval_data_list(Es, G2, Vs),
                                         append(G1, G2, Goals).


%Convert let* to recusrive let:
letstar_to_rec_let([[Pat,Val]],Body,[let,Pat,Val,Body]).
letstar_to_rec_let([[Pat,Val]|Rest],Body,[let,Pat,Val,Out]) :- letstar_to_rec_let(Rest,Body,Out).

%Patterns: variables, atoms, numbers, lists:
translate_pattern(X, X) :- var(X), !.
translate_pattern(X, X) :- atomic(X), !.
translate_pattern([H|T], [P|Ps]) :- !, translate_pattern(H, P),
                                       translate_pattern(T, Ps).

% Constructs the goal for a single branch of an if-then-else/case.
build_branch(true, Val, Out, (Out = Val)) :- !.
build_branch(Con, Val, Out, Goal) :- var(Val) -> Val = Out, Goal = Con
                                               ; Goal = (Val = Out, Con).

%Translate case expression recursively into nested if:
translate_case([[K,VExpr]|Rs], Kv, Out, Goal, KGo) :- translate_expr_to_conj(VExpr, ConV, VOut),
                                                      constrain_args(K, Kc, Gc),
                                                      build_branch(ConV, VOut, Out, Then),
                                                      ( Rs == [] -> Goal = ((Kv = Kc) -> Then), KGi=[]
                                                                  ; translate_case(Rs, Kv, Out, Next, KGi),
                                                                    Goal = ((Kv = Kc) -> Then ; Next) ),
                                                      append([Gc,KGi], KGo).

%Translate arguments recursively:
translate_args([], [], []).
translate_args([X|Xs], Goals, [V|Vs]) :- translate_expr(X, G1, V),
                                         translate_args(Xs, G2, Vs),
                                         append(G1, G2, Goals).

translate_progn([X], Goals, [V], Evidence) :- !, translate_expr(X, Goals, V, Evidence).
translate_progn([X|Xs], Goals, [V|Vs], Evidence) :- translate_expr(X, G1, V),
                                                    translate_progn(Xs, G2, Vs, Evidence),
                                                    append(G1, G2, Goals).

%Build A ; B ; C ... from a proper list into a fresh output goal:
disj_list([], fail).
disj_list([G], G) :- !.
disj_list([G|Gs], (G ; R)) :- disj_list(Gs, R).

%Build one disjunct per branch: (Conj, Out = Val):
build_superpose_branches([], _, []).
build_superpose_branches([E|Es], Out, [B|Bs]) :- translate_expr_to_conj(E, Conj, Val),
                                                 build_branch(Conj, Val, Out, B),
                                                 build_superpose_branches(Es, Out, Bs).

%Build hyperpose branch as a goal list for concurrent_maplist to consume:
build_hyperpose_branches([], []).
build_hyperpose_branches([E|Es], [(Goal, Res)|Bs]) :- translate_expr_to_conj(E, Goal, Res),
                                                      build_hyperpose_branches(Es, Bs).

%Runtime hyperpose path for variable/computed list arguments.
hyperpose_runtime(Exprs, Out) :- is_list(Exprs),
                                 concurrent_and(member(Expr, Exprs), eval(Expr, Out)).

%Like membercheck but with direct equality rather than unification
memberchk_eq(V, [H|_]) :- V == H, !.
memberchk_eq(V, [_|T]) :- memberchk_eq(V, T).

:- use_module(library(assoc), [list_to_assoc/2, get_assoc/3]).

%A lambda invocation gets fresh variables. Its generated head takes only the cells
%shared with the enclosing source unit, in order of first free use. Code that eval
%translates at run time has no source unit: its free variables are existing cells.
lambda_captures(Args, Body, Captures) :-
    lambda_free(Args, Body, Free),
    ( Free \== [], nb_current(petta_translation, unit(Head, Source, Locals))
      -> ( var(Locals) -> unit_locals(Head, Source, Locals) ; true ),
         exclude(local_variable(Locals), Free, Captures)
       ; Captures = Free ).

%Computed once per unit, only if a lambda needs it. In this view a lambda contributes
%each free variable once and a direct use counts twice, so a singleton is a variable
%that only one lambda uses. A head's arguments are patterns.
unit_locals(Head, Source, Locals) :- ( Head = [_|Params] -> maplist(pattern_view(_), Params, HeadView)
                                                          ; HeadView = [] ),
                                     scope_view(Source, View, _),
                                     term_singletons(unit(HeadView, View), Singletons),
                                     maplist([V, V-local]>>true, Singletons, Pairs),
                                     list_to_assoc(Pairs, Locals).

local_variable(Locals, V) :- get_assoc(V, Locals, _).

lambda_free(Args, Body, Free) :- scope_view(Body, View, _),
                                 term_variables(View, All),
                                 term_variables(Args, Params),
                                 exclude({Params}/[V]>>memberchk_eq(V, Params), All, Free).

%Only executable lambda parameters shadow variables. Quotation, eval's operand, stored
%atoms, match and case patterns and Atom inputs are data, even when they look like a lambda.
scope_view(Term, View, Found) :-
    ( var(Term) -> View = cell(Term, Term)
    ; Term = [H|T], is_list(T)
      -> ( H == '|->', T = [Args, Body] -> Found = true, lambda_free(Args, Body, View)
         ; (H == quote ; H == eval), T = [_] -> View = data(T, T)
         ; (H == 'add-atom' ; H == 'remove-atom'), T = [S, A]
           -> scope_view(S, SV, Found), View = stored(SV, A, A)
         ; H == match, T = [S, P, B]
           -> scope_view(S, SV, Found), scope_view(B, BV, Found), View = match(SV, P, P, BV)
         ; H == case, T = [K, Cases], is_list(Cases)
           -> scope_view(K, KV, Found), maplist(case_view(Found), Cases, CVs), View = case(KV, CVs)
         ; scope_view(H, Op, Found),
           maplist(scope_child(Nested), T, Views),
           ( var(Nested) -> View = [Op|Views]
           ; Found = true, scope_inputs(H, T, Views, Inputs), View = [Op|Inputs] ) )
    ; View = Term ).

scope_child(Found, Term, View) :- scope_view(Term, View, Found).

case_view(Found, Case, View) :- ( Case = [P, B] -> pattern_view(Found, P, PV), scope_view(B, BV, Found),
                                                   View = arm(PV, BV)
                                                 ; scope_view(Case, View, Found) ).

%As in constrain_args: a pattern is data, except the function calls in it:
pattern_view(Found, P, View) :-
    ( var(P) -> View = cell(P, P)
    ; P = [C, A, B], C == cons -> pattern_view(Found, A, AV), pattern_view(Found, B, BV), View = [C, AV, BV]
    ; P = [F|_], atom(F), fun(F) -> scope_view(P, View, Found)
    ; is_list(P) -> maplist(pattern_view(Found), P, View)
    ; View = P ).

%A call's Atom inputs: those of a translator rule's declaration, or those any declaration of
%a function takes as Atom. Each declaration is its own branch, and where one holds an input,
%its variables are data that can share a cell. The head may be a function with fewer
%arguments than its arity, whose further inputs the call supplies:
scope_inputs(H, Args, Views, Inputs) :-
    ( atom(H) -> F = H, K = 0
    ; H = [F|Bound], atom(F), fun(F), length(Bound, K), A is K + 1, \+ arity(F, A) ),
    length(Args, N0), N is N0 + K,
    held_inputs(F, N, Held0), Held0 \== [],
    findall(I, ( member(J, Held0), I is J - K, I >= 0 ), Held)
    -> scope_inputs(Args, Views, 0, Held, Inputs)
     ; Inputs = Views.
scope_inputs([], [], _, _, []).
scope_inputs([A|As], [V|Vs], I, Held, [X|Xs]) :-
    ( Held = [I|Rest] -> X = data(A, A) ; X = V, Rest = Held ),
    J is I + 1,
    scope_inputs(As, Vs, J, Rest, Xs).

held_inputs(F, N, Held) :-
    findall(Types, ( catch(match('&self', [':', F, TypeChain], TypeChain, TypeChain), _, fail),
                     is_list(TypeChain), TypeChain = [Arrow|Xs], Arrow == (->), append(Types, [_], Xs) ), Chains0),
    ( translator_rule(F) -> ( Chains0 = [First|_] -> Chains = [First] ; Chains = [] )
    ; fun(F) -> Chains = Chains0
    ; Chains = [] ),
    ( Chains == [] -> Held = []
                    ; Last is N - 1,
                      findall(I, ( between(0, Last, I),
                                   once(( member(Types, Chains), nth0(I, Types, T), T == 'Atom' )) ), Held) ).

%Generate a readable name, with a shared counter for lambdas compiled in workers.
%It must not be a function, a predicate or a symbol a type declaration names explicitly
%(a declaration whose subject is a variable names no symbol):
next_lambda_name(Name) :- flag(lambda_counter, Prev, Prev + 1),
                          N is Prev + 1,
                          format(atom(Candidate), 'lambda_~d', [N]),
                          ( ( fun(Candidate) ; current_predicate(Candidate/_)
                            ; catch(( once(match('&self', [':', Candidate, _], true, _)),
                                      match('&self', [':', Subject, _], true, _),
                                      Subject == Candidate ), _, fail) )
                            -> next_lambda_name(Name)
                            ; Name = Candidate ).

declared_output_type(F, OutType) :- atom(F),
                                    nonvar(OutType),
                                    catch(match('&self', [':', F, TypeChain], TypeChain, TypeChain), _, fail),
                                    TypeChain = [->|Types],
                                    append(_, [DeclaredOutType], Types),
                                    DeclaredOutType == OutType.

%The key of a case with an Empty case runs once, and Empty only if the key yields no value. Soft-cut does exactly
%this, but would make a cut inside the key local to it; so a key containing a cut instead records in a fresh
%non-backtrackable flag whether it yielded a value, and its cut still commits the clause:
case_with_empty(GkConj, CaseGoal, DefaultThen, ( GkConj *-> CaseGoal ; DefaultThen )) :- \+ ( sub_term(G, GkConj), G == ! ), !.
case_with_empty(GkConj, CaseGoal, DefaultThen, ( functor(Seen, seen, 1),
                                                 ( GkConj, nb_setarg(1, Seen, true), CaseGoal
                                                 ; arg(1, Seen, S), var(S), DefaultThen ) )).
