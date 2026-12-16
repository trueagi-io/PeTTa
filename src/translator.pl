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
                                                    append(GoalsValue, [arrow_result(Type, Value, Out)], GoalsBody)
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
translate_expr_to_conj(Input, Conj, Out) :- translate_expr(Input, Goals, Out),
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
translate_expr(X, [], X)          :- ((var(X) ; atomic(X)) ; X = partial(_,_)), !.
translate_expr([H0|T0], Goals, Out) :-
        safe_rewrite_streamops([H0|T0],[H|T]),
        translate_expr(H, GsH, HV),
        %--- Translator rules ---:
        ( nonvar(HV), translator_rule(HV) -> ( catch(match('&self', [':', HV, TypeChain], TypeChain, TypeChain), _, fail)
                                               -> TypeChain = [->|Xs],
                                                  append(ArgTypes, [_], Xs),
                                                  translate_args_by_type(T, ArgTypes, GsT, T1)
                                                ; translate_args(T, GsT, T1) ),
                                             append(T1,[Gs],Args),
                                             HookCall =.. [HV|Args],
                                             call(HookCall),
                                             translate_expr(Gs, GsE, Out),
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
        ; HV == once, T = [X] -> translate_expr_to_conj(X, Conj, Out),
                                 append(GsH, [once(Conj)], Goals)
        ; HV == hyperpose, T = [L]
          -> ( nonvar(L), is_list(L)
               -> build_hyperpose_branches(L, Branches),
                  append(GsH, [concurrent_and(member((Goal,Res), Branches), (call(Goal), Out = Res))], Goals)
               ; translate_expr(L, GsL, LV),
                 append(GsH, GsL, Inner),
                 append(Inner, [hyperpose_runtime(LV, Out)], Goals) )
        ; HV == with_mutex, T = [M,X] -> translate_expr_to_conj(X, Conj, Out),
                                         append(GsH, [with_mutex(M,Conj)], Goals)
        ; HV == transaction, T = [X] -> translate_expr_to_conj(X, Conj, Out),
                                        append(GsH, [transaction(Conj)], Goals)
        %--- Sequential execution ---:
        ; HV == progn, T = Exprs -> translate_args(Exprs, GsList, Outs),
                                    append(GsH, GsList, Tmp),
                                    last(Outs, Out),
                                    Goals = Tmp
        ; HV == prog1, T = Exprs -> Exprs = [First|Rest],
                                    translate_expr(First, GsF, Out),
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
                                                           translate_expr(In,  Gi, Out),
                                                           append([GsH,[(Pv=V)],Gp,Gv,Gi], Goals)
        ; HV == 'let*', T = [Binds, Body] -> letstar_to_rec_let(Binds,Body,RecLet),
                                             translate_expr(RecLet,  Goals, Out)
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
                                                     translate_expr(Body, GsB, Out),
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
        ; translate_args(T, GsT, AVs),
          append(GsH, GsT, Inner),
          %Known function => direct call:
          ( is_list(AVs), 
            ( atom(HV), fun(HV), Fun = HV, AllAVs = AVs, IsPartial = false
            ; compound(HV), HV = partial(Fun, Bound), append(Bound,AVs,AllAVs), IsPartial = true
            ) % Check for type definition [:,HV,TypeChain]
            -> findall(TypeChain, catch(match('&self', [':', Fun, TypeChain], TypeChain, TypeChain), _, fail), TypeChains),
               list_to_set(TypeChains, UniqueTypeChains),
               ( UniqueTypeChains \= []
                 -> length(AllAVs, InputArity),
                    Arity is InputArity + 1,
                    ( incomplete_application_kind(Fun, Arity, ApplicationKind), ApplicationKind == overapplied
                      -> append(GsH, [throw_function_overapplication(Fun, InputArity)], Goals)
                       ; maplist({Fun,T,GsH,IsPartial,Bound,Out}/[TypeChain,BranchGoal]>>(
                                 typed_functioncall_branch(Fun, TypeChain, T, GsH, IsPartial, Bound, Out, BranchGoal)), UniqueTypeChains, Branches),
                         disj_list(Branches, Disj),
                         Goals = [Disj] )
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
          ; append(Inner, [reduce([HV|AVs], Out)], Goals) )).

%Generate actual function call or partial if arity not complete:
build_call_or_partial(Fun, AVs, Out, Inner, Extra, Goals) :- length(AVs, N),
                                                             Arity is N + 1,
                                                             ( arity(Fun, Arity)
                                                               -> resolve_memoization(Fun, AVs, Out, Goal),
                                                                  append(Inner, [Goal|Extra], Goals)
                                                                ; incomplete_application_kind(Fun, Arity, partial)
                                                               -> Out = partial(Fun, AVs),
                                                                  append(Inner, Extra, Goals)
                                                                ; append(Inner, [throw_function_overapplication(Fun, N)], Goals)
                                                             ).

%Type function call generation, returns function call plus typechecks for input and output:
typed_functioncall_branch(Fun, TypeChain, T, GsH, IsPartial, Bound, Out, BranchGoal) :-
    TypeChain = [->|Xs],
    append(ArgTypes, [OutType], Xs),
    translate_args_by_type(T, ArgTypes, GsT2, AVsTmp0),
    ( IsPartial -> append(Bound, AVsTmp0, AVsTmp) ; AVsTmp = AVsTmp0 ),
    append(GsH, GsT2, InnerTmp),
    length(AVsTmp, InputArity),
    CallArity is InputArity + 1,
    ( (OutType == '%Undefined%' ; OutType == '_' ; OutType == 'Atom')
       -> Extra = [], Result = Out
     ; arrow_type(OutType), arity(Fun, CallArity)
       -> arrow_adapter(OutType, _),
          Extra = [arrow_result(OutType, Result, Out)]
     ; Extra = [('get-type'(Out, OutType) *-> true ; 'get-metatype'(Out, OutType))], Result = Out ),
    build_call_or_partial(Fun, AVsTmp, Result, InnerTmp, Extra, GoalsList),
    goals_list_to_conj(GoalsList, BranchGoal).

%A concrete arrow declared as a function's result is a contract on the returned function.
%A function whose signature is known must be compatible with it. Otherwise the result must
%take as many inputs, and each application checks its inputs and its result. The contract
%is part of the function's own clause when all its declarations for that arity agree on
%the arrow, so every way of calling it gets the contract; a typed call checks it as well.
arrow_type(T) :- is_list(T), T = [Arrow, _|_], Arrow == (->), ground(T).

declared_arrow_result(F, N, Type) :-
    atom(F),
    findall(R, ( catch(match('&self', [':', F, Row], Row, Row), _, fail),
                 is_list(Row), Row = [Arrow|Ts], Arrow == (->), length(Ts, L), L =:= N + 1, last(Ts, R) ), Rs),
    sort(Rs, [Type]),
    arrow_type(Type).

arrow_result(Type, Value, Out) :-
    ( get_type_candidate(Value, _)
      -> once(get_type_candidate(Value, Type)), Out = Value
       ; Type = [->|Ts], length(Ts, Arity),
         ( atom(Value) -> arity(Value, Arity)
         ; nonvar(Value), Value = partial(Base, Bound), atom(Base), is_list(Bound),
           \+ arrow_adapter_for(_, Base),
           length(Bound, K), BaseArity is Arity + K, arity(Base, BaseArity),
           partial_has_type(Base, Bound, Ts) ),
         arrow_adapter(Type, Adapter),
         Out = partial(Adapter, [Value]) ).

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

%One checker per arrow, the type of what it returns; a nested arrow's checker exists first.
%Creation is serialised and published last, so concurrent first uses share one checker:
:- dynamic arrow_adapter_for/2.
arrow_adapter(Type, F) :- arrow_adapter_for(Type, F), !.
arrow_adapter(Type, F) :- with_mutex(petta_arrow_adapters,
                                     ( arrow_adapter_for(Type, F) -> true ; install_arrow_adapter(Type, F) )).

install_arrow_adapter(Type, F) :- Type = [->|Ts],
                                  append(InTypes, [OutType], Ts),
                                  same_length(InTypes, Args),
                                  maplist(type_check, Args, InTypes, Checks),
                                  ( arrow_type(OutType) -> arrow_adapter(OutType, _),
                                                           Apply = reduce([Callable|Args], Result),
                                                           OutCheck = arrow_result(OutType, Result, Out)
                                                         ; Apply = reduce([Callable|Args], Out),
                                                           type_check(Out, OutType, OutCheck) ),
                                  append(Checks, [Apply, OutCheck], Goals),
                                  goals_list_to_conj(Goals, Body),
                                  next_lambda_name(F),
                                  append([Callable|Args], [Out], HeadArgs),
                                  Head =.. [F|HeadArgs],
                                  assertz((Head :- Body)),
                                  length(HeadArgs, A),
                                  ( fun(F) -> true ; assertz(fun(F)) ),
                                  ( arity(F, A) -> true ; assertz(arity(F, A)) ),
                                  assertz(arrow_adapter_for(Type, F)).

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
