:- use_module(library(dcg/basics)). %blanks/0, number/1, string_without/2

%Generate a MeTTa S-expression string from the Prolog list (inverse parsing):
%Variable names are minted from a per-call counter in first-occurrence order and
%cached on the variable itself (an attribute travels with the variable through
%GC, unlike SWI's internal display name, and lookup is O(1)).  Counter names
%make the two printing invariants hold by construction: one variable never
%prints under two names, and two variables never print under one.
swrite(Term, String) :-
        setup_call_cleanup(true,
            with_output_to(string(String), swrite_exp(Term, 0, _)),
            swrite_cleanup(Term)).

swrite_cleanup(Term) :-
        term_attvars(Term, Vars),
        maplist([V]>>del_attr(V, petta_swrite_name), Vars).

%The attribute carries serializer-local identity only.  A caller may alias the
%output with an input variable, so unification may reach this hook; it imposes
%no constraint on the value.
petta_swrite_name:attr_unify_hook(_, _).

%Each term is written straight to a string stream, not built as one code list, and
%every clause commits, so printing leaves no choice point.
swrite_exp(Var, C0, C)   :- var(Var), !,
                            (   get_attr(Var, petta_swrite_name, N)
                            ->  C = C0
                            ;   N = C0, C is C0 + 1,
                                put_attr(Var, petta_swrite_name, N)
                            ),
                            format("$_~d", [N]).
swrite_exp(Num, C, C)    :- number(Num), !, write(Num).
%A string is printed as a MeTTa string literal.  Only iterate over the
%codes when a character has to be escaped: the printed form must be a
%valid literal, both so that swrite/sread round-trip and so that a result
%containing a control character stays on one line.
swrite_exp(Str, C, C)    :- string(Str), !, put_char('"'),
                            ( split_string(Str, "\\\"\n\t\r", "", [_]) -> write(Str)
                            ; string_codes(Str, Cs), escape_string_codes(Cs, Es), format("~s", [Es]) ),
                            put_char('"').
swrite_exp(Atom, C, C)   :- atom(Atom), !, write(Atom).
swrite_exp([H|T], C0, C) :- \+ is_list([H|T]), !, write('(cons '),
                            swrite_exp(H, C0, C1), put_char(' '), swrite_exp(T, C1, C), put_char(')').
swrite_exp([H|T], C0, C) :- !, put_char('('), swrite_seq(T, H, C0, C), put_char(')').
swrite_exp([], C, C)     :- !, write('()').
swrite_exp(Term, C0, C)  :- Term =.. [F|Args], put_char('('), write(F),
                            foldl(swrite_arg, Args, C0, C), put_char(')').

swrite_seq([], X, C0, C)      :- swrite_exp(X, C0, C).
swrite_seq([Y|Ys], X, C0, C)  :- swrite_exp(X, C0, C1), put_char(' '), swrite_seq(Ys, Y, C1, C).

swrite_arg(X, C0, C) :- put_char(' '), swrite_exp(X, C0, C).

%Escape the characters that cannot appear raw in a MeTTa string literal
%that must also stay on a single line.
escape_string_codes([], []).
escape_string_codes([0'\\|T], [0'\\,0'\\|R]) :- !, escape_string_codes(T, R).
escape_string_codes([0'"|T], [0'\\,0'"|R]) :- !, escape_string_codes(T, R).
escape_string_codes([0'\n|T], [0'\\,0'n|R]) :- !, escape_string_codes(T, R).
escape_string_codes([0'\t|T], [0'\\,0't|R]) :- !, escape_string_codes(T, R).
escape_string_codes([0'\r|T], [0'\\,0'r|R]) :- !, escape_string_codes(T, R).
escape_string_codes([H|T], [H|R]) :- escape_string_codes(T, R).

%Read S string or atom, extract codes, and apply DCG (parsing):
sread(S, T) :- ( atom_string(A, S),
                 atom_codes(A, Cs),
                 phrase(sexpr(T, [], _), Cs)
               -> true ; format(atom(Msg), 'Parse error in form: ~w', [S]), throw(error(syntax_error(Msg), none)) ).

%An S-Expression is a parentheses-nesting of S-Expressions that are either numbers, variables, sttrings, or atoms:
sexpr(S,E,E)  --> blanks, string_lit(S), blanks, !.
sexpr(T,E0,E) --> blanks, "(", blanks, seq(T,E0,E), blanks, ")", blanks, !.
sexpr(N,E,E)  --> blanks, number(N), ( lookahead_any(" ()\t\n\r") ; \+ [_] ), blanks, !.
sexpr(V,E0,E) --> blanks, var_symbol(V,E0,E), blanks, !.
sexpr(A,E,E)  --> blanks, atom_symbol(A), blanks.

%Helper for strange atoms that aren't numbers, e.g. 1_2_3:
lookahead_any(Terms, S, E) :- string_codes(Terms,SC), S = [Head | _], member(Head,SC), !, S = E.

%Recursive processing of S-Expressions within S-Expressions:
seq([X|Xs],E0,E2) --> sexpr(X,E0,E1), blanks, seq(Xs,E1,E2).
seq([],E,E)       --> [].

%Variables start with $, and keep track of them: re-using exising Prolog variables for variables of same name:
var_symbol(V,E0,E) --> "$", token(Cs), { atom_chars(N, Cs), ( N == '_' -> V = _, E = E0 ; memberchk(N-V0, E0) -> V = V0, E = E0 ; V = _, E = [N-V|E0] ) }.

%Atoms are derived from tokens:
atom_symbol(A) --> token(Cs), { string_codes("\"", [Q]), ( Cs = [Q|_] -> append([Q|Body], [Q], Cs), %"str" as string
                                                                         string_codes(A, Body)
                                                                       ; atom_codes(R, Cs),         %others are atoms
                                                                         ( R = 'True' -> A = true
                                                                                       ; R = 'False'
                                                                                         -> A = false
                                                                                          ; A = R ))}.

%A token is a non-empty string without whitespace:
token(Cs) --> string_without(" \t\r\n()", Cs), { Cs \= [] }.

%Just string literal handling from here-on:
string_lit(S) --> "\"", string_chars(Cs), "\"", { string_codes(S, Cs) }.
string_chars([]) --> [].
string_chars([C|Cs]) --> [C], { C =\= 0'", C =\= 0'\\ }, !, string_chars(Cs).
string_chars([C|Cs]) --> "\\", [X], { (X=0'n->C=10; X=0't->C=9; X=0'r->C=13; C=X) }, string_chars(Cs).
