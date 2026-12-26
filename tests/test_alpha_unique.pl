:- ensure_loaded('../src/metta').
:- use_module(library(plunit)).

:- begin_tests(alpha_unique).

% Hashes vary between SWI releases. Search a deterministic sequence of
% distinct edges and fail the test if it yields no collision.
edge(term_hash, N, [edge, N, Square]) :- Square is N*N.
edge(variant_hash, N, [edge, N, _]).

colliding_edges(Hash, A, B) :-
    setup_call_cleanup(
        trie_new(Seen),
        once(find_collision(Hash, Seen, A, B)),
        trie_destroy(Seen)).

find_collision(Hash, Seen, A, B) :-
    between(1, 500000, N),
    edge(Hash, N, B),
    call(Hash, B, Key),
    ( trie_lookup(Seen, Key, Previous) ->
        edge(Hash, Previous, A)
    ; trie_insert(Seen, Key, N), fail
    ).

test(term_hash_collision_preserves_both_edges) :-
    colliding_edges(term_hash, A, B),
    user:'alpha-unique-atom'([A,B,A], Unique),
    assertion(Unique == [A,B]),
    once(user:eval([collapse, ['alpha-unique', [superpose, [A,B,A]]]], Stream)),
    assertion(Stream == [A,B]).

test(variant_hash_collision_keeps_first_representatives) :-
    colliding_edges(variant_hash, A, B),
    copy_term(A, Renamed),
    user:'alpha-unique-atom'([A,B,Renamed], Unique),
    assertion(Unique == [A,B]).

test(delayed_goal_survives_deduplication) :-
    freeze(X, Woke = true),
    user:'alpha-unique-atom'([[edge,X],[edge,Y]], Unique),
    assertion(Unique == [[edge,X]]),
    assertion(var(Woke)),
    X = bound,
    assertion(Woke == true),
    assertion(var(Y)).

:- end_tests(alpha_unique).
