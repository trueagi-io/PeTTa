; tests for alpha-unique-atom 

; 1 Basic duplicates with different variables
!(test (=alpha (alpha-unique-atom ((link $x human) (link $y human) (link $z human)))
               ((link $a human)))
       True)

!(test (=alpha (alpha-unique-atom ((parent $x human) (parent $y human) (child $z human)))
               ((parent $a human) (child $b human)))
       True)

; 2 Different functors
!(test (=alpha (alpha-unique-atom ((parent $x human) (child $y human) (friend $z human)))
               ((parent $a human) (child $b human) (friend $c human)))
       True)

!(test (=alpha (alpha-unique-atom ((likes $x) (hates $y) (knows $z)))
               ((likes $a) (hates $b) (knows $c)))
       True)

; 3 Nested structures
!(test (=alpha (alpha-unique-atom ((link (foo $x) human) (link (foo $y) human) (link (bar $z) human)))
               ((link (foo $a) human) (link (bar $b) human)))
       True)

!(test (=alpha (alpha-unique-atom ((parent (child $x) human) (parent (child $y) human) (parent (child $x) human)))
               ((parent (child $a) human)))
       True)

; 4 Mix of unique and duplicates
!(test (=alpha (alpha-unique-atom ((link $x human) (parent $x human) (link $y human) (parent $z human) (link $x human)))
               ((link $a human) (parent $a human)))
       True)

!(test (=alpha (alpha-unique-atom ((foo $x) (foo $y) (bar $x) (foo $x) (bar $y)))
               ((foo $a) (bar $a)))
       True)

; 5 Numbers and atoms
!(test (=alpha (alpha-unique-atom (1 2 2 3 1 4 4 5))
               (1 2 3 4 5))
       True)

!(test (=alpha (alpha-unique-atom (a b a c b d e a))
               (a b c d e))
       True)

; 6 Empty and single-element lists
!(test (=alpha (alpha-unique-atom ())
               ())
       True)

!(test (=alpha (alpha-unique-atom (1))
               (1))
       True)

!(test (=alpha (alpha-unique-atom ((link $x human)))
               ((link $a human)))
       True)

!(test (=alpha (alpha-unique-atom ($x))
               ($a))
       True)

!(test (=alpha (alpha-unique-atom (() ()))
               (()))
       True)

; 7 Repeated variables vs distinct variables
!(test (=alpha (alpha-unique-atom ((f $x $x) (f $a $b) (f $y $y) (f $c $d)))
               ((f $u $u) (f $v $w)))
       True)

; 8 Constants vs variables
!(test (=alpha (alpha-unique-atom ((f 1) (f $x) (f 1) (f $y)))
               ((f 1) (f $a)))
       True)

; 9 Deeply nested structures with variables
!(test (=alpha (alpha-unique-atom ((f (g (h $x))) (f (g (h $y))) (f (g (h 1)))))
               ((f (g (h $a))) (f (g (h 1)))))
       True)

; 10 Mixed atoms, numbers, and expressions
!(test (=alpha (alpha-unique-atom (5 5 (5) (5) (link $x) (link $y)))
               (5 (5) (link $a)))
       True)

; 11 The original term_hash collision on main
!(test (=alpha (alpha-unique-atom ((item 1253) (item 1563)))
               ((item 1253) (item 1563)))
       True)

; 12 The original variant_hash collision on main
!(test (=alpha (alpha-unique-atom ((item 817 $x) (item 5406 $y) (item 817 $z)))
               ((item 817 $a) (item 5406 $b)))
       True)

; 13 Stable checks this list result as an Expression.
(: typed-unique (-> Number Symbol Expression))
(= (typed-unique $n $s) (alpha-unique-atom ((pair $n $s) (pair $n $s) (pair 1 a))))
!(test (=alpha (typed-unique 1 a)
               ((pair 1 a)))
       True)

; 14 These edges share term_hash on SWI-Prolog 10.1.21 and 11.1.0.
; Both the list and stream forms must preserve their first occurrences.
!(test (alpha-unique-atom ((edge 104117 10840349689) (edge 112726 12707151076) (edge 104117 10840349689)))
       ((edge 104117 10840349689) (edge 112726 12707151076)))

!(test (collapse (alpha-unique (superpose ((edge 104117 10840349689) (edge 112726 12707151076) (edge 104117 10840349689)))))
       ((edge 104117 10840349689) (edge 112726 12707151076)))

; 15 Both edges share variant_hash on the same SWI versions.
; The last edge repeats the first with a fresh variable.
!(test (=alpha (alpha-unique-atom ((edge 2478 $x) (edge 64130 $y) (edge 2478 $z)))
               ((edge 2478 $a) (edge 64130 $b)))
       True)
