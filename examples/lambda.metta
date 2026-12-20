;fake lambda (works in H-E MeTTa too):
(: apply (-> Atom %Undefined% %Undefined%))
(= (apply (lambda $var $body) $arg)
   (eval (let $var $arg $body)))

(= (applyL1)
   (apply (lambda $x (+ $x 1)) 2))

(= (applyL2)
   (apply (lambda ($x $y) (+ $x $y)) (2 7)))

!(test (applyL1) 3)
!(test (applyL2) 9)

;Proper lambdas that act as first-class compiled functions:
!(test (maplist (|-> ($a) (+ 1 $a)) (1 2 3))
       (2 3 4))

!(test ((|-> ($acc $e) (or (== 1 $e) $acc)) False 1)
       True)

(= (myfunc $a $b) (cons $a $b))

!(test (let $f (myfunc 42)
            ((|-> ($x) ($f ($x 2 3))) 43))
       (42 43 2 3))

!(test (((|-> ($x $y) (42 $x $y)) 43) 44)
       (42 43 44))

(= (myfunc2 $mylambda)
   ($mylambda 43 44))

!(test (let* (($k 45)
              ($lambda (|-> ($x $y) (42 $x $y $k))))
             (myfunc2 $lambda))
       (42 43 44 45))

;A function returning a lambda takes the arguments its head names. Its result is a
;value; apply it explicitly. Each application gets fresh local variables:
(= (adder $k) (|-> ($x) (let $y (+ $k $x) $y)))
!(test (let $f (adder 7) (Both ($f 1) ($f 2)))
       (Both 8 9))
!(test ((adder 7) 1)
       8)
!(test (repr (catch (adder 7 1)))
       "(Error (domain_error (function_input_arities adder (1)) 2) none)")
!(test (let $k 7 (let $f (|-> ($x) (let $y (+ $k $x) $y)) (Both ($f 1) ($f 2))))
       (Both 8 9))

;The creator's choices and effects happen once per call:
(= (pick) (|-> ($x) (let $y $x (L $y))))
(= (pick) (|-> ($x) (let $y $x (R $y))))
!(test (collapse (let $f (pick) (Both ($f 1) ($f 2))))
       ((Both (L 1) (L 2)) (Both (R 1) (R 2))))
(= (counted-adder $k) (let $u (add-atom &self (made $k)) (|-> ($x) (+ $k $x))))
!(test (let $f (counted-adder 7) (Both ($f 1) ($f 2)))
       (Both 8 9))
!(test (collapse (match &self (made $k) $k))
       (7))

;A declared function result is checked when the returned function is applied:
(: add-to (-> Number (-> Number Number)))
(= (add-to $k) (|-> ($x) (+ $k $x)))
!(test ((add-to 7) 2)
       9)
(: apply-to-2 (-> (-> Number Number) Number))
(= (apply-to-2 $f) ($f 2))
!(test (apply-to-2 (add-to 7))
       9)

;The contract belongs to the function however it is called, and is checked before the body runs:
(: guarded (-> Number (-> Number Number)))
(= (guarded $k) (|-> ($x) (let $u (add-atom &self (hit $x)) $k)))
!(test (collapse (let $f (reduce (guarded 7)) ($f bad)))
       ())
!(test (collapse (match &self (hit $v) $v))
       ())

; When the declaration follows the equation the call itself wraps the result.
(= (late-adder $x) (|-> ($y) (+ $x $y)))
(: late-adder (-> Number (-> Number Number)))
!(test ((late-adder 2) 3) 5)
!(test (collapse ((late-adder 2) bad)) ())

; Once the last equation is gone, the expression can only match its own arguments.
!(remove-atom &self (= (late-adder $x) $body))
!(test (collapse (late-adder 2)) (quote ((late-adder 2))))
!(test (collapse (let (late-adder 99) (late-adder 2) accepted)) ())

; The selected declaration determines the returned function's input and output types.
(: make-id (-> Number (-> Number Number)))
(: make-id (-> String (-> String String)))
(= (make-id $x) (|-> ($y) (let $_ (add-atom &self (used-id $y)) $y)))
!(test (collapse ((make-id 1) 2)) (2))
!(test (collapse ((make-id "a") "b")) ("b"))
!(test (collapse ((make-id 1) "bad")) ())
!(test (collapse ((make-id "a") 3)) ())
!(test (collapse (match &self (used-id $x) $x)) (2 "b"))
!(test (get-type (make-id 1)) (-> Number Number))
!(test (get-type (make-id "a")) (-> String String))

; A returned function can still fail its result check after accepting an input.
(: wrong-result (-> Number (-> Number Number)))
(: wrong-result (-> String (-> String String)))
(= (wrong-result $x) (|-> ($y) True))
!(test (collapse ((wrong-result 1) 2)) ())
!(test (collapse ((wrong-result "a") "b")) ())

; K keeps its first input. The second input can have a different type on each call.
(: konst (-> $a (-> $b $a)))
(= (konst $x) (|-> ($y) $x))
!(test ((konst 1) "hello") 1)
!(test (let $f (konst 7) (both ($f 2) ($f "s"))) (both 7 7))
!(test (let $f (konst "x") (map-atom (1 True "s") $f)) ("x" "x" "x"))
!(test (let (-> $t Number) (get-type (konst 1)) (is-var $t)) True)

; Run K backwards. The result determines the captured variable alone.
!(test (let 42 ((konst $x) $y) (both $x (is-var $y))) (both 42 True))
!(test (collapse ((konst 7) (superpose (a b a)))) (7 7 7))
!(test (collapse ((konst 7) (empty))) ())

; A concrete checker and an open one must coexist in either order.
!(test (collapse ((add-to 7) "s")) ())
(: use-bool (-> (-> Bool Number) Number))
(= (use-bool $f) ($f True))
!(test (use-bool (konst 8)) 8)
(: bad-konst (-> $a (-> $b $a)))
(= (bad-konst $x) (|-> ($y) "wrong"))
!(test (collapse ((bad-konst 7) True)) ())

; A declaration can fill open slots in the expected arrow.
(: numeric-only (-> Number Number))
(= (numeric-only $x) $x)
(: narrow (-> Number (-> $b Number)))
(= (narrow $x) numeric-only)
!(test (narrow 0) numeric-only)
!(test ((narrow 0) 3) 3)
(: incompatible (-> Number (-> String Number)))
(= (incompatible $x) numeric-only)
!(test (collapse (incompatible 0)) ())

; Selecting a named operation by a key keeps its declared type.
(: plus2 (-> Number Number))
(= (plus2 $x) (+ $x 2))
(: operation (-> Atom (-> $a $b)))
(= (operation plus) plus2)
!(test ((operation plus) 5) 7)
(handler plus plus2)
(= (operation stored) (match &self (handler plus $f) $f))
!(test (let $f (operation stored) ($f 5)) 7)

; Two type witnesses can support one application. Keep the shared type
; through a partial, and run the body only once.
(: two-types LeftType)
(: two-types RightType)
(: just-right RightType)
(: same-maker (-> Number (-> $t $t Bool)))
(= (same-maker $x) (|-> ($a $b) (let $_ (add-atom &self checked-once) True)))
!(test (collapse (((same-maker 1) two-types) just-right)) (True))
!(test (collapse ((same-maker 1) two-types two-types)) (True))
!(test (collapse ((same-maker 1) 2 "s")) ())
!(test (collapse (match &self checked-once checked-once)) (checked-once checked-once))

; One returned value may have several signatures. Receiving it or
; calling it runs once. A real choice still supplies two inputs.
(: offset (-> Number (-> Number Number)))
(: offset (-> Number (-> %Undefined% %Undefined%)))
(= (offset $x) (|-> ($y) (let $_ (add-atom &self (offset-ran $y)) (+ $x $y))))
!(test (collapse (let $f (offset 1) received)) (received))
!(test (collapse ((offset 1) 2)) (3))
!(test (collapse ((offset 1) (superpose (4 4)))) (5 5))
!(test (collapse (match &self (offset-ran $y) $y)) (2 4 4))

; Each invocation selects its own signature. Do not mix the input of
; one declaration with the output of another.
(: relay (-> Number (-> Number Number)))
(: relay (-> Number (-> String String)))
(= (relay $x) (|-> ($y) $y))
!(test (let $f (relay 1) (both ($f 2) ($f "s"))) (both 2 "s"))
!(test (collapse (get-type (relay 1))) ((-> Number Number) (-> String String)))
(: mismatch (-> Number (-> Number Number)))
(: mismatch (-> Number (-> String String)))
(= (mismatch $x) (|-> ($y) (let $_ (add-atom &self (tried $y)) "s")))
!(test (collapse ((mismatch 1) 2)) ())
!(test (collapse ((mismatch 1) True)) ())
!(test (collapse (match &self (tried $y) $y)) (2))

; A prefix can leave two arrows, even when only one declaration
; produced them. Keep both through a partial or a nested result.
(: staged (-> Number (-> Number Number Number)))
(: staged (-> Number (-> Number String String)))
(= (staged $x) (|-> ($y $z) $z))
!(test (let $f ((staged 1) 2) (both ($f 3) ($f "s"))) (both 3 "s"))
!(test (collapse (get-type ((staged 1) 2))) ((-> Number Number) (-> String String)))
(: just-left LeftType)
(: project (-> Number (-> $t (-> $t Number))))
(= (project $x) (|-> ($y) (|-> ($z) $x)))
!(test (let $f ((project 8) two-types) (both ($f just-left) ($f just-right))) (both 8 8))

; An unrestricted result already admits the callable as it stands.
(: optional-check (-> Number %Undefined%))
(: optional-check (-> Number (-> Number Number)))
(= (optional-check $x) (|-> ($y) $y))
!(test (collapse ((optional-check 0) 7)) (7))
!(test (collapse ((optional-check 0) "s")) ("s"))

; The same returned symbol can accept more than one arity.
(= (either-size $x) $x)
(= (either-size $x $y) $y)
(: select-size (-> Number (-> Number Number)))
(: select-size (-> Number (-> String Number Number)))
(= (select-size $n) either-size)
!(test (let $f (select-size 0) (both ($f 1) ($f "s" 2))) (both 1 2))

; The caller can supply the result. Check that pattern before accepting
; an ordinary value, even if it determines only part of the tuple.
(: swap-kinds (-> (Number String) (String Number)))
(: swap-kinds (-> (String Number) (Number String)))
(= (swap-kinds ($a $b)) ($b $a))
!(test (collapse (let (1 "s") (swap-kinds $p) $p)) (("s" 1)))
!(test (collapse (let ("s" 1) (swap-kinds $p) $p)) ((1 "s")))
!(test (collapse (let (1 2) (swap-kinds $p) $p)) ())
!(test (collapse (let (True $b) (swap-kinds $p) $p)) ())
!(test (collapse (let (1 $b) (swap-kinds $p) (is-var $b))) (True))

; The same rule applies through a returned function. The result must
; satisfy a signature that accepted this input.
(: twin-of (-> Number (-> Number (Number Number))))
(: twin-of (-> Number (-> String (String String))))
(= (twin-of $x) (|-> ($y) ($y $y)))
!(test (collapse (let (3 3) ((twin-of 1) $y) $y)) (3))
!(test (collapse (let $f (twin-of 1) (let ("s" "s") ($f $y) $y))) ("s"))
!(test (collapse (let (True True) ((twin-of 1) $y) $y)) ())
!(test (collapse (let (1 2) ((twin-of 1) $y) $y)) ())
