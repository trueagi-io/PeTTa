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
