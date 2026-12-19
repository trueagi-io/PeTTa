; A declaration describes calls with at most as many arguments as it has inputs.
; A unary declaration does not describe the binary equation, even with an arrow result.
(: pu-two (-> Number %Undefined%))
(= (pu-two $x $y) (+ $x $y))

(: cur-two (-> Number (-> Number Number)))
(= (cur-two $x $y) (+ $x $y))

; With declarations of two arities, each call uses the declarations that fit it.
(: md (-> Number Number))
(: md (-> Number Number Number))
(= (md $x) $x)
(= (md $x $y) $y)

!(test (pu-two 1 2) 3)
!(test (cur-two 1 2) 3)
!(test (pu-two (+ 1 1) (+ 2 2)) 6)

; A longer declaration also leaves an exact shorter equation untyped.
(: unary-only (-> Number Number Number))
(= (unary-only $x) (value $x))
!(test (unary-only (+ 1 1)) (value 2))
!(test (md 1 2) 2)
!(test (collapse (md 1 "s")) ())

; Partial calls and an exact single-arity signature keep their existing checks.
(: partial-extra (-> Number Number %Undefined%))
(= (partial-extra $a $b) (+ $a $b))
!(test ((partial-extra 1) 2) 3)
(: exact-extra (-> Number Number))
(= (exact-extra $x) (+ $x 1))
!(test (exact-extra 1) 2)
!(test (collapse (exact-extra "bad")) ())

; A partial has already received the first argument as data. Only the second is new.
(: carry-held (-> Atom Atom Atom %Undefined%))
(= (carry-held $x $y) (both $x $y))
!(test ((carry-held (+ 1 1)) (+ 2 2)) (quote (both (+ 1 1) 4)))
