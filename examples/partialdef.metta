(= (mp) (+))

!(test (mp 1 1) 2)

(= (.. $f1 $f2 $arg) ($f1 ($f2 $arg)))

(= (plus1times2) (.. (* 2) (+ 1)))

!(test (plus1times2 1) 4)

; A partial in the body supplies the remaining arguments of the compiled function.
(: pu (-> Number %Undefined%))
(= (pu $x) (+ $x))

(: cur (-> Number (-> Number Number)))
(= (cur $x) (+ $x))

!(test (pu 1 2) 3)
!(test (cur 1 2) 3)
