(= (mp) (+))

!(test ((mp) 1 1) 2)

(= (.. $f1 $f2 $arg) ($f1 ($f2 $arg)))

(= (plus1times2) (.. (* 2) (+ 1)))

!(test ((plus1times2) 1) 4)

; Returning a partial also leaves the creator's arity unchanged.
(: pu (-> Number %Undefined%))
(= (pu $x) (+ $x))
(: cur (-> Number (-> Number Number)))
(= (cur $x) (+ $x))
!(test ((pu 1) 2) 3)
!(test ((cur 1) 2) 3)
!(test (repr (catch (pu 1 2))) "(Error (domain_error (function_input_arities pu (1)) 2) none)")
!(test (repr (catch (cur 1 2))) "(Error (domain_error (function_input_arities cur (1)) 2) none)")
