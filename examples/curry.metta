(= (f $a $b) (+ $a $b))

(= (g $a $b $c) (+ $c (+ $a $b)))

(= (show) (repr (f 1)))

!(test (repr (f 1)) "(partial f (1))")
!(test ((f 1) 2) 3)
!(test (repr (g 1 2)) "(partial g (1 2))")

(= (h $A $B)
   (append ($A) $B))

!(test ((h 42) (1 2 3)) (42 1 2 3))
!(test (repr (h 42)) "(partial h (42))")
!(test (map-atom (1 2 3) (+ 1)) (2 3 4))

; Too many arguments are an error, both for compiled and runtime-dispatched calls.
!(test (repr (catch (+ 1 2 3)))
       "(Error (domain_error (function_input_arities + (2)) 3) none)")
!(test (repr (catch (reduce (+ 1 2 3))))
       "(Error (domain_error (function_input_arities + (2)) 3) none)")

; A gap between overloaded arities is still a valid partial application.
(= (overloaded-curry $a) $a)
(= (overloaded-curry $a $b $c) (+ $a (+ $b $c)))
!(test (repr (overloaded-curry 1 2)) "(partial overloaded-curry (1 2))")

; A direct call with too many arguments raises when reached, before its
; operands run. An earlier partial keeps the effects of obtaining it.
(= (one $x) (let $u (add-atom &self (event body)) $x))
!(test (repr (catch (one (empty) 2)))
       "(Error (domain_error (function_input_arities one (1)) 2) none)")
!(test (if false (one 1 2) ok) ok)
!(test (repr (catch (one 1 (/ 1 0))))
       "(Error (domain_error (function_input_arities one (1)) 2) none)")
!(test (repr (catch (one (add-atom &self (event arg)) 2)))
       "(Error (domain_error (function_input_arities one (1)) 2) none)")
!(test (repr (catch ((f (let $_ (add-atom &self (event first)) 1))
                     (add-atom &self (event second)) 3)))
       "(Error (domain_error (function_input_arities f (2)) 3) none)")
!(test (collapse (match &self (event $e) $e)) (quote (first)))
