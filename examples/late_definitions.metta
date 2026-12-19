;A name that is applied before it is defined is data:
(= (ask $x) (answer $x))
!(test (ask 1) (answer 1))

;Stored code follows when the definition arrives, and again when that one changes:
!(add-atom &self (= (answer $x) (done $x)))
!(test (ask 1) (done 1))
!(add-atom &self (= (done $x) (really $x)))
!(test (ask 1) (really 1))
!(remove-atom &self (= (answer $x) (done $x)))
!(add-atom &self (= (answer $x) (new $x)))
!(test (ask 1) (new 1))

;A function without equations answers with the expression, before its first one and after its last one:
!(test (early 1) (early 1))
(= (early $x) (+ $x 1))
(= (uses-early $x) (early $x))
!(test (uses-early 1) 2)
!(remove-atom &self (= (early $x) (+ $x 1)))
!(test (collapse (uses-early 1)) ((early 1)))
!(add-atom &self (= (early $x) (- $x 1)))
!(test (uses-early 1) 0)

;Also if it is declared, and the expression is no result of the declared type:
(: ready (-> Atom Bool))
(= (ready $x) True)
(= (uses-ready) (ready x))
!(test (uses-ready) True)
!(remove-atom &self (= (ready $x) True))
!(test (collapse (uses-ready)) ((ready x)))
!(assertzPredicate (Predicate (quote (ready x 999))))
!(test (collapse (uses-ready)) ())

; Register both names before translating the caller again. A rule counts translations.
; The equations themselves become available one by one, in file order.
!(bind! &translations (new-state 0))
(= (count-translation $x)
   (let $_ (change-state! &translations (+ (get-state &translations) 1)) (quote $x)))
!(add-translator-rule! count-translation)
(= (steps $x) (pair (step1 (count-translation $x)) (step2 $x)))
!(test (get-state &translations) 1)
!(import_prolog_function process_metta_string)
!(test (process_metta_string "(= (step1 $x) (+ $x 1)) !(steps 5) (= (step2 $x) (* $x 2)) !(steps 5)")
       (quote ((pair 6 (step2 5)) (pair 6 10))))
!(test (get-state &translations) 2)

;Also inside of data, in an anonymous function, and in the head of an equation:
(= (nested $x) (pair (quote (inner $x)) ((inner $x) 2)))
(= (mapped) (maplist (|-> ($x) (inner $x)) (1 2)))
(= (opened (inner $x)) $x)
!(add-atom &self (= (inner $x) (box $x)))
!(test (nested 1) (pair (quote (inner 1)) ((box 1) 2)))
!(test (mapped) ((box 1) (box 2)))
!(test (opened (box 3)) 3)

;Equations keep their order, and the other ones stay as they are:
(= (several) a)
(= (several) (late))
(= (several) c)
!(add-atom &self (= (late) b))
!(test (collapse (several)) (a b c))

;The head fixes the number of arguments. Another number can arrive later, too:
(= (two-arguments) (add 1 2))
(= (one-argument) (add 1))
(= (add $x $y) (+ $x $y))
!(test ((one-argument) 2) 3)
!(add-atom &self (= (add $x) (|-> ($y) (* $x $y))))
!(test ((one-argument) 2) 2)
!(test (two-arguments) 3)

;A function can come from Prolog:
(= (native $x) (native-double $x))
!(assertzPredicate (Predicate (quote (native-double 4 8))))
!(test (native 4) (native-double 4))
!(import_prolog_function native-double)
!(test (native 4) 8)

;The Prolog predicate of the same name only comes with an import, also for a call through a variable:
(= (plus $x) (one $x))
(= (apply-two $f $x $y) ($f $x $y))
!(test (case (catch (apply-two plus 1 2)) (((Error $kind $info) (no plus of two)))) (no plus of two))
!(import_prolog_function plus)
!(test (plus 1) (one 1))
!(test (plus 1 2) 3)
!(test (apply-two plus 1 2) 3)
!(test (process_metta_string "!(succ 1) (= (succ $x) (S $x)) !(succ 1)") (quote ((succ 1) (S 1))))

;Clauses from Prolog take the place of the expression:
!(test (process_metta_string "!(facts 1) !(assertzPredicate (Predicate (quote (facts 1 10)))) !(facts 1) (= (facts $x) $x)") (quote ((facts 1) true 10)))

;A transaction that fails leaves nothing behind:
(= (tried) (attempt))
!(test (collapse (transaction (let $u (add-atom &self (= (attempt) 1)) (empty)))) ())
!(test (tried) (attempt))
!(test (process_metta_string "!(attempt) (= (attempt) 0) !(remove-atom &self (= (attempt) 0))") (quote ((attempt) true)))
!(test (collapse (transaction (let $u (add-atom &self (= (attempt) 2)) (tried)))) (2))
!(test (collapse (tried)) (2))

;Two functions that arrive at the same time:
(= (both) (pair (left) (right)))
!(test (collapse (hyperpose ((add-atom &self (= (left) 1)) (add-atom &self (= (right) 2))))) (True True))
!(test (collapse (both)) ((pair 1 2)))

;A translator rule that adds an equation does so once, so a function that uses it keeps its translation:
!(add-translator-rule! definer)
(= (definer) (let $u (add-atom &self (= (made) 1)) (quote ok)))
(= (uses-rule) (pair (definer) (afterwards)))
!(add-atom &self (= (afterwards) 2))
!(test (collapse (made)) (1))
!(remove-atom &self (= (uses-rule) (pair (definer) (afterwards))))
!(add-atom &self (= (uses-rule) (no-rule)))
!(add-atom &self (= (no-rule) 3))
!(test (uses-rule) 3)

;Data stays a structure, so a function still runs backwards after it was translated again:
(= (add-nat Zero $y) (same $y))
(= (add-nat (Next $x) $y) (Next (add-nat $x $y)))
!(add-atom &self (= (same $x) $x))
!(test (let (add-nat $x (Next Zero)) (Next (Next (Next Zero))) $x) (Next (Next Zero)))

; A real equation can return the syntax of its own call. Its result still has to be a Bool.
(: echo-bool (-> Atom Bool))
(= (echo-bool $x) (quote (echo-bool $x)))
!(test (collapse (let $r (echo-bool a) (add-atom &self (accepted $r)))) ())
!(test (collapse (match &self (accepted $x) $x)) ())

; A Prolog clause can return the same shape, even before the first equation.
(: native-bool (-> Atom Bool))
!(assertzPredicate (Predicate (quote (native-bool a (native-bool a)))))
!(test (collapse (native-bool a)) ())
(= (native-bool $x) True)
!(test (collapse (native-bool a)) (True))

; Removing the equation during the call only affects the next call.
(: retire-bool (-> Atom Bool))
(= (retire-bool $x)
   (let $_ (remove-atom &self (= (retire-bool $v) $body)) (quote (retire-bool $x))))
!(test (collapse (retire-bool a)) ())
!(test (collapse (retire-bool a)) (quote ((retire-bool a))))

; No rule runs in a held argument. An evaluated argument expands once.
(: hold-input (-> Atom %Undefined%))
(= (hold-input $x) $x)
(: take-number (-> Number Number))
(= (take-number $x) $x)
(= (count-rule) (let $_ (add-atom &self ticked) 42))
!(add-translator-rule! count-rule)
(= (hold-test) (pair (hold-input (count-rule)) (late-input 1)))
!(add-atom &self (= (late-input $x) done))
!(test (hold-test) (quote (pair (count-rule) done)))
!(test (collapse (match &self ticked ticked)) ())
!(test (take-number (count-rule)) 42)
!(test (collapse (match &self ticked ticked)) (ticked))
!(test (collapse (let $form (cons take-number (cons "bad" $tail)) (eval $form))) ())

; Only expand an installed rule at the requested arity.
!(add-translator-rule! expand-late)
(= (using-rule $x) (expand-late $x))
!(test (expand-late 1) (quote (expand-late 1)))
(= (expand-late $x) (quote (+ $x 1)))
!(test (using-rule 5) 6)
!(test (expand-late 1) 2)
!(test (expand-late 1 2) (quote (expand-late 1 2)))
(= (expand-late $x $y) (quote (+ $x $y)))
!(test (expand-late 1 2) 3)
!(remove-atom &self (= (expand-late $x $y) $body))
!(test (expand-late 1 2) (quote (expand-late 1 2)))
!(test (expand-late 1) 2)

; A rule registered before its name has any equations must also wait.
!(add-translator-rule! waiting-rule)
(= (waiting-caller $x) (waiting-rule $x))
!(test (waiting-caller 2) (quote (waiting-rule 2)))
!(add-atom &self (= (waiting-rule $x) (quote (+ $x 1))))
!(test (waiting-caller 2) 3)

;A translator rule may also arrive after its use, declared before or after its equation:
(= (uses-late-rule $x) (late-rule $x))
(= (late-rule $x) (quote (+ $x 1)))
!(add-translator-rule! late-rule)
!(test (uses-late-rule 5) 6)
(= (loops) (each $x (1 2) (* 2 $x)))
!(process_metta_string "(: each (-> Atom _ Atom _)) (= (each $var $list $body) (quote (let $var (superpose $list) $body))) !(add-translator-rule! each)")
!(test (collapse (loops)) (2 4))
