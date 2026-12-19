; Later patterns cannot erase or multiply an earlier answer, bind its
; variables, raise an error, or change the space.
(= (record-pattern $tag $v) (let $_ (add-atom &self (visited $tag)) $v))
!(test (collapse (case yes ((yes ok) ((empty) dead)))) (ok))
!(test (collapse (case yes ((yes ok) ((superpose (a b)) dead)))) (ok))
!(test (collapse (case (P 1 2) (((P $x 2) (+ $x 10)) ((let $x 9 (P $x 3)) bad)))) (11))
!(test (collapse (case yes ((yes ok) ((/ 1 0) dead)))) (ok))
!(test (collapse (case yes ((yes ok) ((record-pattern skipped no) dead)))) (ok))

; A key with no answers takes Empty. A matching arm commits even if its body fails.
!(test (collapse (case (empty) (((record-pattern normal no) dead) (Empty fallback)))) (fallback))
!(test (collapse (case yes ((yes (empty)) ((record-pattern later yes) bad) (Empty fallback)))) ())
!(test (collapse (match &self (visited $tag) $tag)) ())

; With an Empty arm, run the key before the normal patterns.
!(test (collapse (case (record-pattern key yes)
                   (((record-pattern first no) dead)
                    ((record-pattern next yes) (record-pattern body ok))
                    (Empty fallback)))) (ok))
!(test (collapse (match &self (visited $tag) $tag)) (key first next body))

; A later arm runs once for each key answer that reaches it.
!(test (collapse (case (superpose (1 2 1 2))
                   ((1 a) ((record-pattern second 2) b) (Empty fallback)))) (a b a b))
!(test (collapse (match &self (visited second) hit)) (hit hit))

; Each answer of a reached pattern gets a comparison. No answer gives no comparison.
!(test (collapse (case (k a) (((k (superpose (a b))) hit) ($x miss)))) (hit miss))
!(test (collapse (case yes (((empty) bad) (yes ok) (Empty fallback)))) ())
!(test (collapse (eval (case yes ((yes ok) ((empty) dead))))) (ok))

; Only a reached cut commits the enclosing clause, even if its pattern misses.
(= (skip-cut) (case 1 ((1 a) ((let $_ (cut) 2) b))))
(= (skip-cut) c)
!(test (collapse (skip-cut)) (a c))
(= (reach-cut) (case 1 (((let $_ (cut) 2) b) (1 a))))
(= (reach-cut) c)
!(test (collapse (reach-cut)) (a))
