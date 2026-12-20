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

; A computed pattern contributes its matches. If it has none, try the next arm.
!(test (collapse (case (k a) (((k (superpose (a b))) hit) ($x miss)))) (hit))
!(test (collapse (case yes (((empty) bad) (yes ok) (Empty fallback)))) (ok))
!(test (collapse (eval (case yes ((yes ok) ((empty) dead))))) (ok))

; A cut inside a pattern is local to the attempt. A cut in a body still commits.
(= (skip-cut) (case 1 ((1 a) ((let $_ (cut) 2) b))))
(= (skip-cut) c)
!(test (collapse (skip-cut)) (a c))
(= (reach-cut) (case 1 (((let $_ (cut) 2) b) (1 a))))
(= (reach-cut) c)
!(test (collapse (reach-cut)) (a c))
(= (body-cut) (case 1 (((superpose (1 1)) (let $_ (cut) a)) ($z b))))
(= (body-cut) c)
!(test (collapse (body-cut)) (a))

; Take every match in the first matching arm. A miss does not bind
; the next arm or cause a fallback alongside a genuine match.
(= (parent ann) bob)
(= (parent bob) cid)
(= (parent tom) cid)
!(test (collapse (case cid (((parent $x) (child-of $x)) ($x (other $x)))))
       ((child-of bob) (child-of tom)))
!(test (collapse (case cid (((parent $x) (child-of $x)) ($y (other $y)))))
       ((child-of bob) (child-of tom)))
!(test (collapse (case zoe (((parent $x) (child-of $x)) ($x (other $x)))))
       ((other zoe)))
!(test (collapse (let $x ann (case cid (((parent $x) yes) ($z (other $x)))))) ((other ann)))
!(test (collapse (case cid (((parent $x) (empty)) ($z no)))) ())
!(test (collapse (case b (((superpose (a b b c)) hit) ($z miss)))) (hit hit))
!(test (collapse (case (P 1 2) (((let $x 9 (P $x 3)) bad) ((P $x 2) (+ $x 10))))) (11))

; The caller can supply the result. Unselected bodies cannot bind it.
!(test (collapse (let no (case zoe (((parent $x) (let $_ 1 $x)) ($x no))) $x)) (zoe))
!(test (collapse (let no (case cid (((parent $x) (let $_ 1 $x)) ($x no))) $x)) ())

; Compare what the call actually returns. Asking a call for the key
; in advance can select a fallback clause it would never reach.
!(test (case False (((#= 1 1) wrong) ($z right))) right)
!(test (case False (((#= $x 1) wrong) ($z (is-var $x)))) True)
!(test (case () (((car-atom (a b)) wrong) ($z right))) right)
(= (prefer $x) (let $_ (cut) yes))
(= (prefer $x) no)
!(test (collapse (case no (((prefer a) wrong) ($z right)))) (right))

; Nothing inside a skipped body may alias the caller's variables.
!(test (case zoe (((parent $x) (if True (let $_ 1 $x) (let $_ 1 $y)))
                  ($key (== $x $y)))) False)

; Use let to run an unbounded relation backwards with a known result.
(= (plus-nat Z $b) $b)
(= (plus-nat (S $a) $b) (S (plus-nat $a $b)))
!(test (collapse (case (let (plus-nat $a $b) (S (S Z)) ($a $b))
                   (($p $p) (Empty none))))
       ((Z (S (S Z))) ((S Z) (S Z)) ((S (S Z)) Z)))
