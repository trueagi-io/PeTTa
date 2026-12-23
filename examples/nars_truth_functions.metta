!(import! &self (library lib_nars))

;Every truth function returns an (stv Frequency Confidence) truth value.
;The expected values follow the NAL truth functions for the premises
;T1 = (stv 0.8 0.9) and T2 = (stv 0.6 0.7).
;stv-close has no result when its argument is not an stv, so each test
;collapses it: a malformed truth value gives () instead of (True).

(= (close $a $b) (< (abs-math (- $a $b)) 0.000001))

(= (stv-close (stv $f $c) $ef $ec)
   (and (close $f $ef) (close $c $ec)))

!(test (collapse (stv-close (Truth_Deduction (stv 0.8 0.9) (stv 0.6 0.7)) 0.48 0.3024)) (True))
!(test (collapse (stv-close (Truth_Abduction (stv 0.8 0.9) (stv 0.6 0.7)) 0.6 0.335106383)) (True))
!(test (collapse (stv-close (Truth_Induction (stv 0.8 0.9) (stv 0.6 0.7)) 0.8 0.274310595)) (True))
!(test (collapse (stv-close (Truth_Exemplification (stv 0.8 0.9) (stv 0.6 0.7)) 1.0 0.232186732)) (True))
!(test (collapse (stv-close (Truth_StructuralDeduction (stv 0.8 0.9)) 0.8 0.648)) (True))
!(test (collapse (stv-close (Truth_Negation (stv 0.8 0.9)) 0.2 0.9)) (True))
!(test (collapse (stv-close (Truth_StructuralDeductionNegated (stv 0.8 0.9)) 0.2 0.648)) (True))
!(test (collapse (stv-close (Truth_Intersection (stv 0.8 0.9) (stv 0.6 0.7)) 0.48 0.63)) (True))
!(test (collapse (stv-close (Truth_StructuralIntersection (stv 0.8 0.9)) 0.8 0.81)) (True))
!(test (collapse (stv-close (Truth_Comparison (stv 0.8 0.9) (stv 0.6 0.7)) 0.52173913 0.366928336)) (True))
!(test (collapse (stv-close (Truth_Analogy (stv 0.8 0.9) (stv 0.6 0.7)) 0.48 0.378)) (True))
!(test (collapse (stv-close (Truth_Resemblance (stv 0.8 0.9) (stv 0.6 0.7)) 0.48 0.5796)) (True))
!(test (collapse (stv-close (Truth_Union (stv 0.8 0.9) (stv 0.6 0.7)) 0.92 0.63)) (True))
!(test (collapse (stv-close (Truth_Difference (stv 0.8 0.9) (stv 0.6 0.7)) 0.32 0.63)) (True))
!(test (collapse (stv-close (Truth_DecomposePNN (stv 0.8 0.9) (stv 0.6 0.7)) 0.68 0.2016)) (True))
!(test (collapse (stv-close (Truth_DecomposeNPP (stv 0.8 0.9) (stv 0.6 0.7)) 0.12 0.0756)) (True))
!(test (collapse (stv-close (Truth_DecomposePNP (stv 0.8 0.9) (stv 0.6 0.7)) 0.32 0.2016)) (True))
!(test (collapse (stv-close (Truth_DecomposePPP (stv 0.8 0.9) (stv 0.6 0.7)) 0.48 0.3024)) (True))
!(test (collapse (stv-close (Truth_DecomposeNNN (stv 0.8 0.9) (stv 0.6 0.7)) 0.92 0.0504)) (True))
!(test (collapse (stv-close (Truth_Eternalize (stv 0.8 0.9)) 0.8 0.473684211)) (True))
!(test (collapse (stv-close (Truth_Revision (stv 0.8 0.9) (stv 0.6 0.7)) 0.758823529 0.918918919)) (True))
!(test (collapse (close (Truth_Expectation (stv 0.8 0.9)) 0.77)) (True))

;A conclusion derived with DecomposeNNN can be used by a further inference
;and answers a query.
!(test (collapse (let ($A $TV) (|- (S (stv 0.2 0.9)) ((∧ (¬ S) A) (stv 0.3 0.9)))
                      (stv-close $TV 0.44 0.4536)))
       (True))
!(test (collapse (let ($B $TV) (let ($A $TV1) (|- (S (stv 0.2 0.9)) ((∧ (¬ S) A) (stv 0.3 0.9)))
                                    (|- ($A $TV1) ((==> A B) (stv 1.0 0.9))))
                      ($B (stv-close $TV 0.44 0.1796256))))
       ((B True)))
!(test (collapse (let ($TV $Stamp) (NARS.Query ((Sentence (S (stv 0.2 0.9)) (1))
                                                (Sentence ((∧ (¬ S) A) (stv 0.3 0.9)) (2)))
                                               A 20)
                      ((stv-close $TV 0.44 0.4536) $Stamp)))
       ((True (1 2))))
