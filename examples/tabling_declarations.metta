; Treat a Prolog goal as data even if a MeTTa function shares its name.
(= (load_files $x $y) skipped)
!(import! &self (library lib_tabling))

; A second declaration leaves the first table active, including cached answers.
!(bind! &visits (new-space))
!(tabled (first-entry $x))
(= (first-entry $x) (let $_ (add-atom &visits (seen $x)) (superpose ($x $x))))
!(test (collapse (first-entry 1)) (1))
!(tabled (second-entry $x))
(= (second-entry $x) (superpose ($x $x)))
!(test (collapse (first-entry 1)) (1))
!(test (collapse (second-entry 2)) (2))
!(test (collapse (match &visits (seen $x) $x)) (1))

; An apostrophe is part of the name.
!(tabled (user's-entry $x))
(= (user's-entry $x) (superpose ($x $x)))
!(test (collapse (user's-entry 3)) (3))

; Separate Prolog fragments keep their declarations too.
!(injectPrologCode ":- table entry_a/2.")
!(injectPrologCode ":- table entry_b/2.")
(= (entry_a $x) (superpose ($x $x)))
(= (entry_b $x) (superpose ($x $x)))
!(test (collapse (entry_a 4)) (4))
!(test (collapse (entry_b 5)) (5))

; Reload just one fragment of a relation that spans several sources.
!(injectPrologCode ":- multifile entry/1. entry(a).")
!(injectPrologCode ":- multifile entry/1. entry(b).")
!(progn (translatePredicate (atom_string $same ":- multifile entry/1. entry(a)."))
        (injectPrologCode $same))
!(test (msort (collapse (progn (translatePredicate (entry $x)) $x))) (a b))
