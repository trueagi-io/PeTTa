; Equal text reloads the same source, whether supplied as a string or an atom.
(= (injectPrologCode $code)
   (let $option (Predicate (quote (stream $S)))
     (progn (translatePredicate (text_to_string $code $text))
            (translatePredicate (variant_sha1 $text $id))
            (translatePredicate (atom_concat petta_inject_ $id $source))
            (translatePredicate
              (setup_call_cleanup
                (Predicate (quote (open_string $text $S)))
                (Predicate (quote (load_files $source ($option))))
                (Predicate (quote (close $S)))))
            True)))

; The result slot adds one to the number of inputs, so use the full call length.
(: tabled (-> Atom %Undefined%))
(= (tabled $call)
   (let* (($name (car-atom $call))
          ($arity (length $call)))
      (progn (translatePredicate (table (Predicate (quote (/ $name $arity)))))
             True)))
