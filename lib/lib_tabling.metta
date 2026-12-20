; Give each fragment its own source so loading it preserves earlier declarations.
(= (injectPrologCode $code)
   (let $option (Predicate (quote (stream $S)))
     (progn (translatePredicate (gensym petta_inject_ $source))
            (translatePredicate
              (setup_call_cleanup
                (Predicate (quote (open_string $code $S)))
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
