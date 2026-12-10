:- ensure_loaded('../src/metta.pl').

:- begin_tests(print_metta).

% A string argument is printed as text: no quotes, control characters
% interpreted (as in Python's print of a str).
test(println_string_is_text, Text == "Hello\nWorld!\n") :-
        with_output_to(string(Text), 'println!'("Hello\nWorld!", true)).

% Any other term is printed in MeTTa syntax, so strings nested in a
% compound keep their quoted, escaped form (as in Python's print of a
% list, or the top-level display of a result).
test(println_term_is_metta_syntax, Text == "(pair \"a\\nb\" 1)\n") :-
        with_output_to(string(Text), 'println!'([pair, "a\nb", 1], true)).

% The escaped, quoted form is what a string result looks like.
test(string_result_display, Text == "\"Hello\\nWorld!\"") :-
        once(swrite("Hello\nWorld!", Text)).

:- end_tests(print_metta).
