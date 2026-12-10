# -*- mode: janet; -*-
# deft tests: checking

(import ./helper :prefix "")
(import ../deft :prefix "")

(print "* deftcheck")

# correct code — no errors
(deftcheck
  (deftfn ok [x :number] :number x)
  (deftfn ok2 [s :string] :string (string s "!")))

(cassert "deftcheck clean" true true)

# return type mismatch caught?
(def dc-err1 (check-form '(deftfn bad [x :number] :string x)))
(cassert "deftcheck ret mismatch" (> (length dc-err1) 0) true)

# arg type misuse caught?
(def dc-err2 (check-form '(deftfn bad [x :number] :number (string x))))
(cassert "deftcheck arg misuse" (> (length dc-err2) 0) true)

# fn contract arg usage
(def dc-err3 (check-form '(deftfn bad [f (:fn [:number -> :number])] :number (f "wrong"))))
(cassert "deftcheck fn contract" (> (length dc-err3) 0) true)

# type narrowing in if branches caught?
(def dc-err4 (check-form '(deftfn bad [x :number] :number (if (string? x) 1 0))))
(cassert "deftcheck narrows conflict" (> (length dc-err4) 0) true)

# type narrowing in if branches
(def dc-err5 (check-form '(deftfn ok [x :number] :number (if (number? x) x 0))))
(cassert "deftcheck narrows clean" (= (length dc-err5) 0) true)

# negated narrowing conflict caught?
(def dc-err6 (check-form '(deftfn bad [x :number] :number (if (not (number? x)) 1 0))))
(cassert "deftcheck negated narrows conflict" (> (length dc-err6) 0) true)

# literal isa? conflicts, positive and exact negated
(def dc-err7 (check-form '(deftfn bad [x :number] :number (if (isa? x :string) 1 0))))
(cassert "deftcheck isa? conflict" (> (length dc-err7) 0) true)

(def dc-err8 (check-form '(deftfn bad [x :number] :number (if (not (isa? x :number)) 1 0))))
(cassert "deftcheck negated isa? conflict" (> (length dc-err8) 0) true)

# type= is strict equality
(def dc-ok2 (check-form '(deftfn ok [x :number] :number (if (not (type= x :number)) 1 0))))
(cassert "deftcheck type= negation is not a conflict" (= (length dc-ok2) 0) true)

# compound return, docstring and &opt forms are parsed and checked
(def dc-err9 (check-form '(deftfn bad [x :number] (:not :number) 1)))
(cassert "deftcheck compound return" (> (length dc-err9) 0) true)

(def dc-err10 (check-form '(deftfn bad "doc" [x :number] :number (string x))))
(cassert "deftcheck docstring" (> (length dc-err10) 0) true)

(def dc-err11 (check-form '(deftfn bad [x :number &opt y :number] :number (string x))))
(cassert "deftcheck &opt" (> (length dc-err11) 0) true)

(print-results)
