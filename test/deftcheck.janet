# -*- mode: janet; -*-
# deft tests: checking

(import ./helper :prefix "")
(import ../deft :prefix "")

(printf "* deftcheck")

# correct code —> no errors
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

# strict argument checking, narrowed values can't be misused silently
(def dc-err12
  (check-form '(deftn bad-positive [x :dynamic] :number
                  (if (string? x) (+ x 1) x))))
(cassert "deftcheck narrowed arg misuse" (> (length dc-err12) 0) true)

(def dc-err13
  (check-form '(deftn bad-arg [x :string] :number (+ x 1))))
(cassert "deftcheck concrete arg mismatch" (> (length dc-err13) 0) true)

# values that are still :dynamic must keep degrading
(def dc-ok3
  (check-form '(deftn ok-dynamic [x :dynamic] :number (+ x 1))))
(cassert "deftcheck dynamic arg degrades" (= (length dc-ok3) 0) true)

# a successful narrowing stays accepted
(def dc-ok4
  (check-form '(deftn ok-positive [x :dynamic] :dynamic
                  (if (string? x) (length x) x))))
(cassert "deftcheck narrowed dynamic return" (= (length dc-ok4) 0) true)

# the else branch is not a number
(def dc-err14
  (check-form '(deftn bad-ret [x :dynamic] :number
                  (if (string? x) 1 x))))
(cassert "deftcheck else return invalid" (> (length dc-err14) 0) true)

(def dc-err15
  (check-form '(deftfn bad-do [] :number
                  (do (def y :string "s") y))))
(cassert "deftcheck do return invalid" (> (length dc-err15) 0) true)

(def dc-err16
  (check-form '(deftfn bad-when [x :number] :number
                  (when (number? x) x))))
(cassert "deftcheck when return can be nil" (> (length dc-err16) 0) true)

(def dc-err17
  (check-form '(deftfn bad-no-else [c :boolean] :number
                  (if c 1))))
(cassert "deftcheck missing else returns nil" (> (length dc-err17) 0) true)

# the final body form is the return value
(def dc-ok5
  (check-form '(deftfn ok-body [] :number
                  (def y :string "s")
                1)))
(cassert "deftcheck non-final body form" (= (length dc-ok5) 0) true)

# arrow-form function contracts are normalised before checking
(def dc-ok6
  (check-form '(deftfn ok-contract [f (:fn [:number -> :number])] :number
                  (f 1))))
(cassert "deftcheck arrow fn contract ok" (= (length dc-ok6) 0) true)

# cond branch refinement and return checking
(def dc-cond-ok
  (check-form '(deftn ok-cond [x :dynamic] :number
                  (cond (string? x) (length x)
                        (number? x) (+ x 1)
                        0))))
(cassert "deftcheck cond clean" (= (length dc-cond-ok) 0) true)

(def dc-cond-bad
  (check-form '(deftn bad-cond [x :dynamic] :number
                  (cond (string? x) (length x)
                        (number? x) "no"
                        0))))
(cassert "deftcheck cond branch return" (> (length dc-cond-bad) 0) true)

(def dc-cond-no-else
  (check-form '(deftn bad-cond-else [x :dynamic] :number
                  (cond (string? x) (length x)))))
(cassert "deftcheck cond missing else" (> (length dc-cond-no-else) 0) true)

(def dc-cond-exclusion
  (check-form '(deftn bad-cond-exclusion [x :dynamic] :number
                  (cond (string? x) 1 (+ x 1)))))
(cassert "deftcheck cond carries exclusions" (> (length dc-cond-exclusion) 0) true)

# literal-truthy catch-alls are irrefutable, so no nil fallthrough is added
(def dc-cond-else
  (check-form '(deftn ok-cond-else [x :dynamic] :number
                  (cond (string? x) (length x) :else 0))))
(cassert "deftcheck cond :else catch-all" (= (length dc-cond-else) 0) true)

(def dc-cond-true
  (check-form '(deftn ok-cond-true [x :dynamic] :number
                  (cond (string? x) (length x) true 0))))
(cassert "deftcheck cond true catch-all" (= (length dc-cond-true) 0) true)

# loop forms return nil, and each binds collection element types
(def dc-for-nil (check-form '(deftfn ok-for [] :nil (for i 0 3 i))))
(cassert "deftcheck for returns nil" (= (length dc-for-nil) 0) true)

(def dc-for-bad (check-form '(deftfn bad-for [] :number (for i 0 3 i))))
(cassert "deftcheck for rejects number return" (> (length dc-for-bad) 0) true)

(def dc-each-elem
  (check-form '(deftn bad-each [xs (:array :string)] :nil
                  (each x xs (+ x 1)))))
(cassert "deftcheck each element type" (> (length dc-each-elem) 0) true)

(def dc-each-pair
  (check-form '(deftn bad-each-pair [t (:table :string :number)] :nil
                  (each [k v] (pairs t) (+ k 1)))))
(cassert "deftcheck each pair element types" (> (length dc-each-pair) 0) true)

# case branch return and literal base-type narrowing
(def dc-case-bad
  (check-form '(deftn bad-case [x :dynamic] :number
                  (case x :a "no" :b 2 0))))
(cassert "deftcheck case branch return" (> (length dc-case-bad) 0) true)

(def dc-case-narrow
  (check-form '(deftn bad-case-narrow [x :dynamic] :nil
                  (case x "s" (+ x 1) nil))))
(cassert "deftcheck case literal narrowing" (> (length dc-case-narrow) 0) true)

(def dc-case-no-default
  (check-form '(deftn bad-case-default [x :dynamic] :number
                  (case x :a 1 :b 2))))
(cassert "deftcheck case missing default" (> (length dc-case-no-default) 0) true)

# match scopes pattern bindings and checks branch returns
(def dc-match-bad
  (check-form '(deftn bad-match [x :dynamic] :number
                  (match x {:a a} "no" _ 0))))
(cassert "deftcheck match branch return" (> (length dc-match-bad) 0) true)

(def dc-match-no-default
  (check-form '(deftn bad-match-default [x :dynamic] :number
                  (match x {:a a} 1))))
(cassert "deftcheck match fallthrough is nil" (> (length dc-match-no-default) 0) true)

(def dc-match-pair
  (check-form '(deftn bad-match-pair [x (:tuple :string :number)] :nil
                  (match x [a b] (+ a 1) _ nil))))
(cassert "deftcheck match tuple component types" (> (length dc-match-pair) 0) true)

(def dc-match-table
  (check-form '(deftn bad-match-table [x (:table :string :string)] :nil
                  (match x {:a v} (+ v 1) _ nil))))
(cassert "deftcheck match table value types" (> (length dc-match-table) 0) true)

# parenthesized match patterns are refutable tests, not bindings
(def dc-match-paren
  (check-form '(deftn bad-match-paren [x :dynamic] :number
                  (match x (z) 1))))
(cassert "deftcheck parenthesized match pattern is refutable"
         (> (length dc-match-paren) 0) true)

(def dc-match-paren-wild
  (check-form '(deftn ok-match-paren [x :dynamic] :number
                  (match x (z) 1 _ 0))))
(cassert "deftcheck wildcard covers parenthesized pattern"
         (= (length dc-match-paren-wild) 0) true)

(def dc-match-guard-binding
  (check-form '(deftn bad-match-guard [x :string] :number
                  (match x (a string?) a _ 0))))
(cassert "deftcheck match guard binds first pattern"
         (> (length dc-match-guard-binding) 0) true)

# homogeneous tuple element types apply to every component
(def dc-match-hom-tuple
  (check-form '(deftn bad-match-hom [x (:tuple :string)] :number
                  (match x [a b] (+ b 1) _ 0))))
(cassert "deftcheck homogeneous tuple match component"
         (> (length dc-match-hom-tuple) 0) true)

(def dc-each-hom-tuple
  (check-form '(deftn bad-each-hom [xs (:array (:tuple :string))] :nil
                  (each [a b] xs (+ b 1)))))
(cassert "deftcheck homogeneous tuple each component"
         (> (length dc-each-hom-tuple) 0) true)

# narrowing still applies inside loop bodies
(def dc-each-narrow
  (check-form '(deftn ok-each-narrow [xs (:array :dynamic)] :number
                  (var total 0)
                (each x xs
                  (when (string? x)
                    (set total (+ total (length x)))))
                total)))
(cassert "deftcheck narrowing inside each" (= (length dc-each-narrow) 0) true)

(def dc-each-narrow-bad
  (check-form '(deftn bad-each-narrow [xs (:array :dynamic)] :nil
                  (each x xs
                    (when (string? x) (+ x 1))))))
(cassert "deftcheck narrowing inside each rejects misuse"
         (> (length dc-each-narrow-bad) 0) true)

# typecase branch returns and literal narrowing
(def dc-typecase-bad
  (check-form '(deftn bad-typecase [x :dynamic] :number
                  (typecase x
                            :string "no"
                            :number (+ x 1)
                            (fn [v] 0)))))
(cassert "deftcheck typecase branch return" (> (length dc-typecase-bad) 0) true)

(def dc-typecase-narrow
  (check-form '(deftn bad-typecase-narrow [x :dynamic] :nil
                  (typecase x
                            :string (+ x 1)
                            :number nil
                            (fn [v] nil)))))
(cassert "deftcheck typecase literal narrowing" (> (length dc-typecase-narrow) 0) true)

(def dc-typecase-fallback
  (check-form '(deftn bad-typecase-fallback [x :dynamic] :number
                  (typecase x :number 1))))
(cassert "deftcheck typecase fallback is nil"
         (> (length dc-typecase-fallback) 0) true)

(print-results)
