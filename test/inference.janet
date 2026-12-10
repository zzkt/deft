# -*- mode: janet; -*-
# deft tests: bidirectional inference

(import ./helper :prefix "")
(import ../deft :prefix "")

(print "* bidirectional inference")

(enable-inference true)

# arithmetic inference
(deftn inf-add [x y] (+ x y))
(cassert "inf-add" (inf-add 3 4) 7)
(cassert-err "inf-add catches bad arg" (inf-add "bad" 5))

# multi-arithmetic inference
(deftn inf-ops [a b] (+ (* a 2) (- b 1)))
(cassert "inf-ops" (inf-ops 5 3) 12)

# string inference
(deftn inf-cat [x y] (string x y))
(cassert "inf-cat strs" (inf-cat "a" "b") "ab")

# mixed inference: some typed, some not
(deftn inf-mix [a :string b] (string a b))
(cassert "inf-mix" (inf-mix "hi " "there") "hi there")

# if branches agree — inferred return type is the branch type
(deftn inf-if-num [x] (if (number? x) x 0))
(cassert "inf-if-num" (inf-if-num 5) 5)
(cassert-err "inf-if-num catches string" (inf-if-num "bad"))

# if branches disagree — degrades to :dynamic return
(deftn inf-if-mixed [x] (if x 1 "hello"))
(cassert "inf-if-mixed num" (inf-if-mixed true) 1)
(cassert "inf-if-mixed str" (inf-if-mixed nil) "hello")

# if without else — nil branch
(deftn inf-if-no-else [x] (when (number? x) x))
(cassert "inf-if-no-else nil" (inf-if-no-else nil) nil)
(cassert "inf-if-no-else num" (inf-if-no-else 42) 42)

# let binding inference
(deftn inf-let [x] (let [y (+ x 1)] (string y "!")))
(cassert "inf-let" (inf-let 41) "42!")
(cassert-err "inf-let catches non-num" (inf-let "bad"))

# def inside body
(deftn inf-def-body [a b]
  (def sum (+ a b))
  (string "sum=" sum))
(cassert "inf-def-body" (inf-def-body 3 4) "sum=7")
(cassert-err "inf-def-body catches non-num" (inf-def-body "a" "b"))

# multiple body forms (implicit progn)
(deftn inf-multi-body [x]
  (def doubled (+ x x))
  (string doubled))
(cassert "inf-multi-body" (inf-multi-body 21) "42")
(cassert-err "inf-multi-body catches non-num" (inf-multi-body "bad"))

# function composition via known ops
(deftn inf-comp [a b] (string (string a " ") b))
(cassert "inf-comp" (inf-comp "hello" "world") "hello world")
(cassert "inf-comp non-str" (inf-comp 1 2) "1 2")

# explicit annotation overrides inference
(deftn inf-override [x :number y] (string x " " y))
(cassert "inf-override" (inf-override 42 "ok") "42 ok")
(cassert-err "inf-override catches bad annotated" (inf-override "bad" "x"))

# do block
(deftn inf-do [x]
  (do (def tmp (+ x 1))
      (string tmp)))
(cassert "inf-do" (inf-do 9) "10")

(enable-inference false)

# inference off — no type checking on unannotated params
(deftn no-inf [x y] (+ x y))
(cassert "inf-off works" (no-inf 3 4) 7)

# no inference but still catches if type is explicit
(deftn no-inf-explicit [x :number y] (+ x y))
(cassert-err "explicit still caught" (no-inf-explicit "bad" 5))

(enable-inference true)

(print "\n* gradual degrade")

# param used in both number and string context → :dynamic
(deftn inf-ambiguous [x]
  (if (number? x) (+ x 1) (string x "!")))
(cassert "inf-ambiguous num" (inf-ambiguous 5) 6)
(cassert "inf-ambiguous str" (inf-ambiguous "hi") "hi!")

(print "\n* compose inference")

# inferred fn types through binding
(deftn inf-fn-var [f x]
  (def result (f x))
  result)
(cassert "inf-fn-var str" (inf-fn-var string 42) "42")

(print "\n* polymorphic equality")

# equality compares any two values; a fresh variable compared with a
# dynamic (or other fresh) operand must not be forced to :number
(deftn inf-cmp-dyn [node w]
  (var total 0)
  (when (= w node) (++ total))
  total)
(cassert "inf-cmp-dyn mixed" (inf-cmp-dyn 5 "a") 0)
(cassert "inf-cmp-dyn match" (inf-cmp-dyn 5 5) 1)
(def inf-cmp-dyn-args (get (fn-type-of 'inf-cmp-dyn) 1))
(cassert "inf-cmp-dyn node stays dynamic"
  (get inf-cmp-dyn-args 0) :dynamic)

(cassert "inf-cmp-dyn not= scheme present"
  (= (in *op-type-schemes* "not=") '(:fn :any :any :boolean)) true)

# (each [n c] (pairs ...) ...) + (= n node) inside when must not
# narrow an unannotated node arg to :number (multigraph-degree pattern)
(deftn inf-each-cmp [g node]
  (var total 0)
  (each [n c] (pairs (in g node))
    (when (= n node) (++ total)))
  total)
(cassert "inf-each-cmp string node" (inf-each-cmp @{"a" @{}} "a") 0)
(cassert "inf-each-cmp number node" (inf-each-cmp @{5 @{}} 5) 0)
(def inf-each-cmp-args (get (fn-type-of 'inf-each-cmp) 1))
(cassert "inf-each-cmp node stays dynamic"
  (get inf-each-cmp-args 1) :dynamic)

(print "\n* if narrowing: bare var in 'else' branch not pinned to 'then' type")

# A value used narrowly in the then-branch and returned from the else-branch
# must not be pinned to the then-branch type, but left unconstrained.
(deftn narrow-f [x] (if (string? x) (length x) x))
(def narrow-f-args (get (fn-type-of 'narrow-f) 1))
(cassert "narrow-f arg not pinned to :number" (get narrow-f-args 0) :dynamic)
(cassert "narrow-f accepts string" (narrow-f "abc") 3)
(cassert "narrow-f accepts number" (narrow-f 42) 42)

# conversely, a bare var in the 'then' branch under narrowing is pinned
(deftn narrow-then [x] (if (number? x) x 0))
(cassert "narrow-then arg pinned to :number"
  (get (get (fn-type-of 'narrow-then) 1) 0) :number)
(cassert "narrow-then accepts number" (narrow-then 5) 5)
(cassert-err "narrow-then still catches string" (narrow-then "bad"))

(print "\n* else-branch refinement by exclusion")

# `def y x` leaks the branch environment so we can observe the refined type.
(defn- infer-in-env [form env] (infer-expression-full form env))

(def else-refined
  (infer-in-env '(do (if (string? x) 0 (def y x)) y) (table 'x :dynamic)))
(cassert "else refined by exclusion" (else-refined :type) '(:not :string))

(def nested-refined
  (infer-in-env '(do (if (number? x) 0 (if (string? x) 0 (def y x))) y)
                (table 'x :dynamic)))
(cassert "nested exclusions accumulate"
  (nested-refined :type) '(:and (:not :number) (:not :string)))

(def negated-then
  (infer-in-env '(do (if (not (string? x)) (def y x) 0) y) (table 'x :dynamic)))
(cassert "negated then refined by exclusion" (negated-then :type) '(:not :string))

(def negated-else
  (infer-in-env '(do (if (not (string? x)) 0 (def y x)) y) (table 'x :dynamic)))
(cassert "negated else uses positive type" (negated-else :type) :string)

(deftn narrow-not [x] (if (not (string? x)) x 0))
(cassert "negated condition keeps use-driven arg type"
  (get (get (fn-type-of 'narrow-not) 1) 0) :number)
(cassert "narrow-not accepts number" (narrow-not 42) 42)
(cassert-err "narrow-not rejects string" (narrow-not "hi"))

(print "\n* narrowing simplifies union/exclusion types")

(def simplified-else
  (infer-in-env '(do (if (not (string? x))
                       (if (not (boolean? x)) (def y x) 0)
                       0)
                     y)
                (table 'x '(:or :string :number :boolean))))
(cassert "nested union exclusions simplify to :number"
  (simplified-else :type) :number)

(def literal-simplified
  (infer-in-env '(do (if (isa? x '(:and (:or :string :number) (:not :string)))
                       (def y x)
                       0)
                     y)
                (table 'x :dynamic)))
(cassert "isa? literal compound simplifies" (literal-simplified :type) :number)

(print "\n* inferred return types")
(deftn inf-ret-add [x y] (+ x y))
(cassert "inferred return :number"
  (get (fn-type-of 'inf-ret-add) 2) :number)
(deftn inf-ret-str [a :string x] (string a x))
(cassert "inferred return :string"
  (get (fn-type-of 'inf-ret-str) 2) :string)
(deftn make-adder [x :number] (:fn [:number] :number)
  (fn [y] (+ x y)))
(cassert "declared fn return retained"
  (get (fn-type-of 'make-adder) 2) '(:fn [:number] :number))
(cassert "make-adder call" ((make-adder 1) 2) 3)

(def opt-fn-type (infer-expression '(fn [x &opt y] true)))
(cassert "opt fn args exclude &opt"
  (not (some |(= $ '&opt) (get opt-fn-type 1))) true)
(def kw-fn-type (infer-expression '(fn [x &keys {:a :number}] true)))
(cassert "kw fn args exclude &keys"
  (not (some |(= $ '&keys) (get kw-fn-type 1))) true)

# a negated then-branch must not discard numeric use constraints
(deftn neg-use [x] (if (not (string? x)) (+ x 1) 0))
(cassert "negated use keeps :number arg"
  (get (get (fn-type-of 'neg-use) 1) 0) :number)
(cassert "neg-use computes" (neg-use 1) 2)
(cassert-err "neg-use rejects non-number" (neg-use :kw))

# a negated then-branch must not produce a contradictory return contract
(deftn neg-return [x] :string (if (not (string? x)) x "s"))
(cassert "negated return keeps :string arg"
  (get (get (fn-type-of 'neg-return) 1) 0) :string)
(cassert "neg-return string" (neg-return "hi") "s")
(cassert-err "neg-return rejects non-string" (neg-return 42))

# a redundant test on a concrete type must not crash
(deftn redundant-string [x :string] :string (if (string? x) x "no"))
(cassert "redundant concrete test" (redundant-string "hi") "hi")

# an unbound (e.g. global) symbol still refines without leaking a nil type
(def unbound-else
  (infer-in-env '(do (if (string? nope) 0 (def y nope)) y) @{}))
(cassert "else refinement handles unbound symbols"
  (unbound-else :type) '(:not :string))

(print "\n* custom predicate narrowing is one-way by default")

(register-narrowing "pos-num-test?" :number)
(deftn pos-num-test? [x :dynamic] :boolean (and (number? x) (> x 0)))

(def custom-else
  (infer-in-env '(do (if (pos-num-test? x) 0 (def z x)) z) (table 'x :dynamic)))
(cassert "custom predicate else is not excluded"
  (custom-else :type) :dynamic)

(def custom-negated-then
  (infer-in-env '(do (if (not (pos-num-test? x)) (def z x) 0) z)
                (table 'x :dynamic)))
(cassert "negated custom predicate then is not excluded"
  (custom-negated-then :type) :dynamic)

(print "\n* exact custom predicates opt in to exclusion")

(register-narrowing "exact-str?" :string true)
(deftn exact-str? [x :dynamic] :boolean (string? x))
(def exact-else
  (infer-in-env '(do (if (exact-str? x) 0 (def z x)) z) (table 'x :dynamic)))
(cassert "exact custom predicate else excludes"
  (exact-else :type) '(:not :string))

(print "\n* literal type tests narrow (isa? / type=)")

(def isa-else
  (infer-in-env '(do (if (isa? x :string) 0 (def y x)) y) (table 'x :dynamic)))
(cassert "isa? else excludes the tested type" (isa-else :type) '(:not :string))

(def isa-then
  (infer-in-env '(do (if (isa? x '(:or :string :number)) (def y x) 0) y)
                (table 'x :dynamic)))
(cassert "isa? then narrows to a literal compound type"
  (isa-then :type) '(:or :string :number))

(def isa-neg-then
  (infer-in-env '(do (if (not (isa? x :string)) (def y x) 0) y)
                (table 'x :dynamic)))
(cassert "not isa? then excludes the tested type"
  (isa-neg-then :type) '(:not :string))

(def type-eq-then
  (infer-in-env '(do (if (type= x :number) (def y x) 0) y)
                (table 'x :dynamic)))
(cassert "type= then narrows" (type-eq-then :type) :number)

(def type-eq-else
  (infer-in-env '(do (if (type= x :number) 0 (def y x)) y)
                (table 'x :dynamic)))
(cassert "type= else is not excluded" (type-eq-else :type) :dynamic)

(deftn isa-runtime [x :dynamic] :dynamic
  (if (isa? x :string) (length x) x))
(cassert "isa? runtime string" (isa-runtime "hi") 2)
(cassert "isa? runtime number" (isa-runtime 42) 42)

(deftn type-eq-runtime [x :dynamic] :dynamic
  (if (type= x :number) (+ x 1) x))
(cassert "type= runtime number" (type-eq-runtime 1) 2)
(cassert "type= runtime string" (type-eq-runtime "hi") "hi")

# a variable type argument cannot be narrowed at macroexpansion time
(def dynamic-type-arg
  (infer-in-env '(do (if (isa? x T) (def y x) 0) y)
                (table 'x :dynamic (quote T) :keyword)))
(cassert "non-literal type argument does not narrow"
  (dynamic-type-arg :type) :dynamic)

# a guarded record's isa? test does not exclude in the else (guard vs shape)
(deftrecord :guarded-isa-rec (field a :number)
  (guard (fn [v] (> (get v :a) 0))))
(def guarded-else
  (infer-in-env '(do (if (isa? x :guarded-isa-rec) 0 (def y x)) y)
                (table 'x :dynamic)))
(cassert "isa? guarded record else is not excluded"
  (guarded-else :type) :dynamic)

(print "\n* non-type literal arguments do not narrow")

(def quoted-number
  (infer-in-env '(do (if (isa? x '42) (def y x) 0) y) (table 'x :dynamic)))
(cassert "quoted number is not a type" (quoted-number :type) :dynamic)

(def quoted-symbol
  (infer-in-env '(do (if (isa? x 'T) (def y x) 0) y) (table 'x :dynamic)))
(cassert "quoted symbol is not a type" (quoted-symbol :type) :dynamic)

(def invalid-compound
  (infer-in-env '(do (if (isa? x '(foo :string)) (def y x) 0) y)
                (table 'x :dynamic)))
(cassert "invalid compound head is not a type" (invalid-compound :type) :dynamic)

(def compound-with-non-type
  (infer-in-env '(do (if (isa? x '(:or 42)) (def y x) 0) y)
                (table 'x :dynamic)))
(cassert "compound with a non-type element does not narrow"
  (compound-with-non-type :type) :dynamic)

(def dynamic-else
  (infer-in-env '(do (if (isa? x :dynamic) 0 (def y x)) y) (table 'x :dynamic)))
(cassert "dynamic is not used as a narrowing target"
  (dynamic-else :type) :dynamic)

(def type-eq-quoted-number
  (infer-in-env '(do (if (type= x '42) (def y x) 0) y) (table 'x :dynamic)))
(cassert "type= quoted number is not a type"
  (type-eq-quoted-number :type) :dynamic)

(deftn invalid-literal-arg [x :dynamic] :dynamic
  (if (isa? x '42) 0 x))
(cassert "invalid literal does not pin the argument"
  (get (get (fn-type-of 'invalid-literal-arg) 1) 0) :dynamic)

(cassert "invalid type-arg index is rejected"
  (not= nil (try (do (register-narrowing-type-arg "bad-type-arg" 1) nil)
                 ([e] e)))
  true)

(print "\n* multi-way control flow")

# cond joins branch types
(def cond-type
  (infer-in-env '(cond (string? x) 1 (number? x) 2 3)
                (table 'x :dynamic)))
(cassert "cond joins branch types" (cond-type :type) :number)

(def cond-dyn
  (infer-in-env '(cond (string? x) x 0)
                (table 'x :dynamic)))
(cassert "cond mismatched branches join to :dynamic" (cond-dyn :type) :dynamic)

(def cond-else-type
  (infer-in-env '(cond (string? x) (length x) :else 0)
                (table 'x :dynamic)))
(cassert "cond :else catch-all joins to :number" (cond-else-type :type) :number)

(deftn cond-number [x :dynamic] :number
  (cond
    (string? x) (length x)
    (number? x) (+ x 1)
    0))
(cassert "cond string branch" (cond-number "hi") 2)
(cassert "cond number branch" (cond-number 5) 6)

# loop forms return nil
(cassert "for returns nil" (infer-expression '(for i 0 3 i)) :nil)
(cassert "each returns nil" (infer-expression '(each x (:array :number) x)) :nil)
(cassert "while returns nil" (infer-expression '(while false 1)) :nil)

# each over a typed collection runs the whole body
(deftn each-number [xs (:array :number)] :number
  (var total 0)
  (each x xs (set total (+ total x)))
  total)
(cassert "each element body runs" (each-number @[1 2 3]) 6)

# case joins branch types
(def case-type
  (infer-in-env '(case x :a 1 :b 2 0) (table 'x :dynamic)))
(cassert "case joins branch types" (case-type :type) :number)

(deftn case-kind [x :dynamic] :number
  (case x
    :a 1
    "s" 2
    3))
(cassert "case runs" (case-kind :a) 1)

# match binds pattern symbols and joins branch types
(def match-type
  (infer-in-env '(match x {:a a} a _ 0) (table 'x :dynamic)))
(cassert "match joins branches" (match-type :type) :dynamic)

(def match-num
  (infer-in-env '(match x {:a a} 1 _ 2) (table 'x :dynamic)))
(cassert "match irrefutable default joins to number" (match-num :type) :number)

(deftn match-basic [x :dynamic] :number
  (match x
    {:a a} (if (number? a) a 0)
    _ 0))
(cassert "match pattern binding runs" (match-basic {:a 5}) 5)

# narrowing inside loop bodies still applies
(deftn each-narrow [xs (:array :dynamic)] :number
  (var total 0)
  (each x xs
    (when (string? x) (set total (+ total (length x)))))
  total)
(cassert "narrowing inside each" (each-narrow @["ab" "c"]) 3)

# typecase narrows the matched value by literal type
(deftn typecase-run [x :dynamic] :dynamic
  (typecase x
    :number (+ x 1)
    (fn [v] 0)))
(cassert "typecase number branch" (typecase-run 5) 6)
(cassert "typecase finaliser" (typecase-run "s") 0)

(print-results)
