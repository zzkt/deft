# -*- mode: janet; -*-
# deft tests: functions

(import ./helper :prefix "")
(import ../deft :prefix "")

(print "* deftfn")

(deftfn add [a :number b :number] :number
   (+ a b))

(cassert "add 2 3" (add 2 3) 5)
(cassert "add -1 1" (add -1 1) 0)

(deftfn identity [x :dynamic] :dynamic x)
(cassert "identity 42" (identity 42) 42)
(cassert "identity :kw" (identity :kw) :kw)

(deftfn greet [g :string n :string] :string
   (string g ", " n "!"))
(cassert "greet" (greet "Hi" "there") "Hi, there!")

(print "\n* deftfn-")

(deftfn- helper [s :string] :string
   (string s "!"))

(cassert "private function" (helper "hi") "hi!")

(print "\n* blame tracking")

(deftfn parse-int [s :string] :number
   (scan-number s))

(cassert-err "return type error blamed on function" (parse-int "not-a-number"))

(print "\n* deftn")

(deftn flex [a :number b c :string] :string
   (string (+ a b) " " c))

(cassert "flex typed+untyped" (flex 1 2 "hi") "3 hi")

(deftn plain [x y]
  (string x y))

(cassert "plain no annotations" (plain "a" "b") "ab")

(deftn incr [i] :number
   (+ i 1))

(cassert "explicit ret-type" (incr 5) 6)

(deftn str-pair [a b]
  (string a b))

(cassert "implicit dynamic ret-type" (str-pair "x" "y") "xy")

(cassert-err "flex typed arg catches error" (flex "bad" 2 "hi"))

(print "\n* consistent?")

(cassert "dynamic ~ number" (consistent? :dynamic :number) true)
(cassert "number ~ dynamic" (consistent? :number :dynamic) true)
(cassert "number ~ number"  (consistent? :number :number) true)
(cassert "number !~ string" (consistent? :number :string) false)

(print "\n* toggle checking")

(enable-checking false)
(deftfn bogus [x :number] :number x)
(cassert "disabled: no error" (bogus "should-work-when-checking-off") "should-work-when-checking-off")

(enable-checking true)
(deftfn strict [x :number] :number x)
(cassert-err "re-enabled: error caught" (strict "boom"))

(print "\n* inline compound types")

(deftype :positive (fn [v] (and (number? v) (> v 0))))
(deftype :negative (fn [v] (and (number? v) (< v 0))))

# :or in param
(deftfn or-param [x (:or :positive :negative)] :number x)
(cassert ":or param positive" (or-param 5) 5)
(cassert ":or param negative" (or-param -3) -3)
(cassert-err ":or param rejects zero" (or-param 0))

# :and in param
(deftfn and-param [x (:and :number :positive)] :number x)
(cassert ":and param positive" (and-param 5) 5)
(cassert-err ":and param rejects negative" (and-param -1))
(cassert-err ":and param rejects string" (and-param "hi"))

# :not in param
(deftfn not-param [x (:not :string)] :dynamic x)
(cassert ":not param number" (not-param 42) 42)
(cassert ":not param keyword" (not-param :foo) :foo)
(cassert-err ":not param rejects string" (not-param "hi"))

# compound return type with deftfn
(deftfn pos-or-neg [x :number] (:or :positive :negative) x)
(cassert ":or return positive" (pos-or-neg 5) 5)
(cassert ":or return negative" (pos-or-neg -3) -3)
(cassert-err ":or return rejects zero" (pos-or-neg 0))

# inline compound with deftn
(deftn flex-or [a :number b (:or :string :keyword)] :string
   (string a " " b))
(cassert "deftn :or param" (flex-or 1 :hi) "1 hi")
(cassert-err "deftn :or param rejects number" (flex-or 1 42))

# inline compound with define
(define d-or [x (:or :string :keyword)] :boolean true)
(cassert "define :or param string" (d-or "hi") true)
(cassert "define :or param keyword" (d-or :ok) true)
(cassert-err "define :or param rejects number" (d-or 99))

(print "\n* keyword-headed compound deftype")

(deftype :k-not-string (:not :string))
(cassert "deftype :not number" (isa? 42 :k-not-string) true)
(cassert "deftype :not rejects string" (isa? "hi" :k-not-string) false)

(deftype :k-string-or-number (:or :string :number))
(cassert "deftype :or string" (isa? "hi" :k-string-or-number) true)
(cassert "deftype :or number" (isa? 42 :k-string-or-number) true)
(cassert "deftype :or rejects keyword" (isa? :kw :k-string-or-number) false)

(deftype :k-number-not-string (:and :number (:not :string)))
(cassert "deftype :and number" (isa? 42 :k-number-not-string) true)
(cassert "deftype :and rejects string" (isa? "hi" :k-number-not-string) false)

# symbol-headed spelling
(deftype :k-not-string-sym (not :string))
(cassert "deftype bare not number" (isa? 42 :k-not-string-sym) true)
(cassert "deftype bare not rejects string" (isa? "hi" :k-not-string-sym) false)

(define not-string-define [x (:not :string)] x)
(cassert "define :not param number" (not-string-define 42) 42)
(cassert-err "define :not param rejects string" (not-string-define "hi"))


(print "\n* predicate validation")

(deftype :good-pred (fn [x] (string? x)))
(cassert "good predicate registered" (isa? "s" :good-pred) true)

(cassert-err "deftype rejects non-boolean return"
             (eval '(deftype :bad-return (fn [x] 42))))
(cassert-err "deftype rejects two-arg predicate"
             (eval '(deftype :bad-arity (fn [x y] true))))
(cassert-err "deftype rejects zero-arg predicate"
             (eval '(deftype :bad-empty (fn [] true))))
(cassert-err "deftype rejects non-function predicate"
             (eval '(deftype :bad-value 42)))

(deftn non-bool-pred [x :dynamic] :number 1)
(cassert-err "deftype rejects non-boolean symbol"
             (eval '(deftype :bad-sym non-bool-pred)))

(deftn bool-pred [x :dynamic] :boolean (string? x))
(eval '(deftype :good-sym bool-pred))
(cassert "good symbol predicate" (isa? "s" :good-sym) true)

(deftfn typed-bool-p [x :dynamic] :boolean (string? x))
(cassert "deftfn scheme registered"
         (not= nil (fn-type-of 'typed-bool-p)) true)

(deftfn typed-num-p [x :dynamic] :number 1)
(cassert-err "deftype rejects non-boolean deftfn symbol"
             (eval '(deftype :bad-deftfn-sym typed-num-p)))

(cassert "parse fn two-element ret"
         (get (parse-fn-type '(:fn [:number] :number)) :ret) :number)
(cassert "parse fn arrow ret"
         (get (parse-fn-type '(:fn [:number -> :number])) :ret) :number)
(cassert-err "unify compound arity"
             (unify '(:or :string) '(:or :string :number)))
(cassert "occurs in fn args"
         (occurs? '?tv1 '(:fn [?tv1] :number)) true)
(cassert "no occurs in fn args"
         (not (occurs? '?tv1 '(:fn [:number] :number))) true)
(cassert "pp-str function"
         (string? (pp-str (fn [x] x))) true)

(deftype :dynamic-pred (fn [x] (and (number? x) (> x 0))))
(cassert "dynamic predicate accepted" (isa? 2 :dynamic-pred) true)
(cassert "dynamic predicate rejects" (isa? "x" :dynamic-pred) false)

(deftype :opt-pred (fn [&opt x] true))
(cassert "optional-arg predicate accepted" (isa? 1 :opt-pred) true)

(deftype :rest-pred (fn [x & rest] true))
(cassert "rest predicate accepted" (isa? 1 :rest-pred) true)

(deftype :good-named (fn p [x] (string? x)))
(cassert "named predicate registered" (isa? "s" :good-named) true)
(cassert-err "deftype rejects named non-boolean return"
             (eval '(deftype :bad-named (fn p [x] 42))))

(cassert-err "register-type rejects non-function"
             (register-type :bad-registered 42))


(print "\n* type simplification")

(cassert "simplify union exclusion"
         (simplify-compound-type
          '(:and (:or :string :number :boolean) (:not :string) (:not :boolean)))
         :number)

(cassert "simplify single exclusion"
         (simplify-compound-type
          '(:and (:or :string :number) (:not :string)))
         :number)

(cassert "simplify concrete union member"
         (simplify-compound-type
          '(:and :number (:or :string :number)))
         :number)

(cassert "simplify empty intersection"
         (simplify-compound-type
          '(:and (:or :string :number) (:not :string) (:not :number)))
         '(:or))

(cassert "simplify double negation"
         (simplify-compound-type '(:not (:not :string))) :string)

(cassert "simplify and top"
         (simplify-compound-type '(:and :dynamic :number)) :number)

(cassert "simplify or top"
         (simplify-compound-type '(:or :dynamic :number)) :dynamic)

(cassert "simplify nested container"
         (simplify-compound-type
          '(:array (:and (:or :string :number) (:not :string))))
         '(:array :number))

(cassert "simplify leaves unrelated exclusions"
         (simplify-compound-type '(:and (:not :number) (:not :string)))
         '(:and (:not :number) (:not :string)))

(print-results)
