# -*- mode: janet; -*-
# deft/dispatch: checking and inference settings

(var *checking-enabled* true)
(var *inference-enabled* true)

(var *inference-trace-enabled*
  "When true, inference steps are printed to stderr for debugging." false)

(defn enable-checking
  "Enable or disable runtime type checking."
  [enabled]
  (set *checking-enabled* enabled))

(defn enable-inference
  "Enable or disable local type inference for unannotated names."
  [enabled]
  (set *inference-enabled* enabled))

(defn enable-inference-trace
  "Enable or disable inference tracing to stderr."
  [enabled]
  (set *inference-trace-enabled* enabled))

(var *inferred-fn-types*
  ```Table of function-name to inferred :fn type scheme.
Populated at macroexpansion time by deftn/define and can be read at
runtime using fn-type-of.```
     @{})


(def *predicate-narrowing*
  "Predicate -> narrowed-type map used for branch narrowing."
  (table
     "string?"  :string
     "number?"  :number
     "boolean?" :boolean
     "keyword?" :keyword
     "nil?"     :nil
     "symbol?"  :symbol
     "tuple?"   :tuple
     "array?"   :array
     "table?"   :table
     "struct?"  :struct
     "buffer?"  :buffer
     "fiber?"   :fiber))


(def *predicate-exact*
  ```Predicate -> true (and false implies value is not the narrowed type).
 Only exact predicates refine an else-branch or the false side of a negation.
 Derived from the built-in narrowing table.```
  (let [exact @{}]
    (each k (keys *predicate-narrowing*) (put exact k true))
    exact))

(defn register-narrowing
 ```Register a custom predicate for type narrowing.
 `pred-name` is the predicate name as a string, `narrow-type` is the positive
 branch type. Predicates are usually one-way by default (i.e. false result does
 not always imply the value is outside `narrow-type`. Set `exact?` to true if
 the predicate is a type discriminator (i.e. false implies not `narrow-type`).
 Omitting `exact?` leaves any existing exactness unchanged.
```
  [pred-name narrow-type &opt exact?]
  (put *predicate-narrowing* pred-name narrow-type)
  (when (not (nil? exact?))
    (put *predicate-exact* pred-name (if exact? true nil))))

(defn narrowing-exact?
  "True if a registered narrowing predicate is an exact type discriminator."
  [pred-name]
  (get *predicate-exact* pred-name))

(def *predicate-type-arg*
  ```Predicate -> {:arg N :exact? bool} for tests whose type is an argument,
  e.g. (isa? x T). The type argument must be a keyword or quoted compound form
  at each call site to be used for narrowing.```
  (table
    "isa?"  (struct :arg 2 :exact? true)
    "type=" (struct :arg 2 :exact? false)))


(defn register-narrowing-type-arg
  ```Register a predicate `pred-name` whose type is at `arg-index`.
 `arg-index` is 1-based and must be at least 2 (the value being tested is arg 1).
 Set `exact?` to true if predicate is an exact type discriminator (default false).
 The type argument must be a keyword or quoted compound form at each call site,
 a variable type is not narrowed.
```
  [pred-name arg-index &opt exact?]
  (when (< arg-index 2)
    (error (string "narrowing type argument must be at index 2 or later, got "
                   arg-index)))
  (put *predicate-type-arg* pred-name
       (struct :arg arg-index :exact? (if exact? true false))))


(def *op-type-schemes*
  ```Operator -> type-schemes map used for inference.
  op -> (:fn [arg-types...] ret-type).```
  (table
   "+" '(:fn [:number :number] :number)
   "-" '(:fn [:number :number] :number)
   "*" '(:fn [:number :number] :number)
   "/" '(:fn [:number :number] :number)
   "++" '(:fn [:number] :number)
   "--" '(:fn [:number] :number)
   "<" '(:fn [:number :number] :boolean)
   ">" '(:fn [:number :number] :boolean)
   "=" '(:fn :any :any :boolean)
   "not=" '(:fn :any :any :boolean)
   "not" '(:fn [:boolean] :boolean)
   "string" '(:fn [:dynamic] :string)
   "length" '(:fn [:dynamic] :number)
   "get" '(:fn [:dynamic :dynamic] :dynamic)
   "in" '(:fn [:dynamic :dynamic] :dynamic)
   "put" '(:fn [:mutable :dynamic :dynamic] :dynamic)
   "array/push" '(:fn [:mutable :dynamic] :dynamic)
   "update" '(:fn [:mutable :dynamic :dynamic] :dynamic)
   "array/pop" '(:fn [:array] :dynamic)
   "array/clear" '(:fn [:array] :array)
   "table/clear" '(:fn [:table] :table)
   "string/join" '(:fn [:array :string] :string)
   "string/format" '(:fn [:string] :string)
   "scan-number"  '(:fn [:string] :number)
   "describe" '(:fn [:dynamic] :string)
   "print" '(:fn [:dynamic] :nil)
   "flush" '(:fn [] :nil)
   "error" '(:fn [:string] :nil)
   "tuple" '(:fn [:dynamic] :tuple)
   "array" '(:fn [:dynamic] :array)
   "keys" '(:fn [:dynamic] :array)
   "values" '(:fn [:dynamic] :array)
   "pairs" '(:fn [:dynamic] :array)
   "length" '(:fn [:dynamic] :number)
   "first" '(:fn [:dynamic] :dynamic)
   "last" '(:fn [:dynamic] :dynamic)
   "gensym" '(:fn [] :symbol)
   "keyword" '(:fn [:string] :keyword)
   "symbol" '(:fn [:string] :symbol)
   "string/from-bytes" '(:fn [:number] :string)
   "string?" '(:fn [:dynamic] :boolean)
   "number?" '(:fn [:dynamic] :boolean)
   "boolean?" '(:fn [:dynamic] :boolean)
   "keyword?" '(:fn [:dynamic] :boolean)
   "nil?" '(:fn [:dynamic] :boolean)
   "symbol?" '(:fn [:dynamic] :boolean)))
