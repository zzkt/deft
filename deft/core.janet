# -*- mode: janet; -*-
# deft/core: type predicates, casting, function types

(use ./dispatch)

(var *type-registry*
  "Table mapping type labels (keywords) to their predicate functions." (table))

(var *guard-registry* nil)
(var *type-predicates* nil)

(var *value-types*
   "Table mapping values to their declared type label." (table))

(var *var-types*
  "Table mapping variable names (symbols) to their declared type." (table))

(var deft-refs
  "Reference table for macroexpansion access to runtime declarations (see: init.janet)"  @{})

(defn deft-ref
  "Look up a deft reference by key."
  [k]
  (get deft-refs k))

(defn register-type
  "Register a named type predicate, warning when a name is redefined."
  [name pred &opt guard replace?]
  (when (not (or (function? pred) (cfunction? pred)))
    (errorf "type %q predicate must be a function returning a boolean" name))
  (when (or (not (nil? (get *type-predicates* name)))
            (not (nil? (get *type-registry* name))))
    (unless replace?
      (warn-compile
       (string "type :" name
               " was redefined. Use replace-type! if this is intentional.")
       :strict (dyn *current-file*))))
  (put *type-registry* name pred)
  (put *guard-registry* name guard)
  pred)

(set *guard-registry* @{})

(defn register-guard
  "Register a guard predicate for a record type. Returns the guard-fn."
  [name guard-fn]
  (put *guard-registry* name guard-fn)
  guard-fn)

(defn guard-of
  "Return the registered guard predicate for a record type, or nil."
  [name]
  (get *guard-registry* name))

(defn shape-satisfied?
  "Check whether value passes a record's field/shape checks (excluding the
   guard). target-name must be a registered record type; value must be a
   table/struct. Returns true when the shape predicate passes."
  [target-name value]
  (when (or (table? value) (struct? value))
    (let [pred (get *type-registry* target-name)]
      (and pred (pred value)))))

(defn unregister-type
  "Remove a named type predicate and its guard."
  [name]
  (var old (get *type-registry* name))
  (put *type-registry* name nil)
  (put *guard-registry* name nil)
  old)

(defn untype
  "Alias for unregister-type."
  [name]
  (unregister-type name))

(defn tag-value
  "Associate a value with its declared type."
  [v T]
  (put *value-types* v T))


# Shadow built-in type form
(def core-type type)

(defn type :shadow
  "Return the declared type of a value."
  [v]
  (or (get *value-types* v) (core-type v)))

(defn fn-type?
  "Check if a form is a function. i.e. (:fn [args... -> ret])"
  [t]
  (and (tuple? t)
       (or (= :fn (first t))
           (= 'fn (first t))) (> (length t) 1)))

(defn parse-fn-type
  "Parse (:fn [arg ... -> ret]) into {:args [arg ... ] :ret ret}"
  [t]
  (if (and (= (length t) 3)
           (or (array? (get t 1)) (tuple? (get t 1))))
    {:args (tuple ;(get t 1)) :ret (get t 2)}
    (let [parts (get t 1)]
      (var i 0)
      (var args @[])
      (while (< i (length parts))
        (let [p (parts i)]
          (if (or (= p :->) (= p (quote ->)))
            (break)
            (do (array/push args p) (++ i)))))
      (let [ret (if (< i (length parts)) (parts (+ i 1)) :dynamic)]
        {:args (tuple ;args) :ret ret}))))

(set *type-predicates*
  (table
    # explicit dynamic type
    :dynamic (fn [_] true)
    :any (fn [_] true)
    # core Janet types
    :nil nil?
    :boolean boolean?
    :number number?
    :integer int?
    :string string?
    :keyword keyword?
    :symbol symbol?
    :buffer buffer?
    :bytes buffer?
    :table table?
    :struct struct?
    :array array?
    :tuple tuple?
    :function function?
    # as infered from core types
    :callable (fn [v] (or (function? v) (cfunction? v)))
    :mutable (fn [v] (or (table? v) (array? v) (buffer? v) (fiber? v)))
    :immutable (fn [v] (not (or (table? v) (array? v) (buffer? v) (fiber? v))))))

(put *type-predicates* :type
  (fn [v]
    (or (function? v) (cfunction? v) (fn-type? v)
        (and (keyword? v)
             (not (nil? (or (get *type-predicates* v)
                            (get *type-registry* v))))))))

(defn compound-type?
  "Check if T is a compound type form."
  [T]
  (and (tuple? T) (or (= :or (first T)) (= 'or (first T))
                      (= :and (first T)) (= 'and (first T))
                      (= :not (first T)) (= 'not (first T))
                      (= :array (first T))
                      (= :tuple (first T))
                      (= :table (first T))
                      (= :string (first T)))))

(var *predicate-cache*
  "Cache for compound-type-form -> predicate function."
  (table))

# forward declaration required for mutual recursion with build-compound-predicate
(var type-predicate nil)

(defn- build-compound-predicate
  "Build a predicate function for a compound type form (or/and/not/array/tuple/table/string)."
  [T]
  (let [op (keyword (first T))]
    (case op
      :or (let [sub-preds (map type-predicate (array/slice T 1))]
            (fn [v] (some (fn [p] (p v)) sub-preds)))
      :and (let [sub-preds (map type-predicate (array/slice T 1))]
             (fn [v]
               (var ok true)
               (each p sub-preds
                 (when (not (p v))
                   (set ok false) (break)))
               ok))
      :not (let [pred (type-predicate (T 1))]
             (fn [v] (not (pred v))))
      :array (let [elem-pred (type-predicate (T 1))]
               (fn [v] (and (array? v) (all elem-pred v))))
      :tuple (let [elem-pred (type-predicate (T 1))]
               (fn [v] (and (tuple? v) (all elem-pred v))))
      :table (let [key-pred (type-predicate (T 1))
                   val-pred (type-predicate (T 2))]
               (fn [v]
                 (when (table? v)
                   (var ok true)
                   (each [k vv] (pairs v)
                     (when (or (not (key-pred k)) (not (val-pred vv)))
                       (set ok false) (break)))
                   ok)))
      :string (let [elem-pred (type-predicate (T 1))]
                (fn [v]
                  (and (string? v)
                       (all (fn [b] (elem-pred (string/from-bytes b))) v)))))))

# the thankless thunk post declaration of build-compound-predicate
(set type-predicate
  (fn [t]
  (cond
    (compound-type? t)
    (or (get *predicate-cache* t)
        (let [pred (build-compound-predicate t)]
          (put *predicate-cache* t pred)
          pred))
    (fn-type? t) (fn [v] (function? v))
    (keyword? t) (or (get *type-predicates* t)
                     (get *type-registry* t)
                     (errorf "unknown type: %q" t))
    (or (get *type-registry* t)
        (errorf "unknown type: %q" t)))))


(defn registered-types
  "Return the table of registered type predicates."
  []
  *type-registry*)

(defn isa?
  "Check if a value satisfies a type predicate. For record types with a
   registered guard, also requires the guard to pass."
  [v T]
  (let [guard (guard-of T)]
    (and ((type-predicate T) v)
         (or (nil? guard) (guard v)))))

(defn dynamic-type?
  "Check if T is :dynamic or :any type."
  [T]
  (or (= :dynamic T) (= :any T)))

(defn type?
  ```Check if a value is a registered or built-in type keyword.
Returns true if keyword is regestered as a type (e.g. :number)
Returns false for non-type values. (e.g. "number").
```
  [T]
  (if (fn-type? T)
    true
    (and (keyword? T)
         (not= nil (or (get *type-predicates* T)
                        (get *type-registry* T))))))

(defn type-op
  "Return the keyword of a compound type form, or nil."
  [t]
  (when (and (tuple? t) (> (length t) 0)
             (or (symbol? (first t)) (keyword? (first t))))
    (keyword (first t))))

(defn- type-op?
  [t op]
  (= op (type-op t)))

(defn- flatten-type-op
  [op forms]
  (def out @[])
  (each form forms
    (if (type-op? form op)
      (each x (array/slice form 1) (array/push out x))
      (array/push out form)))
  out)

(defn- dedupe-types
  [forms]
  (def out @[])
  (each form forms
    (unless (find |(= $ form) out)
      (array/push out form)))
  out)

(defn- simplify-and
  [operands]
  (def flat (dedupe-types (flatten-type-op :and operands)))
  (def without-top
    (filter (fn [x] (not (dynamic-type? x))) flat))
  (cond
    (empty? without-top) :dynamic
     (= 1 (length without-top)) (first without-top)
     (some (fn [x]
             (and (type-op? x :not)
                  (= 2 (length x))
                  (find |(= $ (get x 1)) without-top)))
           without-top)
     (tuple :or)
     :else
     (let [ors (filter |(type-op? $ :or) without-top)
           nots (filter |(type-op? $ :not) without-top)
           others (filter (fn [x] (not (or (type-op? x :or)
                                           (type-op? x :not))))
                          without-top)]
       (if (not= 1 (length ors))
         (apply tuple :and without-top)
         (let [alts (array/slice (first ors) 1)
               not-targets (map (fn [n] (get n 1)) nots)
               concrete-in-union
               (some (fn [c] (when (find |(= $ c) alts) c))
                     (filter keyword? others))]
           (var remaining
                (filter (fn [a] (not (find |(= $ a) not-targets))) alts))
           (when concrete-in-union
             (set remaining (filter |(= $ concrete-in-union) remaining)))
           (cond
             (empty? remaining) (tuple :or)
             (= 1 (length remaining))
             (let [alt (first remaining)
                   kept-nots (filter (fn [n] (not (find |(= $ (get n 1)) alts)))
                                     nots)
                   kept-others (filter (fn [x] (not= x concrete-in-union)) others)
                   kept (dedupe-types
                         (array/concat @[alt] kept-nots kept-others))]
               (if (= 1 (length kept)) (first kept) (apply tuple :and kept)))
             :else
              (let [kept-nots (filter (fn [n] (not (find |(= $ (get n 1)) alts)))
                                      nots)
                    kept (array/concat @[(apply tuple :or remaining)]
                                       kept-nots others)]
                (if (= 1 (length kept))
                  (first kept)
                  (apply tuple :and kept)))))))))


(defn- simplify-or
  [operands]
  (def flat0 (dedupe-types (flatten-type-op :or operands)))
  (def flat (filter (fn [x] (not (and (type-op? x :or) (= 1 (length x)))))
                    flat0))
  (cond
    (some dynamic-type? flat) :dynamic
    (empty? flat) (tuple :or)
    (= 1 (length flat)) (first flat)
    :else (apply tuple :or flat)))

(defn simplify-compound-type
  ```Simplify a compound type form.
 Flattens :and/:or, drops :dynamic from :and, cancels double negation, and
 removes union alternatives excluded by (:not T).```
  [t]
  (cond
    (keyword? t) t
    (fn-type? t) t
    (and (tuple? t) (> (length t) 0)
         (or (symbol? (first t)) (keyword? (first t))))
    (let [op (keyword (first t))]
      (case op
        :and (simplify-and (map simplify-compound-type (array/slice t 1)))
        :or (simplify-or (map simplify-compound-type (array/slice t 1)))
        :not (if (= 2 (length t))
               (let [inner (simplify-compound-type (get t 1))]
                 (cond
                   (and (tuple? inner) (= :not (first inner))
                        (= 2 (length inner)))
                   (get inner 1)
                   (dynamic-type? inner) (tuple :or)
                   (tuple :not inner)))
               t)
        :array (if (= 2 (length t))
                 (tuple :array (simplify-compound-type (get t 1)))
                 t)
        :tuple (if (= 2 (length t))
                 (tuple :tuple (simplify-compound-type (get t 1)))
                 t)
        :table (if (= 3 (length t))
                 (tuple :table (simplify-compound-type (get t 1))
                        (simplify-compound-type (get t 2)))
                 t)
        :string (if (= 2 (length t))
                  (tuple :string (simplify-compound-type (get t 1)))
                  t)
        t))
    t))

(defn type=
  "Check if a value's type matches a given type."
  [v T]
  (= (type v) T))

(defn type-name
  "Return the keyword name for a type value, or nil for anonymous predicates."
  [T]
  (when (keyword? T) T))

(defn consistent?
  "Consistency relation from Siek & Taha.
:dynamic is consistent with every type; otherwise requires equality."
  [a b]
  (or (= a b) (dynamic-type? a) (dynamic-type? b)))

(defn fn-type-of
  "Retrieve the inferred or declared type scheme for a named function.
Returns nil when no scheme has been recorded."
  [name]
  (get *inferred-fn-types* name))

(defn type-info
  ```Return a type-info table for a value v.
Keys are :runtime-type (the raw Janet type)
     and  :deft-type (if the value was tagged via deftval/deftv/define)
For info about a typed function use (fn-type-of 'name).
```
  [v]
  (def info @{:runtime-type (core-type v)})
  (let [dt (get *value-types* v)]
    (when dt (put info :deft-type dt)))
  info)

(defn cast
  ```Validate and tag a value with a type at runtime.
When *checking-enabled* is true, raises an error with blame context if
the value does not satisfy target-type predicate. For function types,
wraps the value in a type checking wrapper for args and return on every call.
Returns the (possibly wrapped) value.
```
  [value target-type blame]
  (var result value)
  (when *checking-enabled*
    (unless (dynamic-type? target-type)
      (if (fn-type? target-type)
        (do
          (unless (function? value)
            (errorf "Type error (%s): expected function, got %s"
                    blame (describe value)))
          (let [parsed (parse-fn-type target-type)
                arg-types (parsed :args)
                ret-type (parsed :ret)]
            (set result
              (fn [& args]
                (each i (range (length arg-types))
                  (when (< i (length args))
                    (let [a (get args i)
                          t (get arg-types i)]
                      (cast a t (string blame ":arg" (string i) " (caller blamed)")))))
                (let [result-val (apply value args)]
                  (cast result-val ret-type
                        (string blame ":return (function blamed)")))))))
        (let [pred (type-predicate target-type)]
          (unless (pred value)
            (let [guard (guard-of target-type)]
              (if (and guard (= :keyword (type target-type))
                       (shape-satisfied? target-type value)
                       (not (guard value)))
                # guard failed but shape is valid: say so precisely
                (errorf "Type error (%s): guard predicate failed. fields may be incorrect."
                        blame)
                (errorf "Type error (%s): expected %q, got %s"
                        blame target-type (describe value)))))
          # shape is valid; run the guard separately when one is registered
          (let [guard (guard-of target-type)]
            (when (and guard (not (guard value)))
              (errorf "Type error (%s): guard predicate failed. fields may be incorrect."
                      blame)))))))
  result)
