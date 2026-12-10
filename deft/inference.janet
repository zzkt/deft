# -*- mode: janet; -*-
# deft/inference: bidirectional type inference

(use ./dispatch)
(use ./core)
(use ./unify)

(var *infer-substitution*
  "Mutable substitution table used during inference.
Maps type variables (as gensyms) to resolved types.
Reset at the start of each infer-defn call."  @{})

(defn reset-inference!
  "Reset the shared inference substitution table."
  []
  (set *infer-substitution* @{}))

(var *check-mode*
  "Normal inference uses a conservative dynamic join. When set to true,
 `infer-if` uses a concrete-branch join (as seen in check-form/deftcheck)."
  false)

# Forward declarations required for mutually recursive functions
# DO NOT change evaluation order of these vars and the functions
# set further on. (c.f. fragile expansion scope)
(var infer-tuple nil)
(var infer-if nil)
(var infer-binding nil)
(var infer-seq nil)
(var infer-fn nil)
(var infer-let nil)
(var infer-call nil)
(var infer-scheme-call nil)
(var infer-dynamic-call nil)

(defn- default-to-dynamic
  "Replace all unbound type variables with :dynamic."
  [t]
  (cond
    (type-var? t) :dynamic
     (tuple? t)
     (let [op (first t)]
       (case op
         :fn (tuple :fn
                (map default-to-dynamic (get t 1))
                (default-to-dynamic (get t 2)))
         (apply tuple op (map default-to-dynamic (array/slice t 1)))))
     t))

(defn- unify-and-record
  ```Unify a and b, record the substitution, and return unified type.
Returns :dynamic on unification failure.
```
  [a b]
  (try
    (let [s (unify a b)]
      (merge-into *infer-substitution* s)
      (apply-subst s a))
    ([_] :dynamic)))

(defn fresh-arg-env
  ```Build an inference env from param names and declared types.
Declared types, enums, and compound types are used as is, unannotated
are given fresh type vars.
```
  [names types]
  (let [env @{}]
    (each i (range (length names))
      (def raw-type (if (< i (length types)) (types i) nil))
      (def declared? (and raw-type
                          (or (keyword? raw-type)
                              (fn-type? raw-type)
                              (compound-type? raw-type))
                          (not (dynamic-type? raw-type))))
      (put env (names i)
           (if declared? raw-type (fresh-tvar))))
    env))

(defn- subst-resolve
  ```Resolve a single type through substitution.
Returns the type variable itself if not (yet) resolved.```
  [t]
  (if (type-var? t)
    (get *infer-substitution* t t)
    t))

(defn- free-tvar?
  "Check whether t is a type variable not bound in *infer-substitution*."
  [t]
  (and (type-var? t)
       (let [resolved (get *infer-substitution* t)]
         (or (nil? resolved) (= resolved t)))))

(defn- lookup-type
  ```Look up a symbol's inferred type, resolving through substitution.
Returns :dynamic for unresolved variables.
```
  [env sym]
  (or (subst-resolve (get env sym)) :dynamic))

(defn- trace-print
  ```Print a formatted line to stderr when inference tracing is enabled.
fmt is a format string (supports %p); rest are values to format.
```
  [fmt & args]
  (when *inference-trace-enabled*
    (apply eprintf fmt args)))

(defn- bind-iter-vars
  ```Bind `each` iterator variable(s) in env, defaulting to :dynamic.
Handles both a bare symbol (each x coll) and destructuring
(each [k v] coll), binding every symbol in the spec.```
  [env spec]
  (if (symbol? spec)
    (put env spec :dynamic)
    (each s spec (put env s :dynamic))))

(defn- infer-syn
  ```Synthesize type of expression form.
env is extended in place by def/var/let.
Prints trace output to stderr when inference tracing is enabled.```
  [env form]
  (def result
    (cond
      (string? form) :string
       (number? form) :number
       (boolean? form) :boolean
       (keyword? form) :keyword
       (nil? form) :nil
       (symbol? form) (lookup-type env form)
       (tuple? form) (infer-tuple env form)
       :dynamic))
  (trace-print "  infer %p => %p" form (default-to-dynamic result))
  result)

(varfn infer-tuple [env form]
  (let [op (first form)
        args (array/slice form 1)]
    (case op
      'if (infer-if env args)
          'def (infer-binding env args)
          'var (infer-binding env args)
          'do (infer-seq env args)
          'fn (infer-fn env args)
          'let (infer-let env args)
          'quote :dynamic
       'while (infer-seq env args)
          'when (infer-if env (tuple (get form 1)
                                     (apply tuple 'do (array/slice form 2))))
          'for (let [iv (get form 1)] (put env iv :number)
                    (infer-seq env (array/slice form 4)))
          'each (let [spec (get form 1)] (bind-iter-vars env spec)
                     (infer-seq env (array/slice form 3)))
          (infer-call env op args))))


(defn- merge-substitutions
  ```Merge then-branch and else-branch substitutions into *infer-substitution*.
 When a variable resolves to different types in each branch, unify to :dynamic.
```
  [then-subst else-subst]
  (each [k v] (pairs then-subst)
    (def ev (get else-subst k :not-found))
    (put *infer-substitution* k
         (if (= :not-found ev) v
             (if (= v ev) v :dynamic))))
  (each [k v] (pairs else-subst)
    (when (= :not-found (get then-subst k :not-found))
      (put *infer-substitution* k v))))

(defn- type-form?
  "True when T is a well-formed type form usable as a narrowing target."
  [T]
  (cond
    (keyword? T) true
    (fn-type? T) true
    (and (tuple? T) (> (length T) 0) (type-op T))
    (let [op (type-op T)
          n (length T)]
      (case op
        :or  (all type-form? (array/slice T 1))
        :and (all type-form? (array/slice T 1))
        :not (and (= n 2) (type-form? (get T 1)))
        :array (and (= n 2) (type-form? (get T 1)))
        :tuple (and (= n 2) (type-form? (get T 1)))
        :table (and (= n 3) (type-form? (get T 1)) (type-form? (get T 2)))
        :string (and (= n 2) (type-form? (get T 1)))
        false))
    false))

(defn- literal-type
  "Return a validated type form from a literal keyword/quoted argument, or nil."
  [form]
  (def t
    (cond
      (keyword? form) form
      (and (tuple? form) (= 'quote (first form)) (= 2 (length form)))
      (get form 1)
      nil))
  (when (and (type-form? t) (not (dynamic-type? t))) (simplify-compound-type t)))


(defn- try-narrow-predicate
  ```Check if `condition` is a predicate call and if so, return narrowing info.

 Supports predicates (optionally negated) with a fixed narrow type and literal
 type-argument tests e.g (isa? x T) and (type= x T).

 Returns [sym narrow-type saved-type negated? exact?] or nil.
```
  [env condition]
  (when (and (tuple? condition)
             (symbol? (first condition))
             (> (length condition) 1))
    (def negated? (= 'not (first condition)))
    (def inner (if negated? (get condition 1) condition))
    (when (and (tuple? inner)
               (symbol? (first inner))
               (> (length inner) 1))
      (let [pred-name (string (first inner))
            fixed-raw (get *predicate-narrowing* pred-name)
            fixed (when fixed-raw (simplify-compound-type fixed-raw))
            type-arg (get *predicate-type-arg* pred-name)]
        (cond
          # c1
          fixed
          (let [sym (in inner 1)
                saved (get env sym)
                exact? (narrowing-exact? pred-name)]
            (trace-print "  narrow: %p -> %p (was %p) negated=%p exact=%p"
                         sym fixed saved negated? exact?)
            [sym fixed saved negated? exact?])
          # c2
          (and type-arg (>= (length inner) (get type-arg :arg)))
          (let [sym (in inner 1)
                tested (literal-type (get inner (get type-arg :arg)))]
            (when tested
              (let [saved (get env sym)
                    exact?
                    (if (and (get type-arg :exact?)
                             (keyword? tested)
                             (guard-of tested))
                      false
                      (get type-arg :exact?))]
                (trace-print "  narrow: %p -> %p (was %p) negated=%p exact=%p (type arg)"
                             sym tested saved negated? exact?)
                [sym tested saved negated? exact?]))))))))

(defn- narrow-conflict?
  "Check if declared type conflicts with narrowed type."
  [saved-type narrow-type negated? exact?]
  (and (keyword? saved-type) (keyword? narrow-type)
       (not (dynamic-type? saved-type))
       (if negated?
         (and exact? (= saved-type narrow-type))
         (not= saved-type narrow-type))))

(defn- negate-type
  "Return the complement of a type form, cancelling double negation."
  [t]
  (simplify-compound-type
   (if (and (tuple? t) (= :not (first t)) (= 2 (length t)))
     (get t 1)
     (tuple :not t))))

(defn- exclude-type
  ```Refine `saved` by excluding `tested`.
e.g. :dynamic \\ :string -> (:not :string).```
  [saved tested]
  (def C (negate-type tested))
  (simplify-compound-type
   (cond
     (or (nil? saved) (dynamic-type? saved) (type-var? saved) (= saved tested))
     C
     (and (tuple? saved) (= :and (first saved)))
     (apply tuple :and (array/concat (array/slice saved 1) @[C]))
     (tuple :and saved C))))

(defn- deep-sym?
  "Check if a symbol appears anywhere in a form (including nested tuples)."
  [form sym]
  (or (and (symbol? form) (= form sym))
      (and (tuple? form) (some |(deep-sym? $ sym) form))))

# see above: forward declarations
(varfn infer-if [env [condition then & else]]
  (let [narrow-info (try-narrow-predicate env condition)
        narrow-sym (when narrow-info (narrow-info 0))
        narrow-type (when narrow-info (narrow-info 1))
        saved-type (when narrow-info (narrow-info 2))
        negated? (when narrow-info (narrow-info 3))
        exact? (when narrow-info (narrow-info 4))
        negated-tvar? (and negated? (type-var? saved-type))
        then-refine (when narrow-info
                      (cond
                        (not negated?) narrow-type
                        (or (not exact?) negated-tvar?) saved-type
                        (exclude-type saved-type narrow-type)))
        else-refine (when narrow-info
                      (if negated?
                        narrow-type
                        (if exact?
                          (exclude-type saved-type narrow-type)
                          saved-type)))]
    (when narrow-info
      (when (narrow-conflict? saved-type narrow-type negated? exact?)
        (trace-print "  NARROWS CONFLICT: %p vs %p" saved-type narrow-type)
        (error (string "narrows conflict: " saved-type " vs " narrow-type))))
    (infer-syn env condition)
    (def saved-subst (copy-subst *infer-substitution*))
    # Apply refinement for then-branch
    (when (and narrow-sym then-refine) (put env narrow-sym then-refine))
    (def then-type (infer-syn env then))
    (def then-subst (copy-subst *infer-substitution*))
    # Apply complementary refinement for else-branch
    (when narrow-sym (put env narrow-sym else-refine))
    (set *infer-substitution* saved-subst)
    (def else-type (if (first else)
                     (infer-syn env (first else))
                     :nil))
    (def else-subst (copy-subst *infer-substitution*))
    # Restore incoming type
    (when narrow-sym (put env narrow-sym saved-type))
    (merge-substitutions then-subst else-subst)
    # A bare else-branch joins at its incoming type
    (def else-form (first else))
    (def else-bare? (and narrow-sym else-form (symbol? else-form)
                         (= else-form narrow-sym)))
    (def saved-join
      (cond
        (free-tvar? saved-type) :dynamic
         (type-var? saved-type) (subst-resolve saved-type)
         (nil? saved-type) :dynamic
         saved-type))
    (def else-join (if else-bare? saved-join
                       (if (free-tvar? else-type) :dynamic else-type)))
    # A dynamic branch (or free variable) makes a join :dynamic
    (def combined-type
      (if (and (not *check-mode*)
               (or (dynamic-type? then-type) (dynamic-type? else-join)))
        :dynamic
         (unify-and-record then-type else-join)))
    # Propagate narrowing
    (when (and narrow-info (not negated?) (free-tvar? saved-type) (first else))
      (def var-appears-in-else? (some |(deep-sym? $ narrow-sym) else))
      (unless var-appears-in-else?
        (unify-and-record saved-type then-refine)))
    combined-type))

# see above: forward declarations
(varfn infer-binding [env [sym val]]
  (def val-type (infer-syn env val))
  (put env sym (subst-resolve val-type))
  val-type)

# see above: forward declarations
(varfn infer-seq [env forms]
  (var ret-type :dynamic)
  (each f forms
    (set ret-type (infer-syn env f)))
  ret-type)

# see above: forward declarations
(varfn infer-fn [env [params & body]]
  (let [param-names (filter (fn [p]
                              (and (symbol? p)
                                   (not (some |(= p $) '[& &opt &keys]))))
                            params)
        has-rest? (some |(= '& $) params)
        rest-pos (index-of '& params)
        rest-name (when has-rest? (params (+ rest-pos 1)))
        fn-env (merge-into @{} env)]
    (each p param-names
      (put fn-env p (fresh-tvar)))
    (when rest-name
      (put fn-env rest-name (tuple :array :dynamic)))
    (let [body-type (infer-seq fn-env body)
          arg-types (map (fn [p] (lookup-type fn-env p)) param-names)]
      (tuple :fn arg-types body-type))))

# see above: forward declarations
(varfn infer-let [env [bindings & body]]
  (let [p2 (partition 2 bindings)]
    (each [sym val] p2
      (put env sym (subst-resolve (infer-syn env val)))))
  (infer-seq env body))

# see above: forward declarations
(varfn infer-call [env op args]
  (def op-str (when (symbol? op) (string op)))
  (def element-type
    (when (and (= op-str "in") (= (length args) 2))
      (def coll (in args 0))
      (when (symbol? coll)
        (def coll-type (lookup-type env coll))
        (when (and (tuple? coll-type)
                   (or (= :tuple (first coll-type)) (= :array (first coll-type)))
                   (> (length coll-type) 1))
          (trace-print "  in-element: %p[%p] => %p" coll (in args 1) (coll-type 1))
          (coll-type 1)))))
  (if element-type element-type
      (let [scheme (if op-str (get *op-type-schemes* op-str))]
        (if scheme
          (infer-scheme-call env args scheme)
          (infer-dynamic-call env op args)))))

# see above: forward declarations
(defn- unify-arg-with-param
  ```Unify an inferred `arg-type` with a scheme `param-type`.
Returns updated `subst` or nil on failure.
```
  [subst arg-type param-type]
  (try
    (compose-subst
     (unify (apply-subst subst arg-type)
            (apply-subst subst param-type))
     subst)
    ([_] subst)))

# see above: forward declarations
(varfn infer-scheme-call [env args scheme]
  (let [arg-spec (get scheme 1)
        flat-scheme? (not (or (array? arg-spec) (tuple? arg-spec)))
        param-types (if flat-scheme?
                      (tuple ;(array/slice scheme 1 (- (length scheme) 1)))
                      arg-spec)
        ret-type (if flat-scheme? (last scheme) (get scheme 2))
        n-params (length param-types)]
    (var subst @{})
    (each i (range (length args))
      (let [arg-type (infer-syn env (args i))
            param-idx (min i (- n-params 1))
            param-type (get param-types param-idx)]
        (when (and (= :mutable param-type) (= :immutable arg-type))
          (error (string "expected mutable, got " arg-type)))
        (set subst (unify-arg-with-param subst arg-type param-type))))
    (merge-into *infer-substitution* subst)
    (default-to-dynamic (apply-subst subst ret-type))))

# see above: forward declarations
(varfn infer-dynamic-call [env op args]
  (if (not (symbol? op)) :dynamic
     (let [fn-type (lookup-type env op)]
       (if (not (and (tuple? fn-type) (= :fn (first fn-type)))) :dynamic
          (let [param-types (get fn-type 1)
                ret-type (get fn-type 2)]
            (var subst @{})
            (each i (range (length args))
              (when (< i (length param-types))
                (def arg-type (infer-syn env (args i)))
                (set subst (unify-arg-with-param subst arg-type (param-types i)))))
            (merge-into *infer-substitution* subst)
            (default-to-dynamic (apply-subst subst ret-type)))))))

(defn infer-syn-form
  "Synthesize the type of a form, resolving type vars to :dynamic."
  [env form]
  (default-to-dynamic (infer-syn env form)))

(defn infer-expression
  ```Infer the type of an arbitrary expression using a fresh inference environment.
Returns the resolved type(s) and accepts an optional initial type env table.
Use at runtime (or compile-time in macros) for ad-hoc type queries.```
  [form &opt env]
  (reset-inference!)
  (default-to-dynamic (infer-syn (or env @{}) form)))

(defn infer-expression-full
  ```Like infer-expression but also returns full substitution and raw type(s).
Useful for debugging.```
  [form &opt env]
  (reset-inference!)
  (let [raw (infer-syn (or env @{}) form)
        resolved (default-to-dynamic raw)
        subst (table ;(mapcat identity (pairs *infer-substitution*)))]
    {:type resolved :raw raw :substitution subst}))

(defn infer-chk-form
  "Check a form against an expected type. Returns nil or an error string."
  [env form expected]
  (def prev *check-mode*)
  (set *check-mode* true)
  (def result
    (try
      (let [syn-type (infer-syn env form)]
        (unify syn-type expected)
        nil)
      ([e]
       (string "type mismatch: expected " expected ", got: " (string e)))))
  (set *check-mode* prev)
  result)

(defn infer-defn
  ```Bidirectional inference for deftn/define function definitions.
Resets the global substitution, runs inference, resolves arg types.
Returns [resolved-arg-types, resolved-return-type, errors].
```
  [name arg-names arg-types body ret-declared]
  (trace-print "\n* infer-defn: %p" name)
  (trace-print "  args: %p with types: %p" arg-names arg-types)
  (trace-print "  body: %p" body)
  (reset-inference!)
  (def env (fresh-arg-env arg-names arg-types))
  (def errors @[])
  (def body-type
    (try
      (infer-seq env body)
      ([e]
       (array/push errors (string "inference error in " name ": " e))
       :dynamic)))
  (def resolved-args
    (map (fn [n] (default-to-dynamic (lookup-type env n))) arg-names))
  (def final-ret-type
    (if (and ret-declared (not (dynamic-type? ret-declared)))
      ret-declared
      (default-to-dynamic body-type)))
  (trace-print "  resolved args: %p -> ret: %p" resolved-args final-ret-type)
  [resolved-args final-ret-type errors])
