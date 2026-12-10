# -*- mode: janet; -*-
# deft/inference: bidirectional type inference

(use ./core)
(use ./unify)
(use ./dispatch)

(var *infer-substitution*
  "Mutable substitution table used during inference.
Maps type variables (as gensyms) to resolved types.
Reset at the start of each infer-defn call." @{})

(var *inference-errors*
  "Strict-checking errors accumulated while *check-mode* is true.
 Reset by reset-inference! and by infer-chk-form." @[])

(defn reset-inference!
  "Reset the shared inference substitution table and error accumulator."
  []
  (set *infer-substitution* @{})
  (array/clear *inference-errors*))

(var *check-mode*
  "Normal inference uses a conservative dynamic join. When set to true,
 `infer-if` uses a concrete-branch join (as seen in check-form/deftcheck)."
  false)

# Forward declarations required for mutually recursive functions
# DO NOT change evaluation order of these vars and the functions
# set further on. (c.f. fragile expansion scope)
(var infer-tuple nil)
(var infer-if nil)
(var infer-cond nil)
(var infer-case nil)
(var infer-match nil)
(var infer-typecase nil)
(var infer-binding nil)
(var infer-seq nil)
(var infer-fn nil)
(var infer-let nil)
(var infer-call nil)
(var infer-scheme-call nil)
(var infer-dynamic-call nil)
(var bind-match-pattern nil)
(var bind-positional-patterns nil)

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

(defn- canonical-fn-type
  "Normalise (:fn [args -> ret]) to (:fn args ret). Other types pass through."
  [t]
  (if (and (tuple? t) (= :fn (first t)) (= 2 (length t)))
    (let [parsed (parse-fn-type t)]
      (tuple :fn (parsed :args) (parsed :ret)))
    t))

(defn fresh-arg-env
  ```Build an inference env from param names and declared types.
Declared types, enums, and compound types are used as is, unannotated
are given fresh type vars.
```
  [names types]
  (let [env @{}]
    (each i (range (length names))
      (def raw-type (if (< i (length types)) (types i) nil))
      (def declared-type (canonical-fn-type raw-type))
      (def declared? (and declared-type
                          (or (keyword? declared-type)
                              (fn-type? declared-type)
                              (compound-type? declared-type))
                          (not (dynamic-type? declared-type))))
      (put env (names i)
           (if declared? declared-type (fresh-tvar))))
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

(defn- tuple-element-type
  "Element type of a heterogeneous tuple type, as a union."
  [t]
  (def ts (array/slice t 1))
  (if (= 1 (length ts))
    (ts 0)
    (simplify-compound-type (tuple ;(array/concat @[:or] ts)))))

(defn- element-type-of
  "Attempt to determine element type of a typed collection."
  [t]
  (when (tuple? t)
    (case (first t)
      :array (get t 1)
      :tuple (if (= 2 (length t)) (get t 1) t)
      nil)))

(defn- tuple-component-type
  "Type of component `i` of a tuple element type `elem-type`, or nil if unknown."
  [elem-type i]
  (when (and (tuple? elem-type) (= :tuple (first elem-type)))
    (if (= 2 (length elem-type))
      (get elem-type 1)
      (get elem-type (+ i 1)))))

(defn- iter-element-type
  "Element type for a bare each binding."
  [t]
  (if (and (tuple? t) (= :tuple (first t)) (> (length t) 2))
    (tuple-element-type t)
    t))

(defn- bind-iter-spec
  "Bind an `each` iterator spec from an element type."
  [env spec elem-type]
  (if (symbol? spec)
    (put env spec (or (iter-element-type elem-type) :dynamic))
    (bind-positional-patterns env (array/slice spec 0) elem-type)))

(defn- infer-syn
  ```Synthesize type of expression `form`.
 `env` is extended in place by def/var/let.
 Prints trace output to stderr when inference tracing is enabled.
```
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
          'cond (infer-cond env args)
          'case (infer-case env args)
          'match (infer-match env args)
          'typecase (infer-typecase env args false)
          'typecase-strict (infer-typecase env args true)
          'def (infer-binding env args)
          'var (infer-binding env args)
          'do (infer-seq env args)
          'fn (infer-fn env args)
          'let (infer-let env args)
          'quote :dynamic
       'while (do
                (infer-syn env (get args 0))
                (each f (array/slice args 1) (infer-syn env f))
                :nil)
          'when (infer-if env (tuple (get form 1)
                                     (apply tuple 'do (array/slice form 2))))
          'for (let [loop-env (merge-into @{} env)]
                 (infer-syn env (get args 1))
                 (infer-syn env (get args 2))
                 (put loop-env (get args 0) :number)
                 (each f (array/slice args 3) (infer-syn loop-env f))
                 :nil)
          'each (let [coll-type (infer-syn env (get args 1))
                      loop-env (merge-into @{} env)]
                  (bind-iter-spec loop-env (get args 0)
                                  (element-type-of coll-type))
                  (each f (array/slice args 2) (infer-syn loop-env f))
                  :nil)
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

(defn- merge-branch-substitutions
  ```Merge a list of branch substitutions into *infer-substitution*.
 Disagreements become :dynamic. The saved substitution is the baseline.```
  [saved substs]
  (set *infer-substitution* saved)
  (var acc (copy-subst saved))
  (each s substs
    (merge-substitutions acc s)
    (set acc (copy-subst *infer-substitution*))))

(defn- join-branch-types
  "Join branch types, assigning :dynamic on disagreement."
  [types]
  (if (= 0 (length types))
    :nil
    (do
      (var result (types 0))
      (each t (array/slice types 1)
        (set result (unify-and-record result t)))
      (default-to-dynamic result))))

(defn- infer-branches
  ```Infer branch bodies from base-subst, with an optional [env form] fallback.
 Returns the joined branch type.```
  [saved-subst base-subst branches fallback]
  (def types @[])
  (def substs @[])
  (each [env body] branches
    (set *infer-substitution* base-subst)
    (array/push types (infer-syn env body))
    (array/push substs (copy-subst *infer-substitution*)))
  (when fallback
    (set *infer-substitution* base-subst)
    (array/push types (infer-syn (fallback 0) (fallback 1)))
    (array/push substs (copy-subst *infer-substitution*)))
  (merge-branch-substitutions saved-subst substs)
  (join-branch-types types))

(defn- join-errors
  "Join branch error strings, or nil if there are none."
  [errors]
  (if (> (length errors) 0) (string/join errors "; ") nil))

(defn- type-form?
  "True if T is a well-formed type usable as a narrowing target."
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
                    exact? (if (and (get type-arg :exact?)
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
  "Return the complement of a type form (cancelling double negation)."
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

(defn- if-narrowing
  ```Compute branch refinements for an if `condition` and infer types.
 Returns a struct describing narrowed symbol and then/else types.```
  [env condition]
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
    {:found? (not (nil? narrow-info))
     :sym narrow-sym
     :narrow narrow-type
     :saved saved-type
     :negated? negated?
     :exact? exact?
     :then then-refine
     :else else-refine}))

(defn- walk-if-branches
  "Walk then/else with refinements, merge substitutions, and restore incoming environment."
  [env info then-fn else-fn]
  (let [narrow-sym (info :sym)
        saved-subst (copy-subst *infer-substitution*)]
    (when (and narrow-sym (info :then))
      (put env narrow-sym (info :then)))
    (let [then-result (then-fn)
          then-subst (copy-subst *infer-substitution*)]
      (when narrow-sym
        (put env narrow-sym (info :else)))
      (set *infer-substitution* saved-subst)
      (let [else-result (else-fn)
            else-subst (copy-subst *infer-substitution*)]
        (when narrow-sym
          (put env narrow-sym (info :saved)))
        (merge-substitutions then-subst else-subst)
        [then-result else-result]))))

# see above: forward declarations
(varfn infer-if [env [condition then & else]]
  (let [info (if-narrowing env condition)
        narrow-sym (info :sym)
        saved-type (info :saved)
        [then-type else-type] (walk-if-branches
                               env info
                               (fn [] (infer-syn env then))
                               (fn [] (if (first else)
                                        (infer-syn env (first else))
                                        :nil)))
        else-form (first else)
        else-bare? (and narrow-sym else-form (symbol? else-form)
                        (= else-form narrow-sym))
        saved-join (cond
                     (free-tvar? saved-type) :dynamic
                      (type-var? saved-type) (subst-resolve saved-type)
                      (nil? saved-type) :dynamic
                      saved-type)
        else-join (if else-bare? saved-join
                      (if (free-tvar? else-type) :dynamic else-type))
        combined-type (if (and (not *check-mode*)
                               (or (dynamic-type? then-type)
                                   (dynamic-type? else-join)))
                        :dynamic
                         (unify-and-record then-type else-join))]
    # Propagate narrowing
    (when (and (info :found?) (not (info :negated?))
               (free-tvar? saved-type) (first else))
      (def var-appears-in-else? (some |(deep-sym? $ narrow-sym) else))
      (unless var-appears-in-else?
        (unify-and-record saved-type (info :then))))
    combined-type))

(defn- truthy-literal?
  "True if a form is a literal that always evaluates truthy."
  [form]
  (cond
    (nil? form) false
    (= form false) false
    (or (number? form) (string? form) (keyword? form) (boolean? form)
        (buffer? form) (array? form) (struct? form) (table? form)) true
    (and (tuple? form) (= :brackets (tuple/type form))) true
    (and (tuple? form) (= 'quote (first form)) (= 2 (length form)))
    (let [v (get form 1)] (not (or (nil? v) (= v false))))
    false))

(defn- cond-plan
  "Compute cond branch environments and substitutions."
  [env args]
  (let [n (length args)
        has-else? (= 1 (% n 2))
        pair-count (div (if has-else? (- n 1) n) 2)
        saved-subst (copy-subst *infer-substitution*)
        work-env (merge-into @{} env)
        branches @[]]
    (var i 0)
    (var catch-all? false)
    (while (and (< i pair-count) (not catch-all?))
      (let [test (args (* 2 i))
            body (args (+ (* 2 i) 1))
            info (if-narrowing work-env test)
            sym (info :sym)
            branch-env (merge-into @{} work-env)]
        (when (and sym (info :then))
          (put branch-env sym (info :then)))
        (def test-subst (copy-subst *infer-substitution*))
        (array/push branches [branch-env body test-subst])
        (if (truthy-literal? test)
          (set catch-all? true)
          (do
            (set *infer-substitution* test-subst)
            (when (and sym (info :else))
              (put work-env sym (info :else)))))
        (++ i)))
      {:saved saved-subst
       :branches branches
       :fallback (unless catch-all?
                   [work-env (if has-else? (last args) nil)])
       :fallback-subst (copy-subst *infer-substitution*)
       :catch-all? catch-all?}))

(set infer-cond
     (fn [env args]
       (let [plan (cond-plan env args)
             types @[]
             substs @[]]
         (each [branch-env body subst] (plan :branches)
           (set *infer-substitution* subst)
           (array/push types (infer-syn branch-env body))
           (array/push substs (copy-subst *infer-substitution*)))
         (def fallback (plan :fallback))
         (when fallback
           (set *infer-substitution* (plan :fallback-subst))
           (array/push types (infer-syn (fallback 0) (fallback 1)))
           (array/push substs (copy-subst *infer-substitution*)))
         (merge-branch-substitutions (plan :saved) substs)
         (join-branch-types types))))

(defn- literal-base-type
  "Base deft type of a literal `case` key, or nil if not a literal."
  [v]
  (cond
    (or (number? v) (string? v) (keyword? v) (boolean? v) (nil? v)
        (array? v) (struct? v) (table? v) (buffer? v))
    (type v)
    (and (tuple? v) (= :brackets (tuple/type v)))
    :tuple
     (and (tuple? v) (= 'quote (first v)) (= 2 (length v)))
     (type (get v 1))
     nil))

(set infer-case
     (fn [env args]
       (if (= 0 (length args))
         :dynamic
          (let [dispatch (args 0)
                rest (array/slice args 1)
                nr (length rest)
                has-default? (= 1 (% nr 2))
                pair-count (div nr 2)
                saved-subst (copy-subst *infer-substitution*)]
            (infer-syn env dispatch)
            (let [base-subst (copy-subst *infer-substitution*)
                  dispatch-sym (when (symbol? dispatch) dispatch)
                  branches @[]]
              (var i 0)
              (while (< i pair-count)
                (let [key (rest (* 2 i))
                      body (rest (+ (* 2 i) 1))
                      base (literal-base-type key)
                      branch-env (merge-into @{} env)]
                  (when (and dispatch-sym base)
                    (put branch-env dispatch-sym base))
                  (array/push branches [branch-env body])
                  (++ i)))
              (infer-branches saved-subst base-subst branches
                              [(merge-into @{} env)
                               (if has-default? (last rest) nil)]))))))

(defn- brackets-pattern? [p]
  (and (tuple? p) (= :brackets (tuple/type p))))

(defn- parens-pattern? [p]
  (and (tuple? p) (= :parens (tuple/type p))))

(defn- irrefutable-match-pattern?
  "True if a match pattern always matches."
  [p]
  (cond
    (= p '_) true
    (symbol? p) true
    false))

(set bind-positional-patterns
     (fn [env parts elem-type]
       (def tuple-elem? (and (tuple? elem-type)
                             (= :tuple (first elem-type))))
       (def array-elem (when (and (tuple? elem-type)
                                  (= :array (first elem-type)))
                         (get elem-type 1)))
       (var rest? false)
       (var i 0)
       (each p parts
         (cond
           (= p '&) (set rest? true)
           (= p '_) nil
           rest? (bind-match-pattern env p :dynamic)
           (symbol? p)
           (put env p
                (or (if tuple-elem?
                      (tuple-component-type elem-type i)
                      array-elem)
                    :dynamic))
           (or (tuple? p) (array? p) (struct? p) (table? p))
           (bind-match-pattern env p
                               (or (if tuple-elem?
                                     (tuple-component-type elem-type i)
                                     array-elem)
                                   :dynamic)))
         (++ i))))

(set bind-match-pattern
     (fn [env pattern elem-type]
       (cond
         # c1
         (= pattern '_) nil
         # c2
         (symbol? pattern) (put env pattern (or elem-type :dynamic))
         # c3
         (or (brackets-pattern? pattern) (array? pattern))
         (bind-positional-patterns env (array/slice pattern 0) elem-type)
         # c4
         (parens-pattern? pattern)
         (when (and (> (length pattern) 1)
                    (not= '@ (first pattern))
                    (not= 'quote (first pattern)))
           (bind-match-pattern env (first pattern) elem-type))
         # c5
         (or (struct? pattern) (table? pattern))
         (let [val-type (when (and (tuple? elem-type)
                                   (= :table (first elem-type))
                                   (= 3 (length elem-type)))
                          (get elem-type 2))]
           (each [_ v] (pairs pattern)
             (bind-match-pattern env v (or val-type :dynamic))))
         # thus
         nil)))

(set infer-match
     (fn [env args]
       (if (= 0 (length args))
         :dynamic
          (let [dispatch (args 0)
                rest (array/slice args 1)
                pair-count (div (length rest) 2)
                saved-subst (copy-subst *infer-substitution*)
                dispatch-type (infer-syn env dispatch)
                base-subst (copy-subst *infer-substitution*)
                branches @[]]
            (var irrefutable? false)
            (var i 0)
            (while (< i pair-count)
              (def pattern (rest (* 2 i)))
              (def body (rest (+ (* 2 i) 1)))
              (when (irrefutable-match-pattern? pattern)
                (set irrefutable? true))
              (def branch-env (merge-into @{} env))
              (bind-match-pattern branch-env pattern dispatch-type)
              (array/push branches [branch-env body])
              (++ i))
            (infer-branches saved-subst base-subst branches
                            (unless irrefutable? [env nil]))))))

(set infer-typecase
     (fn [env args _strict?]
       (if (= 0 (length args))
         :dynamic
          (let [val (args 0)
                clauses (array/slice args 1)
                n (length clauses)
                has-final? (= 1 (% n 2))
                pair-count (div n 2)
                saved-subst (copy-subst *infer-substitution*)]
            (infer-syn env val)
            (let [base-subst (copy-subst *infer-substitution*)
                  val-sym (when (symbol? val) val)
                  branches @[]]
              (var i 0)
              (while (< i pair-count)
                (let [tested (literal-type (clauses (* 2 i)))
                      body (clauses (+ (* 2 i) 1))
                      branch-env (merge-into @{} env)]
                  (when (and val-sym tested)
                    (put branch-env val-sym tested))
                  (array/push branches [branch-env body])
                  (++ i)))
              (infer-branches saved-subst base-subst branches
                              [(merge-into @{} env)
                               (if has-final?
                                 (tuple (last clauses) val)
                                 nil)]))))))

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
  (let [param-names  (filter (fn [p]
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
    (cond
      (and (= op-str "in") (= (length args) 2))
      (do
        (def coll (in args 0))
        (when (symbol? coll)
          (def coll-type (lookup-type env coll))
          (when (and (tuple? coll-type)
                     (or (= :tuple (first coll-type)) (= :array (first coll-type)))
                     (> (length coll-type) 1))
            (trace-print "  in-element: %p[%p] => %p" coll (in args 1) (coll-type 1))
            (coll-type 1))))

      (and (= op-str "pairs") (= (length args) 1))
      (do
        (def coll (in args 0))
        (when (symbol? coll)
          (def coll-type (lookup-type env coll))
          (when (and (tuple? coll-type)
                     (= :table (first coll-type))
                     (= 3 (length coll-type)))
            (tuple :tuple (get coll-type 1) (get coll-type 2)))))

      nil))
  (if element-type element-type
      (do
        (def scheme (if op-str (get *op-type-schemes* op-str)))
        (if scheme
          (infer-scheme-call env args scheme op)
          (infer-dynamic-call env op args)))))

# see above: forward declarations
(defn- unify-arg-with-param
  ```Unify an inferred `arg-type` with a scheme `param-type`.
 In check mode a concrete unification failure is recorded in *inference-errors*.

 Returns updated `subst` or nil on failure.
```
  [subst arg-type param-type &opt op i]
  (try
    (compose-subst
     (unify (apply-subst subst arg-type)
            (apply-subst subst param-type))
     subst)
    ([_]
     (when (and *check-mode* op)
       (array/push *inference-errors*
                   (string/format "argument %d of %s: expected %q, got %q"
                                  (if (nil? i) 0 i) (string op) param-type arg-type)))
     subst)))

# see above: forward declarations
(varfn infer-scheme-call [env args scheme op]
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
          (error (string/format "expected mutable, got %q" arg-type)))
        (set subst (unify-arg-with-param subst arg-type param-type op i))))
    (merge-into *infer-substitution* subst)
    (default-to-dynamic (apply-subst subst ret-type))))

# see above: forward declarations
(varfn infer-dynamic-call [env op args]
  (if (not (symbol? op)) :dynamic
     (let [fn-type (canonical-fn-type (lookup-type env op))]
       (if (not (and (tuple? fn-type) (= :fn (first fn-type)))) :dynamic
          (let [param-types (get fn-type 1)
                ret-type (get fn-type 2)]
            (var subst @{})
            (each i (range (length args))
              (when (< i (length param-types))
                (def arg-type (infer-syn env (args i)))
                (set subst (unify-arg-with-param subst arg-type (param-types i) op i))))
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

(var check-cond nil)
(var check-case nil)
(var check-match nil)
(var check-typecase nil)

(varfn check-syn
  "Check a form against an expected type, preserving branch refinements."
  [env form expected]
  (cond
    # c1
    (and (tuple? form) (= 'cond (first form)))
    (check-cond env (array/slice form 1) expected)
    # c2
    (and (tuple? form) (= 'case (first form)))
    (check-case env (array/slice form 1) expected)
    # c3
    (and (tuple? form) (= 'match (first form)))
    (check-match env (array/slice form 1) expected)
    # c4
    (and (tuple? form) (= 'typecase (first form)))
    (check-typecase env (array/slice form 1) expected)
    # c5
    (and (tuple? form) (= 'typecase-strict (first form)))
    (check-typecase env (array/slice form 1) expected)
    # c6
    (and (tuple? form) (= 'if (first form)))
    (let [condition (get form 1)
          then (get form 2)
          else (when (> (length form) 3) (get form 3))
          info (if-narrowing env condition)
          [then-err else-err]
          (walk-if-branches env info
                            (fn [] (check-syn env then expected))
                            (fn [] (check-syn env else expected)))]
      (cond
        (and then-err else-err) (string then-err "; else branch: " else-err)
        then-err then-err
        else-err (string "else branch: " else-err)
        nil))
    # c7
    (and (tuple? form) (= 'while (first form)))
    (let [args (array/slice form 1)]
      (infer-syn env (get args 0))
      (each f (array/slice args 1) (infer-syn env f))
      (check-syn env nil expected))
    # c8
    (and (tuple? form) (= 'for (first form)))
    (let [args (array/slice form 1)
          loop-env (merge-into @{} env)]
      (infer-syn env (get args 1))
      (infer-syn env (get args 2))
      (put loop-env (get args 0) :number)
      (each f (array/slice args 3) (infer-syn loop-env f))
      (check-syn env nil expected))
    # c9
    (and (tuple? form) (= 'each (first form)))
    (let [args (array/slice form 1)
          coll-type (infer-syn env (get args 1))
          loop-env (merge-into @{} env)]
      (bind-iter-spec loop-env (get args 0) (element-type-of coll-type))
      (each f (array/slice args 2) (infer-syn loop-env f))
      (check-syn env nil expected))
    # c10
    (and (tuple? form) (= 'do (first form)))
    (let [body (array/slice form 1)
          n (length body)]
      (if (= 0 n)
        (check-syn env nil expected)
        (do
          (each f (array/slice body 0 (- n 1)) (infer-syn env f))
          (check-syn env (last body) expected))))
    # c11
    (and (tuple? form) (= 'when (first form)))
    (check-syn env
               (tuple 'if (get form 1) (apply tuple 'do (array/slice form 2)))
               expected)
    # thus
    (let [syn-type (infer-syn env form)]
      (try
        (do (merge-into *infer-substitution* (unify syn-type expected)) nil)
        ([e]
         (if (dynamic-type? expected)
           (string e)
           (string/format "type mismatch: expected %q, got: %s"
                          expected (string e))))))))

(defn- check-branches
  ```Check branch bodies from `base-subst`, with an optional [env form] fallback.
 Returns the joined error string or nil.```
  [saved-subst base-subst branches fallback expected]
  (let [errors @[]
        substs @[]]
    (each [env body] branches
      (set *infer-substitution* base-subst)
      (def err (check-syn env body expected))
      (when err (array/push errors err))
      (array/push substs (copy-subst *infer-substitution*)))
    (when fallback
      (set *infer-substitution* base-subst)
      (def err (check-syn (fallback 0) (fallback 1) expected))
      (when err (array/push errors err))
      (array/push substs (copy-subst *infer-substitution*)))
    (merge-branch-substitutions saved-subst substs)
    (join-errors errors)))

(set check-cond
     (fn [env args expected]
       (let [plan (cond-plan env args)
             errors @[]
             substs @[]]
         (each [branch-env body subst] (plan :branches)
           (set *infer-substitution* subst)
           (def err (check-syn branch-env body expected))
           (when err (array/push errors err))
           (array/push substs (copy-subst *infer-substitution*)))
         (def fallback (plan :fallback))
         (when fallback
           (set *infer-substitution* (plan :fallback-subst))
           (def err (check-syn (fallback 0) (fallback 1) expected))
           (when err (array/push errors err))
           (array/push substs (copy-subst *infer-substitution*)))
         (merge-branch-substitutions (plan :saved) substs)
         (join-errors errors))))

(set check-case
     (fn [env args expected]
       (if (= 0 (length args))
         (check-syn env nil expected)
         (let [dispatch (args 0)
               rest (array/slice args 1)
               nr (length rest)
               has-default? (= 1 (% nr 2))
               pair-count (div nr 2)
               saved-subst (copy-subst *infer-substitution*)]
           (infer-syn env dispatch)
           (let [base-subst (copy-subst *infer-substitution*)
                 dispatch-sym (when (symbol? dispatch) dispatch)
                 branches @[]]
             (var i 0)
             (while (< i pair-count)
               (let [key (rest (* 2 i))
                     body (rest (+ (* 2 i) 1))
                     base (literal-base-type key)
                     branch-env (merge-into @{} env)]
                 (when (and dispatch-sym base)
                   (put branch-env dispatch-sym base))
                 (array/push branches [branch-env body])
                 (++ i)))
             (check-branches saved-subst base-subst branches
                             [(merge-into @{} env)
                              (if has-default? (last rest) nil)]
                             expected))))))

(set check-match
     (fn [env args expected]
       (if (= 0 (length args))
         (check-syn env nil expected)
         (let [dispatch (args 0)
               rest (array/slice args 1)
               pair-count (div (length rest) 2)
               saved-subst (copy-subst *infer-substitution*)
               dispatch-type (infer-syn env dispatch)
               base-subst (copy-subst *infer-substitution*)
               branches @[]]
           (var irrefutable? false)
           (var i 0)
           (while (< i pair-count)
             (let [pattern (rest (* 2 i))
                   body (rest (+ (* 2 i) 1))]
               (when (irrefutable-match-pattern? pattern)
                 (set irrefutable? true))
               (def branch-env (merge-into @{} env))
               (bind-match-pattern branch-env pattern dispatch-type)
               (array/push branches [branch-env body])
               (++ i)))
           (check-branches saved-subst base-subst branches
                           (unless irrefutable? [env nil])
                           expected)))))

(set check-typecase
     (fn [env args expected]
       (if (= 0 (length args))
         (check-syn env nil expected)
         (let [val (args 0)
               clauses (array/slice args 1)
               n (length clauses)
               has-final? (= 1 (% n 2))
               pair-count (div n 2)
               saved-subst (copy-subst *infer-substitution*)]
           (infer-syn env val)
           (let [base-subst (copy-subst *infer-substitution*)
                 val-sym (when (symbol? val) val)
                 branches @[]]
             (var i 0)
             (while (< i pair-count)
               (let [tested (literal-type (clauses (* 2 i)))
                     body (clauses (+ (* 2 i) 1))
                     branch-env (merge-into @{} env)]
                 (when (and val-sym tested)
                   (put branch-env val-sym tested))
                 (array/push branches [branch-env body])
                 (++ i)))
               (check-branches saved-subst base-subst branches
                               [(merge-into @{} env)
                                (if has-final?
                                  (tuple (last clauses) val)
                                  nil)]
                               expected))))))

(defn infer-chk-form
  "Check a form against an expected type. Returns nil or an error string."
  [env form expected]
  (def prev *check-mode*)
  (set *check-mode* true)
  (array/clear *inference-errors*)
  (def result
    (try
      (let [structural (check-syn env form expected)
            reported  (if (> (length *inference-errors*) 0)
                        (string/join *inference-errors* "; ")
                        nil)]
        (cond
          (and structural reported) (string structural "; " reported)
          structural structural
          reported reported
          nil))
      ([e]
       (if (dynamic-type? expected)
         (string e)
         (string/format "type mismatch: expected %q, got: %s"
                        expected (string e))))))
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
  (let [env (fresh-arg-env arg-names arg-types)
        errors @[]
        body-type (try
                    (infer-seq env body)
                    ([e]
                     (array/push errors (string "inference error in " name ": " e))
                     :dynamic))
        resolved-args (map (fn [n] (default-to-dynamic (lookup-type env n))) arg-names)
        final-ret-type (if (and ret-declared (not (dynamic-type? ret-declared)))
                         ret-declared
                         (default-to-dynamic body-type))]
    (trace-print "  resolved args: %p -> ret: %p" resolved-args final-ret-type)
    [resolved-args final-ret-type errors]))
