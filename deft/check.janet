# -*- mode: janet; -*-
# deft/check: static type checking via bidirectional inference

(use ./core)
(use ./inference)
(use ./wolves)

(defn- check-form-types
  ```Check a single form using bidirectional inference.
Returns a list of error strings.
```
  [form]
  (let [errors @[]]
    (when (and (tuple? form) (symbol? (first form)))
      (def name (get form 1))
      (def off (if (string? (get form 2)) 3 2))
      (def args (get form off))
      (when (and name args (or (tuple? args) (array? args)))
        (let [parsed (parse-flex-args args)
              pos (get parsed 0)
              pos-T (get parsed 1)
              opt (get parsed 3)
              opt-T (get parsed 4)
              rest (get parsed 5)
              rest-name (when (and rest (rest 0) (not= :ignore (rest 0)))
                          (rest 0))
              rest-T (when rest (rest 1))
              body-start (+ off 1)
              candidate (get form body-start)
              has-ret? (and candidate (type-spec? candidate))
              ret (if has-ret? candidate :dynamic)
              body (array/slice form
                                (if has-ret? (+ body-start 1) body-start))
              names (array/concat (array/slice pos)
                                  (array/slice opt)
                                  (if rest-name @[rest-name] @[]))
              types (array/concat (array/slice pos-T)
                                  (array/slice opt-T)
                                  (if rest-name
                                    @[(tuple :array (or rest-T :dynamic))]
                                    @[]))]
          (reset-inference!)
          (let [env (fresh-arg-env names types)
                n-body (length body)]
            (if (= 0 n-body)
              (let [chk (infer-chk-form env nil ret)]
                (when chk
                  (array/push errors (string name ": " chk))))
              (each i (range n-body)
                (let [expected (if (= i (- n-body 1)) ret :any)
                      chk (infer-chk-form env (body i) expected)]
                  (when chk
                    (array/push errors (string name ": " chk)))))))
          errors)))))


(defmacro deftcheck
  "Ahead-of-time static analysis pass."
  [& forms]
  (let [errors @[]]
    (each f forms
      (each e (check-form-types f) (array/push errors e)))
    (if (> (length errors) 0)
      (do
        (eprintf "deftcheck: %d type error(s)" (length errors))
        (each e errors (eprintf "  %s" e))
        nil)
      (apply tuple 'do forms))))


(defn check-form
  "Runtime function to check a single deft form."
  [form]
  (check-form-types form))
