# -*- mode: janet; -*-
# deft tests: deftrecord

(import ./helper :prefix "")
(import ../deft :prefix "")

(print "* deftrecord: basic construction")

(deftrecord :point
  (field x :number)
  (field y :number))

(def p (make-point 1 2))
(cassert "make-point constructs" (isa? p :point) true)
(cassert "point-x accessor" (point-x p) 1)
(cassert "point-y accessor" (point-y p) 2)

(print "\n* deftrecord: type checking")

(cassert "isa? point" (isa? p :point) true)
(cassert "isa? accepts table with fields" (isa? @{:x 1 :y 2} :point) true)
(cassert "isa? accepts struct with fields" (isa? {:x 1 :y 2} :point) true)
(cassert "isa? rejects number" (isa? 42 :point) false)
(cassert "isa? rejects table missing fields" (isa? @{:x 1} :point) false)

(print "\n* deftrecord: wrong field type")

(cassert-err "rejects string for :number" (make-point "bad" 2))
(cassert-err "rejects nil for :number" (make-point nil 2))

(print "\n* deftrecord: mutators")

(def p2 (make-point 10 20))
(cassert "point-x before" (point-x p2) 10)
(set-point-x p2 99)
(cassert "point-x after" (point-x p2) 99)
(cassert-err "mutator rejects wrong type" (set-point-x p2 "oops"))

(print "\n* deftrecord: optional fields")

(deftrecord :config
  (field name :string)
  (optional host :string)
  (optional port :number)
  (optional verbose :boolean))

(def c1 (make-config "db"))
(cassert "config name" (config-name c1) "db")
(cassert "optional host nil" (config-host c1) nil)
(cassert "optional port nil" (config-port c1) nil)

(def c2 (make-config "web" :host "localhost" :port 8080))
(cassert "optional host set" (config-host c2) "localhost")
(cassert "optional port set" (config-port c2) 8080)

(def c3 (make-config "cache" "redis" 6379))
(cassert "optional positional" (config-host c3) "redis")
(cassert "optional positional port" (config-port c3) 6379)

(print "\n* deftrecord: optional positional default nil")

(deftrecord :multi-opt
  (field id :number)
  (optional a :number)
  (optional b :number)
  (optional c :number))

(def mo0 (make-multi-opt 1))
(cassert "mo0 a nil" (multi-opt-a mo0) nil)
(cassert "mo0 b nil" (multi-opt-b mo0) nil)
(cassert "mo0 c nil" (multi-opt-c mo0) nil)

(def mo1 (make-multi-opt 2 10))
(cassert "mo1 a set" (multi-opt-a mo1) 10)
(cassert "mo1 b nil" (multi-opt-b mo1) nil)
(cassert "mo1 c nil" (multi-opt-c mo1) nil)

(def mo2 (make-multi-opt 3 10 20))
(cassert "mo2 a set" (multi-opt-a mo2) 10)
(cassert "mo2 b set" (multi-opt-b mo2) 20)
(cassert "mo2 c nil" (multi-opt-c mo2) nil)

(def mo3 (make-multi-opt 4 10 20 30))
(cassert "mo3 a set" (multi-opt-a mo3) 10)
(cassert "mo3 b set" (multi-opt-b mo3) 20)
(cassert "mo3 c set" (multi-opt-c mo3) 30)

(def mo4 (make-multi-opt 5 :b 22 :c 33))
(cassert "mo4 a nil via kw" (multi-opt-a mo4) nil)
(cassert "mo4 b set via kw" (multi-opt-b mo4) 22)
(cassert "mo4 c set via kw" (multi-opt-c mo4) 33)

(print "\n* deftrecord: guard")

(deftrecord :positive-pair
  (field a :number)
  (field b :number)
  (guard (fn [v] (and (> (v :a) 0) (> (v :b) 0)))))

(cassert "valid pair" (isa? (make-positive-pair 1 2) :positive-pair) true)
(cassert-err "guard rejects negative" (make-positive-pair -1 2))
(cassert-err "guard rejects zero" (make-positive-pair 0 0))

(print "\n* deftrecord: guard error message")

(deftrecord :timeframe
  (field start :number)
  (field end :number)
  (guard (fn [v] (> (get v :end) (get v :start)))))

(def timeframe-guard-err
  (try (make-timeframe 101 33)
       ([e] (not= nil (string/find "guard predicate failed" (string e))))))

(cassert "guard failure names guard predicate" timeframe-guard-err true)
(cassert "valid timeframe accepted" (isa? (make-timeframe 10 33) :timeframe) true)
(cassert "guard violation not isa?" (isa? {:start 9 :end 2} :timeframe) false)

(def timeframe-field-err
  (try (make-timeframe 101 "x")
       ([e] (not= nil (string/find "expected :timeframe" (string e))))))

(cassert "field failure names expected type" timeframe-field-err true)

(print "\n* deftrecord: nested records")

(deftrecord :edge
  (field from :dynamic)
  (field to :dynamic))

(deftrecord :graph
  (field nodes :array)
  (field edges :array))

(def g (make-graph @[1 2] @[(make-edge 1 2) (make-edge 2 3)]))
(cassert "graph-nodes" (= (tuple ;(graph-nodes g)) (tuple 1 2)) true)
(cassert "edge-from" (edge-from (first (graph-edges g))) 1)
(cassert "edge-to" (edge-to (first (graph-edges g))) 2)

(print "\n* deftrecord: pp handler")

(def default-pp (pp-str (make-point 3 4)))
(cassert "default pp renders full record" (= default-pp "point(x=3, y=4)") true)
(cassert "default pp shows field x" (string/find "x=3" default-pp) 6)
(cassert "default pp shows field y" (string/find "y=4" default-pp) 11)

(deftrecord :widget
  (field label :string)
  (print (fn [r] (string "WIDGET:" (get r :label)))))

(def custom-pp (pp-str (make-widget "gizmo")))
(cassert "custom printer is invoked" (= custom-pp "WIDGET:gizmo") true)

(print "\n* deftrecord: typed function with record arg")

(deftfn distance [p1 :point p2 :point] :number
  (let [dx (- (point-x p2) (point-x p1))
        dy (- (point-y p2) (point-y p1))]
    (math/sqrt (+ (* dx dx) (* dy dy)))))

(cassert "distance" (distance (make-point 0 0) (make-point 3 4)) 5)

(print "\n* deftrecord: compound field type")

(deftrecord :queue
  (field data (or :array :table))
  (field head :integer))

(def q1 (make-queue @[1 2 3] 0))
(cassert "queue with array" (isa? q1 :queue) true)
(cassert "queue data" (= (tuple ;(queue-data q1)) (tuple 1 2 3)) true)
(cassert "queue head" (queue-head q1) 0)

(def q2 (make-queue @{:a 1} 0))
(cassert "queue with table" (isa? q2 :queue) true)
(cassert "queue data table" (= (get (queue-data q2) :a) 1) true)

(cassert-err "queue rejects string" (make-queue "bad" 0))
(cassert-err "queue requires args" (make-queue))
(cassert-err "queue rejects nil data" (make-queue nil 0))

(deftrecord :opt-queue
  (optional data (or :array :table))
  (optional head :integer))

(def q3 (make-opt-queue))
(cassert "opt-queue empty" (isa? q3 :opt-queue) true)
(cassert "opt-queue data nil" (opt-queue-data q3) nil)

(def q4 (make-opt-queue @[4 5] 2))
(cassert "opt-queue with args" (= (tuple ;(opt-queue-data q4)) (tuple 4 5)) true)
(cassert "opt-queue head" (opt-queue-head q4) 2)

(print "\n* deftrecord: field and optional default values")

(deftrecord :person
  (field age :number)
  (field name :string "Unnamed")
  (optional nickname :string "anon")
  (optional tags :array @[]))

(def pe1 (make-person 30 "Al"))
(cassert "required field" (person-age pe1) 30)
(cassert "defaulted field supplied" (person-name pe1) "Al")
(cassert "optional defaulted from clause" (person-nickname pe1) "anon")
(cassert "optional defaulted array" (= (tuple ;(person-tags pe1)) (tuple)) true)

(def pe2 (make-person 30))
(cassert "required field present" (person-age pe2) 30)
(cassert "defaulted field not supplied" (person-name pe2) "Unnamed")
(cassert "defaulted optional not supplied" (person-nickname pe2) "anon")

(def pe3 (make-person 30 "Al" :nickname "Ally"))
(cassert "kw overrides defaulted optional" (person-nickname pe3) "Ally")

(def pe4 (make-person 30 "Al" "Ally" @[1 2]))
(cassert "positional overrides defaulted optional (nickname)" (person-nickname pe4) "Ally")
(cassert "positional overrides defaulted optional (tags)" (= (tuple ;(person-tags pe4)) (tuple 1 2)) true)

(cassert "defaulted record still isa?" (isa? pe2 :person) true)
(cassert-err "rejects wrong type for required field" (make-person "bad" 30))

(print "\n* deftrecord: docstring does not leak into constructor")

(deftrecord :anchored
  "A documented record with a prose docstring (longer than 3 chars)."
  (field x :number 0)
  (field y :number 0))

(def na (make-anchored 1 2))
(cassert "docstring does not shift positional args (x)" (anchored-x na) 1)
(cassert "docstring does not shift positional args (y)" (anchored-y na) 2)

(def nk (make-anchored :x 3 :y 4))
(cassert "docstring unaffected by keyword construction (x)" (anchored-x nk) 3)
(cassert "docstring unaffected by keyword construction (y)" (anchored-y nk) 4)

(deftrecord :curt
  "ab"
  (field p :number 0)
  (field q :number 0))

(def nc (make-curt 5 6))
(cassert "short docstring still maps positionally (p)" (curt-p nc) 5)
(cassert "short docstring still maps positionally (q)" (curt-q nc) 6)

(print "\n* deftrecord: keyword construction with required fields")

(deftrecord :pair
  (field a :number)
  (field b :number))

(def kp (make-pair :a 1 :b 2))
(cassert "full keyword construction" (tuple (pair-a kp) (pair-b kp)) (tuple 1 2))
(cassert "keyword constructed isa?" (isa? kp :pair) true)

(def kp2 (make-pair :b 2 :a 1))
(cassert "keyword construction any order" (tuple (pair-a kp2) (pair-b kp2)) (tuple 1 2))

(def mp (make-pair 1 :b 2))
(cassert "mixed positional + keyword" (tuple (pair-a mp) (pair-b mp)) (tuple 1 2))

(def pp (make-pair 1 2))
(cassert "positional construction" (tuple (pair-a pp) (pair-b pp)) (tuple 1 2))

(cassert-err "keyword construction missing field" (make-pair :a 1))
(cassert-err "keyword construction wrong type" (make-pair :a "x" :b 2))

(deftrecord :status-tag
  (field code :keyword)
  (field n :number))

(def st (make-status-tag :ready 3))
(cassert "keyword value passed positionally" (tuple (status-tag-code st) (status-tag-n st)) (tuple :ready 3))

(print "\n* deftrecord: mixed keyword construction with defaulted fields")

(deftrecord :bounded
  (field lo :number)
  (optional hi :number 10))

(def bo (make-bounded 1 :hi 20))
(cassert "required positional + defaulted keyword" (tuple (bounded-lo bo) (bounded-hi bo)) (tuple 1 20))

(def bo2 (make-bounded :lo 1 :hi 20))
(cassert "full keyword + defaulted" (tuple (bounded-lo bo2) (bounded-hi bo2)) (tuple 1 20))

(print-results)
