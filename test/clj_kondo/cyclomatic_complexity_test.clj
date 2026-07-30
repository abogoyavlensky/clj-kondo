(ns clj-kondo.cyclomatic-complexity-test
  (:require
   [clj-kondo.test-utils :refer [assert-submaps2 lint!]]
   [clojure.test :refer [deftest is testing]]))

(def config {:linters {:cyclomatic-complexity {:level :warning :max-complexity 1}}})

(defn- config-max
  "Config with the given `:max-complexity`."
  [n]
  {:linters {:cyclomatic-complexity {:level :warning :max-complexity n}}})

(deftest if-and-when-test
  (assert-submaps2
   '({:file "<stdin>"
      :row 1
      :col 1
      :level :warning
      :message "Cyclomatic complexity is 3, exceeds max of 1."})
   (lint! "(defn f [x] (if x 1 2) (when x 3))" config)))

(deftest strict-greater-than-test
  (testing "a score equal to :max-complexity does not warn"
    (is (empty? (lint! "(defn f [x] (if x 1 2))" (config-max 2))))))

(deftest off-by-default-test
  (is (empty? (lint! "(defn f [x] (if x 1 2) (when x 3))" {}))))

(defn- score-2-finding
  "The finding a fn scoring exactly 2 produces under `config` (max 1)."
  [row col]
  {:file "<stdin>" :row row :col col :level :warning
   :message "Cyclomatic complexity is 2, exceeds max of 1."})

(deftest if-not-test
  (assert-submaps2
   [(score-2-finding 1 1)]
   (lint! "(defn f [x] (if-not x 1 2))" config)))

(deftest conditional-let-test
  (doseq [form '["(defn f [x] (if-let [y x] y 2))"
                 "(defn f [x] (if-some [y x] y 2))"
                 "(defn f [x] (when-let [y x] y))"
                 "(defn f [x] (when-some [y x] y))"
                 "(defn f [x] (when-first [y x] y))"]]
    (testing form
      (assert-submaps2 [(score-2-finding 1 1)] (lint! form config)))))

(deftest when-not-test
  (assert-submaps2
   [(score-2-finding 1 1)]
   (lint! "(defn f [x] (when-not x 1))" config)))

(defn- score-finding
  "The finding a fn scoring `score` produces under `(config-max max)`."
  [score max]
  {:file "<stdin>" :row 1 :col 1 :level :warning
   :message (str "Cyclomatic complexity is " score ", exceeds max of " max ".")})

(deftest cond-test
  (testing ":else is free"
    (assert-submaps2
     [(score-finding 4 1)]
     (lint! "(defn f [x] (cond (= 1 x) :a (= 2 x) :b (= 3 x) :c :else :d))" config)))
  (testing "a trailing true test is free too"
    (assert-submaps2
     [(score-finding 4 1)]
     (lint! "(defn f [x] (cond (= 1 x) :a (= 2 x) :b (= 3 x) :c true :d))"
            (assoc-in config [:linters :cond-else :level] :off))))
  (testing "without a default every pair counts"
    (assert-submaps2
     [(score-finding 4 1)]
     (lint! "(defn f [x] (cond (= 1 x) :a (= 2 x) :b (= 3 x) :c))" config))))

(deftest and-or-test
  (assert-submaps2
   [(score-finding 3 1)]
   (lint! "(defn f [a b c] (and a b c))" config))
  (assert-submaps2
   [(score-finding 2 1)]
   (lint! "(defn f [x y] (or x y))" config))
  (testing "a single operand is not a decision point"
    (assert-submaps2
     [(score-finding 2 1)]
     (lint! "(defn f [x] (and (if x 1 2)))"
            (assoc-in config [:linters :single-logical-operand :level] :off)))))

(deftest condp-test
  (testing "plain clauses, trailing default free"
    (assert-submaps2
     [(score-finding 3 1)]
     (lint! "(defn f [x] (condp = x 1 :a 2 :b :default))" config)))
  (testing ":>> ternary clauses count once each"
    (assert-submaps2
     [(score-finding 3 1)]
     (lint! "(defn f [x] (condp some x [1] :>> inc [2] :>> dec :default))" config))))

(deftest case-test
  (testing "two clauses plus a default"
    (assert-submaps2
     [(score-finding 3 1)]
     (lint! "(defn f [x] (case x :a 1 :b 2 3))" config)))
  (testing "a grouped list constant counts once"
    (assert-submaps2
     [(score-finding 2 1)]
     (lint! "(defn f [x] (case x (:a :b) 1 :other))" config))))

(deftest catch-test
  (testing "one increment per catch clause, finally is free"
    (assert-submaps2
     [(score-finding 3 1)]
     (lint! "(defn f [] (try 1 (catch Exception _ 2) (catch Throwable _ 3) (finally 4)))"
            config))))

(deftest cond->-test
  (testing "one increment per test/step pair, expansion ifs not recounted"
    (assert-submaps2
     [(score-finding 3 1)]
     (lint! "(defn f [x y] (cond-> x (pos? y) inc (neg? y) dec))" config))))

(deftest some->-test
  (testing "one increment per threaded step, expansion when not recounted"
    (assert-submaps2
     [(score-finding 3 1)]
     (lint! "(defn f [x] (some-> x :a :b))" config))))

(deftest generated-logical-forms-not-counted-test
  (testing "macro expansions clj-kondo generates are not decision points"
    (is (empty?
         (lint! "(require '[clojure.template :refer [do-template]])
                 (defn f [x] (do-template [y] (and x y) 1 2))"
                (config-max 1))))))

(deftest loops-are-not-decision-points-test
  (testing "loop exits are explicit conditionals, the loop form itself is free"
    (doseq [form '["(defn f [xs] (loop [ys xs] (recur ys)))"
                   "(defn f [xs] (doseq [x xs] (prn x)))"
                   "(defn f [xs] (for [x xs] x))"
                   "(defn f [] (dotimes [i 10] (prn i)))"]]
      (testing form
        (is (empty? (lint! form (config-max 1))))))))

(deftest multi-arity-test
  (testing "only the complex arity reports, at its own position"
    (assert-submaps2
     '({:file "<stdin>"
        :row 1
        :col 17
        :level :warning
        :message "Cyclomatic complexity is 3, exceeds max of 1."})
     (lint! "(defn f ([x] x) ([x y] (if x 1 2) (when y 3)))" config))))

(deftest nested-fn-scoping-test
  (testing "an inner fn is scored on its own and does not inflate the outer fn"
    (assert-submaps2
     '({:file "<stdin>"
        :row 1
        :col 23
        :level :warning
        :message "Cyclomatic complexity is 3, exceeds max of 1."})
     (lint! "(defn outer [xs] (map (fn [y] (if y 1 2) (when y 3)) xs))" config))))

(deftest fn-flavors-test
  (testing "fn literals, letfn and defmethod bodies each report"
    (assert-submaps2
     [(score-2-finding 1 19)]
     (lint! "(defn f [xs] (map #(if % 1 2) xs))" config))
    (is (seq (lint! "(defn f [] (letfn [(g [x] (if x 1 2) (when x 3))] (g 1)))" config)))
    (is (seq (lint! "(defmulti f identity)
                     (defmethod f :a [x] (if x 1 2) (when x 3))"
                    config)))))

(deftest pre-post-test
  (testing "conditionals in :pre/:post maps count"
    (assert-submaps2
     [(score-2-finding 1 1)]
     (lint! "(defn f [x] {:pre [(if x true false)]} x)" config))))

(deftest suppression-test
  (testing "an ignore marker before the defn silences the finding"
    (is (empty?
         (lint! "#_{:clj-kondo/ignore [:cyclomatic-complexity]}
                 (defn f [x] (if x 1 2) (when x 3))"
                config)))))

(deftest poc-case-test
  (testing "issue #2809: base 1 + 3 non-else cond tests + 1 if"
    (assert-submaps2
     '({:file "<stdin>"
        :row 1
        :col 1
        :level :warning
        :message "Cyclomatic complexity is 5, exceeds max of 3."})
     (lint! "(defn process [x]
               (cond
                 (nil? x) nil
                 (neg? x) (if (even? x) :neg-even :neg-odd)
                 (pos? x) :positive
                 :else :zero))"
            (config-max 3)))))

(deftest lint-as-test
  (testing "a macro mapped to a branching core form contributes its decisions"
    (assert-submaps2
     '({:file "<stdin>"
        :row 2
        :col 1
        :level :warning
        :message "Cyclomatic complexity is 3, exceeds max of 1."})
     (lint! "(require '[some.ns :refer [my-if]])
(defn f [x] (my-if x 1 2) (my-if x 3 4))"
            (assoc config :lint-as '{some.ns/my-if clojure.core/if})))))

(deftest nested-fn-with-linter-off-test
  (testing "a nested fn whose config turns the linter off does not add to the
            enclosing fn's score"
    (is (empty?
         (lint! "(defn outer [x] (map (fn [y] (if y 1 2)) x))"
                (assoc (config-max 1)
                       :config-in-call
                       '{clojure.core/map
                         {:linters {:cyclomatic-complexity {:level :off}}}}))))))
