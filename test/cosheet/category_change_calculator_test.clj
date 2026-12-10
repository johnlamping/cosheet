(ns cosheet.category-change-calculator-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.pprint :refer [pprint]]
            (cosheet [task-queue :refer [make-priority-task-queue]]
                      [reporter  :refer [make-reporter
                                         reporter-value-or-invalid reporter-data
                                         set-value! change-value! reporter-valid?]]
                      [calculator :refer [make-calculator-data
                                          compute request unrequest]]
                      [utils :refer :all]
                      [category-change-calculator :refer :all]
                      [test-utils :refer [check any]])
            ; :reload
            ))

(deftest category-change-calculator-test
  (let [cd (make-calculator-data (make-priority-task-queue 0))
        r (make-reporter :name :r :value 1)
        r1 (category-change-R [1 2] r)]
    (request r1 cd)
    (compute cd)
    (is (= (:value-source (reporter-data r1)) r))
    (is (= (reporter-value-or-invalid r1) 1))
    ;; Check that we see an unmarked change
    (set-value! r 2)
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 2))
    ;; Check that we don't see a change whose categories we don't care about.
    (change-value! r (fn [v] [3 :change [3]]))
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 2))
    ;; Check that we do see a change whose categories we do care about.
    (change-value! r (fn [v] [1 :change [3 1]]))
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 1))
    (unrequest r1)
    (is (not (reporter-valid? r1)))))

(deftest category-change-calculator-categories-fn-test
  ;; The categories of interest are given by the value itself.
  (let [cd (make-calculator-data (make-priority-task-queue 0))
        r (make-reporter :name :r :value 1)
        r1 (category-change-R (fn [value] [value]) r)]
    (request r1 cd)
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 1))
    (is (= (:categories (reporter-data r1)) #{1}))
    ;; A change in a category we don't care about is not seen.
    (change-value! r (fn [v] [2 :change [3]]))
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 1))
    ;; A change in a category we do care about is seen, and the
    ;; categories follow the new value.
    (change-value! r (fn [v] [3 :change [1]]))
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 3))
    (is (= (:categories (reporter-data r1)) #{3}))
    ;; The old category is no longer of interest.
    (change-value! r (fn [v] [4 :change [1]]))
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 3))
    ;; The new one is.
    (change-value! r (fn [v] [5 :change [3]]))
    (compute cd)
    (is (= (reporter-value-or-invalid r1) 5))
    (is (= (:categories (reporter-data r1)) #{5}))
    (unrequest r1)
    (is (not (reporter-valid? r1)))))
