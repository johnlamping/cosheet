(ns cosheet.server.hierarchy-test
  (:require [clojure.test :refer [deftest is assert-expr do-report]]
            [clojure.data :refer [diff]]
            [clojure.pprint :refer [pprint]]
            (cosheet [utils :refer [multiset-diff]]
                      entity-impl
                      [test-utils :refer [check]])
            (cosheet.server [hierarchy :refer :all :as hierarchy]
                            [flavors :refer [forward-selector-mark]])
             ; :reload
            ))

(deftest append-to-hierarchy-test
  ;; Append to empty.
  (is (check (append-to-hierarchy [] :i {:a 1} {})
             [{::hierarchy/hierarchy-node true
               :leaves [:i]
               :properties {:a 1}
               :cumulative-properties {:a 1}}]))
  ;; Identical properties.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :leaves [:i]
                                    :properties {:a 1}
                                    :cumulative-properties {:a 1}}]
                                  :j {:a 1} {})
             [{::hierarchy/hierarchy-node true
               :leaves [:i :j]
               :properties {:a 1}
               :cumulative-properties {:a 1}}]))
  ;; Completely different properties.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :properties {:a 1}
                                    :cumulative-properties {:a 1}
                                    :leaves [:i]}]
                                  :j {:b 1} {})
             [{::hierarchy/hierarchy-node true
               :properties {:a 1}
               :cumulative-properties {:a 1}
               :leaves [:i]}
              {::hierarchy/hierarchy-node true
               :properties {:b 1}
               :cumulative-properties {:b 1}
               :leaves [:j]}]))
  ;; New element has added group.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :leaves [:i]
                                    :properties {:a 1}
                                    :cumulative-properties {:a 1}}]
                                  :j {:a 1 :b 1} {})
             [{::hierarchy/hierarchy-node true
               :leaves [:i]
               :properties {:a 1}
               :cumulative-properties {:a 1}
               :child-nodes [{::hierarchy/hierarchy-node true
                              :properties {:b 1}
                              :cumulative-properties {:a 1 :b 1}
                              :leaves [:j]}]}]))
  ;; New element has fewer properties.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :properties {:a 1 :b 1}
                                    :cumulative-properties {:a 1 :b 1}
                                    :leaves [:i]}]
                                  :j {:a 1} {})
             [{::hierarchy/hierarchy-node true
               :properties {:a 1}
               :cumulative-properties {:a 1}
               :leaves []
               :child-nodes [{::hierarchy/hierarchy-node true
                              :properties {:b 1}
                              :cumulative-properties {:a 1 :b 1}
                              :leaves [:i]}
                             {::hierarchy/hierarchy-node true
                              :properties {}
                              :cumulative-properties {:a 1}
                              :leaves [:j]}]}]))
  ;; Old and new have some in common.

  (is (check
       (append-to-hierarchy [{::hierarchy/hierarchy-node true
                              :properties {:a 1 :b 1}
                              :cumulative-properties {:a 1 :b 1 :d 2}
                              :leaves [:i]}]
                            :j {:a 1 :c 1} {:d 2})
       [{::hierarchy/hierarchy-node true
         :properties {:a 1}
         :cumulative-properties {:a 1 :d 2}
         :leaves []
         :child-nodes [{::hierarchy/hierarchy-node true
                        :properties {:b 1}
                        :cumulative-properties {:a 1 :b 1 :d 2}
                        :leaves [:i]}
                       {::hierarchy/hierarchy-node true
                        :properties {:c 1}
                        :cumulative-properties {:a 1 :c 1 :d 2}
                        :leaves [:j]}]}]))
  ;; Must add to child of last element.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :properties {:a 1}
                                    :cumulative-properties {:a 1}
                                    :leaves [:i]
                                    :child-nodes [{::hierarchy/hierarchy-node true
                                                   :properties {:b 1}
                                                   :cumulative-properties {:a 1
                                                                           :b 1}
                                                   :leaves [:j]}]}]
                                  :k {:a 1 :b 1 :c 1} {})
             [{::hierarchy/hierarchy-node true
               :properties {:a 1}
               :cumulative-properties {:a 1}
               :leaves [:i]
               :child-nodes [{::hierarchy/hierarchy-node true
                              :properties {:b 1}
                              :cumulative-properties {:a 1 :b 1}
                              :leaves [:j]
                              :child-nodes [{::hierarchy/hierarchy-node true
                                             :properties {:c 1}
                                             :cumulative-properties {:a 1 :b 1
                                                                     :c 1}
                                             :leaves [:k]}]}]}]))
  ;; Must close off child of last element.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :properties {:a 1}
                                    :cumulative-properties {:a 1}
                                    :leaves [:i]
                                    :child-nodes [{::hierarchy/hierarchy-node true
                                                   :properties {:b 1}
                                                   :cumulative-properties {:a 1
                                                                           :b 1}
                                                   :leaves [:j]}]}]
                                  :k {:a 1} {})
             [{::hierarchy/hierarchy-node true
               :properties {:a 1}
               :cumulative-properties {:a 1}
               :leaves [:i]
               :child-nodes [{::hierarchy/hierarchy-node true
                              :properties {:b 1}
                              :cumulative-properties {:a 1 :b 1}
                              :leaves [:j]}
                             {::hierarchy/hierarchy-node true
                              :properties {}
                              :cumulative-properties {:a 1}
                              :leaves [:k]}]}]))
  ;; Partial sharing with last element that has children.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :properties {:a 1 :b 1}
                                    :cumulative-properties {:a 1 :b 1}
                                    :leaves [:i]
                                    :child-nodes [{:properties {:c 1}
                                                   :cumulative-properties
                                                   {:a 1 :b 1 :c 1}
                                                   :leaves [:j]}]}]
                                  :k {:a 1 :c 1} {})
             [{::hierarchy/hierarchy-node true
               :properties {:a 1}
               :cumulative-properties {:a 1}
               :leaves []
               :child-nodes [{::hierarchy/hierarchy-node true
                              :properties {:b 1}
                              :cumulative-properties {:a 1 :b 1}
                              :leaves [:i]
                              :child-nodes [{:properties {:c 1}
                                             :cumulative-properties {:a 1 :b 1
                                                                     :c 1}
                                             :leaves [:j]}]}
                             {::hierarchy/hierarchy-node true
                              :properties {:c 1}
                              :cumulative-properties {:a 1 :c 1}
                              :leaves [:k]}]}]))
  ;; Append two empty properties.
  (is (check
       (append-to-hierarchy [{::hierarchy/hierarchy-node true
                              :properties {}
                              :cumulative-properties {}
                              :leaves [:i]}]
                            :j {} {})
       [{::hierarchy/hierarchy-node true
         :cumulative-properties {}
         :properties {}
         :leaves [:i]}
        {::hierarchy/hierarchy-node true
         :properties {}
         :cumulative-properties {}
         :leaves [:j]}]))
  ;; Append empty group after empty group while nested.
  (is (check
       (append-to-hierarchy [{::hierarchy/hierarchy-node true
                              :properties {:a 1 :b 1}
                              :cumulative-properties {:a 1 :b 1}
                              :leaves [:i]
                              :child-nodes [{::hierarchy/hierarchy-node true
                                             :properties {:c 1}
                                             :cumulative-properties
                                             {:a 1 :b 1 :c 1}
                                             :leaves [:j]}
                                            {::hierarchy/hierarchy-node true
                                             :properties {}
                                             :cumulative-properties {:a 1 :b 1}
                                             :leaves [:k]}]}]
                            :l {:a 1 :b 1} {})
       [{::hierarchy/hierarchy-node true
         :properties {:a 1 :b 1}
         :cumulative-properties {:a 1 :b 1}
         :leaves [:i]
         :child-nodes [{::hierarchy/hierarchy-node true
                        :properties {:c 1}
                        :cumulative-properties {:a 1 :b 1 :c 1}
                        :leaves [:j]}
                       {::hierarchy/hierarchy-node true
                        :properties {}
                        :cumulative-properties {:a 1 :b 1}
                        :leaves [:k :l]}]}]))
  ;; Append non-empty group after empty group.
  (is (check (append-to-hierarchy [{::hierarchy/hierarchy-node true
                                    :properties {:a 1 :b 1}
                                    :cumulative-properties {:a 1 :b 1}
                                    :leaves [:i]
                                    :child-nodes [{::hierarchy/hierarchy-node true
                                                   :properties {:c 1}
                                                   :cumulative-properties
                                                   {:a 1 :b 1 :c 1}
                                                   :leaves [:j]}
                                                  {::hierarchy/hierarchy-node true
                                                   :properties {}
                                                   :cumulative-properties
                                                   {:a 1 :b 1}
                                                   :leaves [:k]}]}]
                                  :l {:a 1 :b 1 :c 1} {})
             [{::hierarchy/hierarchy-node true
               :properties {:a 1 :b 1}
               :cumulative-properties {:a 1 :b 1}
               :leaves [:i]
               :child-nodes [{::hierarchy/hierarchy-node true
                              :properties {:c 1}
                              :cumulative-properties {:a 1 :b 1 :c 1}
                              :leaves [:j]}
                             {::hierarchy/hierarchy-node true
                              :properties {}
                              :cumulative-properties {:a 1 :b 1}
                              :leaves [:k]}
                             {::hierarchy/hierarchy-node true
                              :properties {:c 1}
                              :cumulative-properties {:a 1 :b 1 :c 1}
                              :leaves [:l]}]
               }])))

(deftest replace-hierarchy-leaves-by-nodes-test
  (let [hierarchy
        [{::hierarchy/hierarchy-node true
          :properties {:a 1 :b 1}
          :cumulative-properties {:a 1 :b 1}
          :leaves [:i]
          :child-nodes [;; Only one leaf, and no children
                        {::hierarchy/hierarchy-node true
                         :properties {:c 1}
                         :cumulative-properties {:a 1 :b 1 :c 1}
                         :leaves [:j]}
                        ;; Children with no properties
                        {::hierarchy/hierarchy-node true
                         :properties {:d 1}
                         :cumulative-properties {:a 1 :b 1 :d 1}
                         :leaves [:k]
                         :child-nodes [{::hierarchy/hierarchy-node true
                                        :properties {:e 1}
                                        :cumulative-properties {:a 1 :b 1
                                                                :d 1 :e 1}
                                        :leaves [:j]}
                                       {::hierarchy/hierarchy-node true
                                        :properties {}
                                        :cumulative-properties {:a 1 :b 1 :d 1}
                                        :leaves [:l :m]}]}
                        ;; A child with no leaves.
                        {::hierarchy/hierarchy-node true
                         :properties {:e 1}
                         :cumulative-properties {:a 1 :b 1 :e 1}
                         :child-nodes [{::hierarchy/hierarchy-node true
                                        :properties {:f 1}
                                        :cumulative-properties {:a 1 :b 1
                                                                :d 1 :f 1}
                                        :leaves [:n]}
                                       {::hierarchy/hierarchy-node true
                                        :properties {:g 1}
                                        :cumulative-properties {:a 1 :b 1
                                                                :d 1 :g 1}
                                        :leaves [:q :r]}]}]}]]
    (is (check
         (replace-hierarchy-leaves-by-nodes hierarchy)
         [{::hierarchy/hierarchy-node true
           :properties {:a 1 :b 1}
           :cumulative-properties {:a 1 :b 1}
           :child-nodes [{::hierarchy/hierarchy-node true
                          :leaves [:i]
                          :cumulative-properties {:a 1 :b 1}}
                         {::hierarchy/hierarchy-node true
                          :properties {:c 1}
                          :cumulative-properties {:a 1 :b 1 :c 1}
                          :leaves [:j]}
                         {::hierarchy/hierarchy-node true
                          :properties {:d 1}
                          :cumulative-properties {:a 1 :b 1 :d 1}
                          :child-nodes
                          [{::hierarchy/hierarchy-node true
                            :leaves [:k]
                            :cumulative-properties {:a 1 :b 1 :d 1}}
                           {::hierarchy/hierarchy-node true
                            :properties {:e 1}
                            :cumulative-properties {:a 1 :b 1 :d 1 :e 1}
                            :leaves [:j]}
                           {::hierarchy/hierarchy-node true
                            :leaves [:l]
                            :cumulative-properties {:a 1 :b 1 :d 1}}
                           {::hierarchy/hierarchy-node true
                            :leaves [:m]
                            :cumulative-properties {:a 1 :b 1 :d 1}}]}
                         {::hierarchy/hierarchy-node true
                          :properties {:e 1}
                          :cumulative-properties {:a 1 :b 1 :e 1}
                          :child-nodes
                          [{::hierarchy/hierarchy-node true
                            :properties {:f 1}
                            :cumulative-properties {:a 1 :b 1 :d 1 :f 1}
                            :leaves [:n]}
                           {::hierarchy/hierarchy-node true
                            :properties {:g 1}
                            :cumulative-properties {:a 1 :b 1 :d 1 :g 1}
                            :child-nodes
                            [{::hierarchy/hierarchy-node true
                              :leaves [:q]
                              :cumulative-properties {:a 1 :b 1 :d 1 :g 1}}
                             {::hierarchy/hierarchy-node true
                              :leaves [:r]
                              :cumulative-properties {:a 1 :b 1 :d 1 :g 1}}
                             ]}]}]}]))))

(deftest hierarchy-node-logical-leaves-test
  (is (check (set (hierarchy-node-logical-leaves
                   {::hierarchy/hierarchy-node true
                    :properties {:a 1}
                    :leaves [:i]
                    :child-nodes [{::hierarchy/hierarchy-node true
                                   :properties {:b 1}
                                   :leaves [:j]}
                                  {::hierarchy/hierarchy-node true
                                   :properties {}
                                   :leaves [:k]}]}))
             #{:i :k})))

(deftest hierarchy-node-descendants-test
  (is (check (set (hierarchy-node-descendants
                   {::hierarchy/hierarchy-node true
                    :properties {:a 1}
                    :leaves [:i]
                    :child-nodes [{::hierarchy/hierarchy-node true
                                   :properties {:b 1}
                                   :leaves [:j]}]}))
             #{:i :j}))
  (is (check (hierarchy-node-descendants :foo)
             [:foo])))

(deftest hierarchy-node-next-level-test
  (is (check (hierarchy-node-next-level
              {::hierarchy/hierarchy-node true
               :properties {:a 1 :b 1}
               :leaves [:i]
               :child-nodes [{::hierarchy/hierarchy-node true
                              :properties {:c 1}
                              :leaves [:j :k]}
                             {::hierarchy/hierarchy-node true
                              :properties {}
                              :leaves [:l :m ]}]})
             [:i
              {::hierarchy/hierarchy-node true :properties {:c 1} :leaves [:j :k]}
              :l :m]))
  (is (check (hierarchy-node-next-level :foo)
             [:foo])))

(def jane-list `("Jane" (1 :order) "plain" "plain"))
(def joe-list `("Joe"
               (2 :order)
               ("male" (1 :order))
               ("married" (2 :order))
               (39 (3 :order)
                   ("age" :tag)
                   ("doubtful" "confidence"))
               (45 (4 :order)
                   ("age" :tag))))

(deftest hierarchy-by-canonical-info-test
  (is (check
       (hierarchy-by-canonical-info
        [{:property-elements [:a] :entity `(:i (1 :order))}
         {:property-elements [:a :b] :entity `(:j (2 :order))}
         {:property-elements [:a :c] :entity `(:k (3 :order))}])
       [{::hierarchy/hierarchy-node true
         :properties {:a 1}
         :cumulative-properties {:a 1}
         :example-elements [:a]
         :leaves [{:property-elements [:a]
                    :entity `(:i (1 :order))}]
         :child-nodes [{::hierarchy/hierarchy-node true
                        :properties {:b 1}
                        :cumulative-properties {:b 1 :a 1}
                        :example-elements [:b]
                        :leaves [{:property-elements [:a :b]
                                   :entity `(:j (2 :order))}]}
                       {::hierarchy/hierarchy-node true
                        :properties {:c 1}
                        :cumulative-properties {:c 1 :a 1}
                        :example-elements [:c]
                        :leaves [{:property-elements [:a :c]
                                   :entity `(:k (3 :order))}]}]}])))

(deftest hierarchy-node-example-elements-test
  ;; A leaf with duplicate properties gives a different element to
  ;; each node that takes one of them.
  (let [a1 '(:a (:x))
        a2 '(:a (:y))
        [outer] (hierarchy-by-canonical-info
                 [{:property-elements [a1 a2] :entity :i}
                  {:property-elements ['(:a (:z))] :entity :j}])
        inner (first (:child-nodes outer))]
    (is (= (:properties inner) {:a 1}))
    (is (= (count (hierarchy-node-example-elements outer)) 1))
    (is (= (count (hierarchy-node-example-elements inner)) 1))
    (is (check (set (concat (hierarchy-node-example-elements outer)
                            (hierarchy-node-example-elements inner)))
               #{a1 a2}))))

(deftest hierarchy-node-descendant-cover-test
  ;; The leaf items are marked as selectors, since the cover turns
  ;; them into queries.
  (let [h {::hierarchy/hierarchy-node true
           :properties {:a 1}
           :leaves [{:entity `(:j :a ~forward-selector-mark)}]
           :child-nodes [{::hierarchy/hierarchy-node true
                          :properties {:b 1}
                          :leaves [{:entity `(:j :a :b ~forward-selector-mark)}]
                          :child-nodes [{::hierarchy/hierarchy-node true
                                         :properties {:c 1}
                                         :leaves
                                         [{:entity `(:j :a :b :c
                                                   ~forward-selector-mark)}
                                          {:entity `(:jj :a :b :c
                                                   ~forward-selector-mark)}]}]}
                         {::hierarchy/hierarchy-node true
                          :properties {}
                          :leaves [{:entity `(:k :a
                                              ~forward-selector-mark)}]}]}]
    (is (check (set (hierarchy-node-descendant-cover h))
               #{{:entity `(:j :a ~forward-selector-mark)}
                 ;; Not {:entity `(:j :a :b ~forward-selector-mark)}
                 ;; or {:entity `(:j :a :b :c ~forward-selector-mark)}
                 {:entity `(:jj :a :b :c ~forward-selector-mark)}
                 {:entity `(:k :a ~forward-selector-mark)}}))
    (is (check (set (hierarchy-node-non-immediate-descendant-cover h))
               #{{:entity `(:j :a :b ~forward-selector-mark)}
                 ;; Not {:entity `(:j :a :b :c ~forward-selector-mark)}
                 {:entity `(:jj :a :b :c ~forward-selector-mark)}}))))
