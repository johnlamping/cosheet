(ns cosheet.server.action-data-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.data :refer [diff]]
            [clojure.pprint :refer [pprint]]
            (cosheet [orderable :refer [split initial]]
                     [entity :refer [id->entity id->object to-tree content
                                     make-tree-object make-tree-element
                                     in-different-store
                                     make-reverse-item-id reverse-id?
                                     store-item-id]]
                      [store :refer [new-element-store ImmutableStore
                                     id->target id->source object-id?
                                     target-label->ids
                                     get-new-object-id]] 
                      [store-utils :refer [add-element add-object
                                           add-isolated-element
                                           add-object-type-object
                                           link-type-object]]
                      [query :refer [matching-elements]]
                      [debug :refer [simplify-for-print]]
                      [test-utils :refer [check any as-set]])
            (cosheet.server [action-data :refer :all]
                             [order-utils :refer [ordered-entities
                                                  order-recursively]]
                             [flavors :refer [semantic-to-tree
                                              semantic-elements
                                              mark-template-as-selector]]
                             [server-test-setup :refer [add-order-elements]]
                             [render-utils :refer [make-sequential-template]])
            ; :reload
            ))

(deftest run-action-data-getter-test
  (is (= (run-action-data-getter
          [(fn [spec cad action store extra]
             (is (= spec {:spec "spec" :template "template"}))
             (is (= cad {:value 2}))
             (is (= action :action))
             (is (= store :store))
             (is (= extra 1))
             {:value 3})
           1]
          {:spec "spec" :template "template"} {:value 2} :action :store)
         {:value 3 :template "template"}))
  (is (= (run-action-data-getter
          [(fn [spec cad action store]
             (is (= spec {:spec "spec"}))
             (is (= cad {:value 2  :store "foo"}))
             (is (= action :action))
             (is (= store "foo"))
             {:value 3})]
          {:spec "spec"} {:value 2 :store "foo"} :action :store)
         {:value 3}))
  ;; A getter that returns the inherited action data unchanged doesn't
  ;; get the template added.
  (is (= (run-action-data-getter
          [(fn [spec cad action store] cad)]
          {:spec "spec" :template "template"} {:value 2} :action :store)
         {:value 2})))

(def orderables (reduce (fn [os _] (vec (concat (pop os)
                                                (split (peek os) :after))))
                        [initial]
                        (range 4)))
(def o1 (nth orderables 0))
(def o2 (nth orderables 1))
(def o3 (nth orderables 2))
(def o4 (nth orderables 3))
(def age-label-object (link-type-object "age"))
(def joe-list `("Joe"
                (~o2 :order)
                ("male" (~o1 :order))
                (39 (~o3 :order)
                    (~age-label-object (~o3 :order))
                    ("doubtful" ("confidence" (~o4 :order))
                                (~o4 :order)) )
                ("married" (~o2 :order))
                (45 (~o4 :order)
                    (~age-label-object (~o4 :order)))))
(def jane-list (mark-template-as-selector
                `("Jane" (~o1 :order)
                  ("female" (~o2 :order))
                  (45 (~o3 :order)
                      (~age-label-object (~o3 :order))))))
(def dup-list `("dup" (~o1 :order)
                ("female" (~o2 :order))
                ("female" (~o3 :order))))
(def age-condition-list `(~'anything (~age-label-object)))
(def t1 (add-isolated-element (new-element-store) joe-list))
(def joe-id (second t1))
(def t2 (add-isolated-element (first t1) jane-list))
(def jane-id (second t2))
(def t3 (add-isolated-element (first t2) dup-list))
(def dup-id (second t3))
(def t4 (add-isolated-element (first t3) age-condition-list))
(def age-condition-id (second t4))
(def store (first t4))
(def joe (id->entity joe-id store))
(def joe-age (first (matching-elements 45 joe)))
(def joe-male (first (matching-elements "male" joe)))
(def joe-bogus-age (first (matching-elements 39 joe)))
(def joe-age-label (first (matching-elements `(~age-label-object) joe-age)))
(def jane (id->entity jane-id store))
(def jane-age (first (matching-elements 45 jane)))
(def jane-female (first (matching-elements "female" jane)))
(def jane-age-label (first (matching-elements `(~age-label-object) jane-age)))
(def dup (id->entity dup-id store))
(def dup-females (matching-elements "female" dup))
(def dup-female-1 (first dup-females))
(def dup-female-2 (second dup-females))

(deftest best-match-test
  (is (nil? (best-match 1 [])))
  (is (= (best-match 1 [1]) 1))
  (is (= (best-match '(nil 1) ['(1 1) '("" 1)])  '("" 1)))
  (is (= (best-match '(nil 1) ['(1 1) '(anything 1)])  '(anything 1)))
  (is (= (best-match '(nil 1) ['(1 1 2) '(1 1) '(1 1 1)])  '(1 1)))
  (is (= (best-match 1 ['(1 1 2) '(1 1) '(1 1 1)])  '(1 1))))

(deftest get-id-action-data-test
  (is (= (get-id-action-data
          {:relative-id joe-id} {:foo :bar} nil store :test-id)
         {:foo :bar
          :subject-ids [:test-id]})))

(deftest get-item-or-exemplar-action-data-test
  (is (= (get-item-or-exemplar-action-data
          {:relative-id joe-id} {:foo :bar} nil store)
         {:foo :bar
          :subject-ids [joe-id]}))
  (is (= (get-item-or-exemplar-action-data
          {:relative-id (:item-id joe-age)}
          {:subject-ids [joe-id] :past-subject-ids [["x"]]} nil store)
         {:subject-ids [(:item-id joe-age)]
          :past-subject-ids [[joe-id] ["x"]]}))
  (is (= (get-item-or-exemplar-action-data
          {:relative-id (:item-id jane-age)}
          {:subject-ids [joe-id jane-id]} nil store)
         {:subject-ids [(:item-id joe-age) (:item-id jane-age)]
          :past-subject-ids [[joe-id jane-id]]}))
  (is (= (get-item-or-exemplar-action-data
          {:relative-id (:item-id dup-female-2)}
          {:subject-ids [joe-id jane-id dup-id]} nil store)
         {:subject-ids [(:item-id jane-female) (:item-id dup-female-2)]})))

(defn get-order [id store]
  (let [elements (target-label->ids store id :order)]
    (id->source store (first elements))))

(deftest get-virtual-action-data-test
  (let [data (get-virtual-action-data
              {:template 'anything} {:subject-ids [joe-id]} :set-content store)]
    (is (check data {:subject-ids [(any)]
                     :past-subject-ids [[joe-id]]
                     :store (any #(satisfies? ImmutableStore %))}))
    (let [original-store store
          {:keys [subject-ids store]} data
          id (first subject-ids)]
      (is (= (id->target store id) joe-id))
      (is (= (:right (get-order id store))
             (:right (get-order joe-id original-store))))
      (is (= (semantic-to-tree (id->entity id store))
             '(nothing)))))
  ;; Try several initial targets, one a selector and one not, and a
  ;; vector as the template.
  (let [data (get-virtual-action-data
              {:template (make-sequential-template
                          'anything `(2 (~age-label-object)))}
              {:subject-ids [jane-id joe-id]} :set-content store)]
    (println jane-id joe-id)
    (is (check data {:subject-ids [(any) (any)]
                     :past-subject-ids [[(any) (any)] [jane-id joe-id]]
                     :store (any #(satisfies? ImmutableStore %))}))
    (let [original-store store
          {:keys [subject-ids store]} data
          [new-jane-id new-joe-id] subject-ids
          age-label-obj (in-different-store (content joe-age-label) store)]
      (is (=  (id->target store (id->target store new-joe-id)) joe-id))
      (is (check (semantic-to-tree (id->entity new-joe-id store))
                 `(2 (~age-label-obj))))
      (is (check (semantic-to-tree (id->entity
                                    (id->target store new-joe-id) store))
                 `(~'nothing (2 (~age-label-obj)))))
      (is (= (id->target store (id->target store new-jane-id)) jane-id))
      (is (check (semantic-to-tree (id->entity new-jane-id store))
                 `(2 (~age-label-obj))))
      (is (check (semantic-to-tree (id->entity
                                    (id->target store new-jane-id) store))
                 `(~'anything (2 (~age-label-obj)))))))
  ;; Try :incoming-subject-is :sibling
  (let [data (get-virtual-action-data
              {:template 'anything
               :incoming-subject-is :sibling
               :position :before}
              {:subject-ids [(:item-id joe-age)]} :set-content store)]
    (is (check data {:subject-ids [(any)]
                     :past-subject-ids [[(:item-id joe)]]
                     :store (any #(satisfies? ImmutableStore %))}))
    (let [original-store store
          {:keys [subject-ids store]} data
          id (first subject-ids)]
      (is (= (id->target store id) joe-id))
      (is (= (:left (get-order id store))
             (:left (get-order (:item-id joe-age) original-store))))
      (is (< (:right (get-order id store))
             (:right (get-order (:item-id joe-age) original-store))))
      (is (check (semantic-to-tree (id->entity id store))
                 '(nothing)))))
  ;; With :incoming-subject-is :sibling and a reversed subject id, the
  ;; new item's subject is the source of the subject's link.
  (let [[s0 object-id] (add-object store (make-tree-object ["x"]))
        [s holder-id] (add-element s0 joe-id
                                   `(~(id->object object-id s0) (~o3 :order)))
        data (get-virtual-action-data
              {:template 'anything :incoming-subject-is :sibling}
              {:subject-ids [(make-reverse-item-id holder-id)]}
              :set-content s)]
    (is (check data {:subject-ids [(any)]
                     :past-subject-ids [[object-id]]
                     :store (any #(satisfies? ImmutableStore %))}))
    (let [{:keys [subject-ids store]} data
          id (first subject-ids)]
      (is (= (id->target store id) object-id))
      (is (check (semantic-to-tree (id->entity id store))
                 '(nothing)))))
  ;; A reverse element template makes a link whose source is the
  ;; subject, which must be an object, and the new subject id is
  ;; reversed.
  (let [[s object-id] (add-object store (make-tree-object
                                         [`("x" (~o3 :order)) `(~o4 :order)]))
        data (get-virtual-action-data
              {:template (make-tree-element 'anything nil :reverse)}
              {:subject-ids [object-id]} :set-content s)]
    (is (check data {:subject-ids [(any)]
                     :past-subject-ids [[object-id]]
                     :store (any #(satisfies? ImmutableStore %))}))
    (let [{:keys [subject-ids store]} data
          id (first subject-ids)
          link-id (store-item-id id)]
      (is (reverse-id? id))
      (is (= (id->source store link-id) object-id))
      ;; The 'anything became 'nothing.
      (is (= (id->target store link-id) 'nothing))))
  ;; Try an adjacent query.
  (let [data (get-virtual-action-data
              {:template '(anything 2)
               :adjacent-query `(nil (~age-label-object))
               :position :before}
              {:subject-ids [jane-id joe-id]} :set-content store)]
    (is (check data {:subject-ids [(any) (any)]
                     :past-subject-ids [[jane-id joe-id]]
                     :store (any #(satisfies? ImmutableStore %))}))
    (let [original-store store
          {:keys [subject-ids store]} data
          [new-jane-id new-joe-id] subject-ids
          age-label-obj (in-different-store (content jane-age-label) store)]
      (is (= (id->target store new-joe-id) joe-id))
      (is (check (semantic-to-tree (id->entity new-joe-id store))
                 '(nothing 2)))
      (is (check (map semantic-to-tree
                      (semantic-elements
                       (order-recursively
                        (id->entity joe-id store))))
                 (as-set
                  `(("male")
                    ("married")
                    (~'nothing 2)
                    (39 (~age-label-obj) ("doubtful" "confidence"))
                    (45 (~age-label-obj))))))
      (is (= (id->target store new-jane-id) jane-id))
      (is (check (map semantic-to-tree
                      (ordered-entities
                       (semantic-elements
                        (id->entity jane-id store))))
                 (as-set `(("female") (~'anything 2) (45 (~age-label-obj))))))))
  ;; An action that doesn't apply to virtual items passes the
  ;; inherited action data through unchanged.
  (is (= (get-virtual-action-data
          {:template 'anything} {:subject-ids [joe-id]} :delete store)
         {:subject-ids [joe-id]})))

(deftest get-item-do-batch-edit-action-data-test
  (is (check (get-item-do-batch-edit-action-data
              {:target-item-id (:item-id joe-id)}
              {:query-ids []
               :stack-ids [jane-id]}
              nil store)
             {:query-ids []
              :stack-ids [jane-id]}))
  (is (check (get-item-do-batch-edit-action-data
              {:target-item-id joe-id}
              {:query-ids [jane-id]
               :stack-ids [joe-id]}
              nil store)
             {:query-ids [jane-id]
              :stack-ids [joe-id]
              :selected-index 0}))
  (is (check (get-item-do-batch-edit-action-data
              {:target-item-id joe-id}
              {:query-ids []
               :stack-ids [jane-id joe-id]}
              nil store)
             {:query-ids []
              :stack-ids [jane-id joe-id]
              :selected-index 1}))
  (is (check (get-item-do-batch-edit-action-data
              {:target-item-id (:item-id joe-age)}
              {:query-ids []
               :stack-ids [jane-id joe-id]}
              nil store)
             {:query-ids []
              :stack-ids [jane-id joe-id]
              :selected-index 1
              :selection-sequence [(:item-id joe-age)]}))
  (is (check (get-item-do-batch-edit-action-data
              {:target-item-id (:item-id joe-age)}
              {:query-ids []
               :stack-ids [jane-id joe-id]
               :selected-index 1}
              nil store)
             {:query-ids []
              :stack-ids [jane-id joe-id]
              :selected-index 1
              :selection-sequence [(:item-id joe-age)]}))
  (is (check (get-item-do-batch-edit-action-data
              {:relative-id (:item-id joe-age-label)}
              {:query-ids []
               :stack-ids [jane-id joe-id]
               :selected-index 1
               :selection-sequence [(:item-id joe-age)]}
              nil store)
             {:query-ids []
              :stack-ids [jane-id joe-id]
              :selected-index 1
              :selection-sequence [(:item-id joe-age)
                                   (:item-id joe-age-label)]})))

(deftest composed-get-action-data-test
  (is (= (composed-get-action-data
          {:spec "spec" :template "template"} {:value 2} :action :store
          (fn [spec cad action store]
            (is (= spec {:spec "spec" :template "template"}))
            (is (= cad {:value 2}))
            (is (= action :action))
            (is (= store :store))
            {:value 3})
          (fn [spec cad action store]
            (is (= spec {:spec "spec" :template "template"}))
            (is (= cad {:value 3 :template "template"}))
            (is (= action :action))
            (is (= store :store))
            {:value 4}))
         {:value 4 :template "template"})))

(deftest parallel-items-get-action-data-test
  (is (= (parallel-items-get-action-data
          {:parallel-ids [joe-id]}
          {} nil store get-item-or-exemplar-action-data)
         {:subject-ids [joe-id]}))
  (is (= (parallel-items-get-action-data
          {:parallel-ids [(:item-id joe-age)]}
          {:subject-ids [joe-id]} nil store 
          get-item-or-exemplar-action-data)
         {:subject-ids [(:item-id joe-age)]}))
  (is (check (parallel-items-get-action-data
              {:parallel-ids  [(:item-id jane-age)]}
              {:subject-ids [joe-id jane-id]} nil store
              get-item-or-exemplar-action-data) 
             {:subject-ids [(:item-id joe-age) (:item-id jane-age)]}))
  (is (check (parallel-items-get-action-data
              {:parallel-ids [(:item-id jane-age) (:item-id joe-male)]}
              {:subject-ids [joe-id jane-id]} nil store
              get-item-or-exemplar-action-data)
             {:subject-ids [(:item-id joe-age) (:item-id jane-age)
                           (:item-id joe-male)]})))

(deftest parallel-items-get-do-batch-edit-action-data-test
  (is (check (parallel-items-get-do-batch-edit-action-data
              {:target-item-id (:item-id joe-age)
               :parallel-ids [(:item-id joe-age-label)]}
              {:query-ids [jane-id]
               :stack-ids [joe-id]
               :selected-index 0
               :selection-sequence [(:item-id joe-age)]}
              nil store get-item-do-batch-edit-action-data)
             {:query-ids [jane-id]
              :stack-ids [joe-id]
              :selected-index 0
              :selection-sequence [(:item-id joe-age)
                                   (:item-id joe-age-label)]})))

