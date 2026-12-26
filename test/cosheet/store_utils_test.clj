(ns cosheet.store-utils-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.data :refer [diff]]
            (cosheet
             [store :refer :all]
             [store-utils :refer :all]
             [entity :refer [to-tree id->object id->element
                             make-reverse-item-id
                             make-tree-element make-tree-object
                             content
                             all-elements forward-elements in-different-store
                             name-label link-type object-type]]
             entity-impl
             query-impl
             [store-impl :refer :all]
             [task-queue :refer [make-priority-task-queue]]
             [canonical :refer [canonicalize]]
             [test-utils :refer [check as-set]])
            (cosheet
             [test-setup :refer [cyclic-and-shared-a-b-stores]])
            ; :reload
            ))

(deftest add-test
  (let [s (add-universal-objects (new-element-store))
        [s1 id] (add-element s (make-item-id "0")
                             `(77 (~(link-type-object "test"))))
        [s2 id1] (add-object s1 (make-tree-object '("Hello")))
        fred-id (make-item-id "Fred")
        ;; A reversed link. "Fred" is the source.
        [s3 id2] (add-element s2 fred-id (make-tree-element
                                           (id->object id1 s2)
                                           `((~(link-type-object "by")))
                                           :reverse))
        [s4 id3] (add-element s3 id `(~(make-tree-object '(1)) 3))
        [s5 id4] (add-element s4 id1 `(~(id->object (make-item-id "a") nil)))
        [s6 id6] (add-object s5
                             (make-tree-object
                              [`(1 (~(id->object (make-item-id "name") nil)))
                               2]))
        [s id7] (add-object s6
                            (make-tree-object
                             [`(1
                                (~(id->object (make-item-id "name") nil)))]))
        ;; A link-type object with a generic name.
        [s generic-id] (add-link-type-object s 'nothing)
        test-label (find-object-by-name s "test" (link-type-object 'nothing))
        by-label (find-object-by-name s "by" (link-type-object 'nothing))]
    (is (= (id->target s id)) (make-item-id "0"))
    (is (= (id->target s id2)) id1)
    (is (= (id->source s id2)) "Fred")
    (is (= id6 id7)) ; check that we found the existing object.
    ;; A generic name never identifies an object, so it is not found,
    ;; even though the store holds one with that generic name.
    (is (nil? (find-object-by-name s 'nothing (link-type-object 'nothing))))
    (is (check (to-tree (id->element id s))
               (as-set `(77
                         (~test-label)
                         (~(make-tree-object '(1)) 3)))))
    (is (= (to-tree (id->element id2 s))
           `(~(id->object fred-id s) (~(in-different-store by-label s)))))
    (is (check (to-tree (id->object id1 s))
               (as-set (make-tree-object
                        `("Hello"
                          (~(id->object fred-id s)
                           (~(in-different-store by-label s)))
                          (~(id->object (make-item-id "a") s)))))))
    (is (check (to-tree (id->element id3 s))
               `(~(make-tree-object '(1)) 3)))
    (is (= id7 id6))
    (is (check (map to-tree (all-elements (id->object id6 s)))
               (as-set [`(1 (~(id->object (make-item-id "name") s)))
                         `(2)]))))
  ;; In cyclic-shared-store, the tree-form starting at a contains a
  ;; shared reference to a (via z-link's sub-element); starting at b
  ;; it contains two references to a (the reverse-direction back-link
  ;; and z-link's sub-element). Adding either tree-form to a fresh
  ;; store should preserve the sharing: the conflux-map threaded
  ;; through internal-add-object/internal-add-element causes the
  ;; second occurrence of the same conflux-tree-object id to resolve
  ;; to the item-id allocated for the first occurrence, instead of
  ;; creating a duplicate object.
  (let [{:keys [cyclic-shared-store a-id b-id]}
        (cyclic-and-shared-a-b-stores)]
    (doseq [start-id [a-id b-id]]
      (let [original-tree (to-tree (id->object start-id cyclic-shared-store))
            [new-store new-id] (add-object (new-element-store) original-tree)]
        (is (check (canonicalize (to-tree (id->object new-id new-store)))
                   (canonicalize original-tree)))))))

(deftest add-universal-objects-test
  (let [s (add-universal-objects (new-element-store))
        name-label-in-s (in-different-store name-label s)
        link-type-in-s (in-different-store link-type s)
        object-type-in-s (in-different-store object-type s)]
    (is (check
         (map to-tree (forward-elements name-label-in-s))
         (as-set [`(~link-type-in-s)
                  `("name" (~name-label-in-s))])))
    (is (check
         (map to-tree (forward-elements link-type-in-s))
         [`(~object-type-in-s)]))
    (is (check
         (map to-tree (forward-elements object-type-in-s))
         [`(~object-type-in-s)]))))

(deftest add-object-type-object-test
  (let [s0 (add-universal-objects (new-element-store))
        [store oid] (add-object-type-object s0 "foo")
        obj (in-different-store (id->object oid store) store)
        name-label-in-s (in-different-store name-label store)
        object-type-in-s (in-different-store object-type store)]
    (is (check
         (map to-tree (forward-elements obj))
         (as-set [`("foo" (~name-label-in-s))
                  `(~object-type-in-s)])))))

(deftest add-link-type-object-test
  (let [s0 (add-universal-objects (new-element-store))
        [store oid] (add-link-type-object s0 "foo")
        obj (in-different-store (id->object oid store) store)
        name-label-in-s (in-different-store name-label store)
        link-type-in-s (in-different-store link-type store)]
    (is (check
         (map to-tree (forward-elements obj))
         (as-set [`("foo" (~name-label-in-s))
                  `(~link-type-in-s)])))))

(deftest add-object-with-id-only-template-test
  (let [s0 (add-universal-objects (new-element-store))
        [store foo-oid] (add-link-type-object s0 "foo")
        id-only-template (id->object foo-oid nil)
        [new-store new-id] (add-object store id-only-template)]
    ;; The store is unchanged and the id matches.
    (is (= new-store store))
    (is (= new-id foo-oid))
    ;; If the store doesn't have the object, the assertion fails.
    (is (thrown? AssertionError
                 (add-object s0 (id->object foo-oid nil))))))

(deftest directed-id-test
  (let [[s0 a-id] (get-new-object-id (new-element-store))
        [s1 b-id] (get-new-object-id s0)
        [s2 c-id] (get-new-object-id s1)
        [s link-id] (add-link s2 a-id b-id)
        reverse-link-id (make-reverse-item-id link-id)]
    (is (= (directed-id->content-value s link-id) b-id))
    (is (= (directed-id->content-value s reverse-link-id) a-id))
    (is (= (directed-id->subject-value s link-id) a-id))
    (is (= (directed-id->subject-value s reverse-link-id) b-id))
    (let [s-source (update-directed-id-content-value s link-id c-id)
          s-target (update-directed-id-content-value s reverse-link-id c-id)]
      (is (= (directed-id->content-value s-source link-id) c-id))
      (is (= (directed-id->content-value s-source reverse-link-id) a-id))
      (is (= (directed-id->content-value s-target link-id) b-id))
      (is (= (directed-id->content-value s-target reverse-link-id) c-id)))))

