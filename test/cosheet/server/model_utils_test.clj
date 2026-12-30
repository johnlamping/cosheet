(ns cosheet.server.model-utils-test
  (:require [clojure.test :refer [deftest is]]
            (cosheet [orderable :refer [split initial]]
                      [entity :refer [in-different-store stored-entity?
                                      link-type object-type name-label
                                      make-tree-object make-tree-element
                                      make-conflux-tree-object make-tree-id
                                      object? interned-object?
                                      all-presumed-interned-in-different-store
                                      id->object id->entity id->element
                                      label->elements label->element
                                      label->content content->elements
                                      content all-elements forward-elements
                                      containing-elements reverse?
                                      to-tree make-reverse-item-id]]
                      [orderable :as orderable]
                      [store :refer [new-element-store update-source
                                     id->source id->target
                                     target->ids source->ids
                                     target-source->ids id-valid-link?
                                     get-new-object-id add-link remove-link
                                     name-label-id id-known-object?]]
                      [store-utils :refer [add-element add-object
                                           add-isolated-element
                                           add-universal-objects
                                           add-link-type-object
                                           find-object-by-name
                                           object-type-object
                                           link-type-object]]
                      [query :refer [matching-items matching-elements
                                     make-not-query make-variable-query
                                     variable-name]]
                      entity-impl
                      [reporter :refer [reporter-value-or-invalid]]
                      [calculator :refer [request compute make-calculator-data]]
                      [task-queue :refer [make-priority-task-queue]]
                      [canonical :refer [canonicalize]]
                      [debug :refer [simplify-for-print]]
                      [test-utils :refer [check any as-set]])
            (cosheet
             [test-setup :refer [cyclic-and-shared-a-b-stores]])
            (cosheet.server
             [model-utils :refer :all]
             [flavors :refer [semantic-element? semantic-elements
                              semantic-to-tree ordered-semantic-to-tree
                              object-semantic-to-tree
                              entity->canonical-semantic
                              transform-pattern-toward-term
                              pattern->term-query
                              mark-template-as-selector
                              replace-non-selector-anythings-with-nothing
                              add-non-selector-to-fixed-term
                              selector? forward-selector? forward-selector-mark
                              reverse-selector-mark object-selector-mark
                              query-mark
                              transparent? forward-transparent-mark
                              reverse-transparent-mark root-mark
                              make-non-semantic-tree-object
                              selector-elements]]
             [order-utils :refer [ordered-entities]])
            ; :reload
            ))

(def orderables (reduce (fn [os _]
                          (vec (concat (pop os)
                                       (split (peek os) :after))))
                        [initial]
                        (range 8)))
(def o1 (nth orderables 0))
(def o2 (nth orderables 1))
(def o3 (nth orderables 2))
(def o4 (nth orderables 3))
(def o5 (nth orderables 4))
(def o6 (nth orderables 5))
(def o7 (nth orderables 6))
(def unused-orderable (nth orderables 7))

;; Before we add Joe, we use an object list for the age label object
;; template. After we add it, we expect to see the actual age label
;; object. This function can make either one.
(defn joe-list-maker
  [age-label-object]
  `("Joe"
    (~o2 :order)
    ("male" (~o1 :order))
    (39 (~o3 :order)
        (~age-label-object (~o3 :order))
        ("doubtful" ("confidence" (~o4 :order))
         (~o4 :order)))
    ("married" (~o2 :order))
    (45 (~o4 :order)
        (~age-label-object (~o3 :order)))))
(def joe-list (joe-list-maker (link-type-object "age")))

(def t1 (let [[s holder-id] (add-object (new-element-store)
                                        (make-tree-object [root-mark]))]
          (add-element s holder-id joe-list)))
(def joe-id (second t1))
(def store (first t1))
(def joe (id->entity joe-id store))

(deftest specialize-generic-test
  (let [[c1 s1] (specialize-generic '("x" (??? :a) (??? 22))
                                     (new-element-store))
        [c2 s2] (specialize-generic '("x" (??? "y") (??? "22"))
                                     s1)]
    (is (= c1  '("x" ("A" :a) ("B" 22))))
    (is (= c2  '("x" ("C" "y") ("D" "22"))))))

(deftest ordered-semantic-test
  (let [age-label-obj (find-object-by-name
                       store "age" (link-type-object ""))
        stored-joe-list (joe-list-maker age-label-obj)]
    (is (check (ordered-semantic-to-tree joe)
               (ordered-semantic-to-tree stored-joe-list))))
  (let [removed (remove-semantic-elements store joe-id)
        removed-joe (id->entity joe-id removed)]
    (is (check (to-tree removed-joe)
               `("Joe" (~(any) :order)))))
  (let [nl (list (id->object name-label-id nil))]
    (is (= (ordered-semantic-to-tree
            `(~(make-tree-object [3 nl :bar]) (2 (:foo))))
           `(~(make-tree-object [3 nl]) 2))))
  (is (= (ordered-semantic-to-tree
          `(1 (~(make-tree-object [3 :bar]) (:foo))))
         `(1 (~(make-tree-object [3])))))
  (let [s (add-universal-objects (new-element-store))
        age-label (make-tree-object `(("age" (~name-label))
                                      (~link-type)))
        ;; We use add-object, rather than update-add-object-with-order,
        ;; which hasn't been tested at this point.
        [s1 age-label-id] (add-object s age-label)
        age-label (id->object age-label-id s1)
        named-joe-list (make-tree-object
                               `(("Joe" (~name-label))
                                 (59 (~age-label))))
        [store joe-id] (add-object s1 named-joe-list)
        joe (id->object joe-id store)]
    ;; ordered-semantic-to-tree shouldn't go inside named objects.
    (is (= (ordered-semantic-to-tree joe) joe))
    ;; object-semantic-to-tree should go inside a named object.
    (is (check
         (object-semantic-to-tree joe)
         ;; We can't be sure of the order of elements.
         (as-set (all-presumed-interned-in-different-store named-joe-list store))))))

(deftest remove-stale-transparency-test
  (let [s0 (add-universal-objects (new-element-store))
        [s1 object-id] (add-object s0 (make-tree-object ["x"]))
        [s2 link-id] (add-isolated-element
                      s1 `(~(id->object object-id s1)
                           ~forward-transparent-mark))]
    ;; The content is still an unnamed object, so the mark stays.
    (is (= (remove-stale-transparency s2 link-id) s2))
    ;; Naming the object removes the mark.
    (let [[s3 _] (add-element s2 object-id `("Fred" (~name-label)))]
      (is (not (transparent?
                (id->entity link-id
                            (remove-stale-transparency s3 link-id))))))
    ;; Changing the content to a primitive removes the mark.
    (let [s3 (update-source s2 link-id "text")]
      (is (not (transparent?
                (id->entity link-id
                            (remove-stale-transparency s3 link-id))))))))

(deftest ensure-not-transparent-test
  (let [s0 (add-universal-objects (new-element-store))
        [s1 object-id] (add-object s0 (make-tree-object ["x"]))
        [s2 link-id] (add-isolated-element
                      s1 `(~(id->object object-id s1)
                           ~forward-transparent-mark))]
    ;; The mark is removed even though the content is still an unnamed
    ;; object.
    (is (not (transparent?
              (id->entity link-id (ensure-not-transparent s2 link-id)))))))

(deftest remove-stale-holder-transparency-test
  (let [s0 (add-universal-objects (new-element-store))
        [s1 object-id] (add-object s0 (make-tree-object ["x"]))
        object (id->object object-id s1)
        [s2 link1-id] (add-isolated-element
                       s1 `(~object ~forward-transparent-mark))
        [s3 link2-id] (add-isolated-element
                       s2 `(~object ~forward-transparent-mark))]
    ;; While the object is unnamed, the marks stay.
    (is (= (remove-stale-holder-transparency s3 object-id) s3))
    ;; Once it is named, both holders lose their marks, as does an
    ;; element of the object that holds it transparently in reverse.
    (let [[s4 link3-id] (add-element s3 object-id
                                     `("z" ~reverse-transparent-mark))
          [s5 _] (add-element s4 object-id `("Fred" (~name-label)))
          s6 (remove-stale-holder-transparency s5 object-id)]
      (is (not (transparent? (id->entity link1-id s6))))
      (is (not (transparent? (id->entity link2-id s6))))
      (is (not (transparent?
                (id->entity (make-reverse-item-id link3-id) s6)))))))

(deftest replace-selector-by-named-object-test
  (let [selector-list (mark-template-as-selector
                       (make-tree-object
                        [`(~'anything (~name-label) (~o1 :order))
                         `("female" (~o2 :order))
                         `(~'anything (~o3 :order))
                         `(~o4 :order)]))
        [s1 holder-id] (add-element store joe-id (list selector-list))
        selector-id (id->source s1 holder-id)
        name-element `("Fred" (~name-label))
        [new-store name-id] (replace-selector-by-named-object
                             s1 selector-id name-element)
        new-id (id->source new-store holder-id)
        new-object (id->object new-id new-store)]
    ;; The selector is gone, and its holder holds a non-selector object
    ;; whose semantics are the selector's, with the generic name
    ;; replaced by the name element and 'anything by 'nothing.
    (is (not (id-known-object? new-store selector-id)))
    (is (not (selector? new-object)))
    (is (check (map semantic-to-tree (semantic-elements new-object))
               (as-set [`("Fred" (~(in-different-store name-label new-store)))
                        '(nothing)
                        '("female")])))
    ;; The returned id is that of the new object's name element.
    (is (= name-id (:item-id (label->element new-object name-label))))
    ;; A selector that is the root of a query is left alone.
    (is (nil? (replace-selector-by-named-object
               (first (add-element s1 selector-id query-mark))
               selector-id name-element)))
    ;; If an object with the name already exists, the holder is pointed
    ;; at it, and it gets the selector's semantics.
    (let [[s2 fred-id] (add-object
                        s1 (make-tree-object
                            [`("Fred" (~name-label) (~o5 :order))]))
          [new-store name-id] (replace-selector-by-named-object
                               s2 selector-id name-element)
          fred (id->object fred-id new-store)]
      (is (= (id->source new-store holder-id) fred-id))
      (is (check (map semantic-to-tree (semantic-elements fred))
                 (as-set [`("Fred" (~(in-different-store name-label
                                                        new-store)))
                          '(nothing)
                          '("female")])))
      (is (= name-id (:item-id (label->element fred name-label)))))))

(deftest replace-unidentified-object-in-selectors-test
  (let [age-label-obj (find-object-by-name store "age" (link-type-object ""))
        [s1 fred-id] (add-object
                      store
                      (make-tree-object
                       [`("Fred" (~name-label) (~o1 :order))
                        `("male" (~o2 :order))
                        `(39 (~age-label-obj) (~o3 :order))
                        `(~(make-tree-object [`("x" (~o4 :order))])
                          ~forward-transparent-mark (~o4 :order))
                        `(~(make-tree-object [`("hidden" (~o6 :order))])
                          (~o6 :order))
                        `(~o7 :order)]))
        fred-ref (id->object fred-id s1)
        fred-name-id (:item-id (label->element fred-ref name-label))
        [s2 holder-id] (add-object s1 (make-non-semantic-tree-object
                                       [root-mark]))
        ;; Query root A, like a row condition, holds Fred twice.
        [s3 root-a-holder-id] (add-element
                               s2 holder-id
                               (list (make-tree-object
                                      [object-selector-mark query-mark
                                       `(~fred-ref ~forward-selector-mark
                                         (~o1 :order))
                                       `(~fred-ref ~forward-selector-mark
                                         (~o2 :order))])))
        root-a-id (id->source s3 root-a-holder-id)
        ;; Query root B, like a column header, holds Fred.
        [s4 root-b-id] (add-element s3 holder-id
                                    `(~fred-ref ~forward-selector-mark
                                      ~query-mark))
        ;; A non-selector element holds Fred.
        [s5 plain-id] (add-element s4 holder-id (list fred-ref))
        new-store (replace-unidentified-object-in-selectors
                   (remove-entity-by-id s5 fred-name-id) fred-id)
        a-content-ids (map #(:item-id (content %))
                           (semantic-elements (id->entity root-a-id new-store)))
        a-content-id (first a-content-ids)
        a-content (id->object a-content-id new-store)
        b-content-id (id->source new-store root-b-id)
        b-content (id->object b-content-id new-store)
        expected-elements (fn [store name-elements]
                            (as-set (concat
                                     name-elements
                                     ['("male")
                                      `(39 (~(in-different-store age-label-obj
                                                                 store)))
                                      '([:object "x"])])))]
    ;; Each root gets its own selector object, approximating Fred.
    (is (= (count (distinct a-content-ids)) 1))
    (is (not= a-content-id b-content-id))
    (is (not= a-content-id fred-id))
    (is (selector? a-content))
    (is (every? selector? (remove reverse? (semantic-elements a-content))))
    (is (check (map semantic-to-tree (selector-elements a-content))
               (expected-elements new-store [])))
    (is (selector? b-content))
    (is (every? selector? (semantic-elements b-content)))
    (is (check (map semantic-to-tree (selector-elements b-content))
               (expected-elements new-store [])))
    ;; The non-selector holder keeps Fred, who is still supported.
    (is (= (id->source new-store plain-id) fred-id))
    ;; Without the non-selector holder, Fred is removed.
    (let [new-store (replace-unidentified-object-in-selectors
                     (remove-entity-by-id s4 fred-name-id) fred-id)]
      (is (not (id-known-object? new-store fred-id)))
      (is (id-known-object? new-store (id->source new-store root-b-id))))
    ;; A reference to a uniquely identified object is dropped.
    (let [[s6 bob-id] (add-object s5 (make-tree-object
                                      [`("Bob" (~name-label) (~o1 :order))]))
          s7 (first (add-element s6 fred-id (list (id->object bob-id s6))))
          new-store (replace-unidentified-object-in-selectors
                     (remove-entity-by-id s7 fred-name-id) fred-id)]
      (is (check (map semantic-to-tree
                      (selector-elements
                       (id->object (id->source new-store root-b-id)
                                   new-store)))
                 (expected-elements new-store []))))
    ;; A blanked name becomes a generic selector name.
    (let [new-store (replace-unidentified-object-in-selectors
                     (update-source s5 fred-name-id 'nothing) fred-id)]
      (is (check (map semantic-to-tree
                      (selector-elements
                       (id->object (id->source new-store root-b-id)
                                   new-store)))
                 (expected-elements
                  new-store
                  [`(~'anything (~(in-different-store name-label
                                                      new-store)))]))))
    ;; An object that is still uniquely identified is left alone.
    (let [s6 (first (add-element s5 fred-id `("Freddy" (~name-label))))
          s7 (remove-entity-by-id s6 fred-name-id)]
      (is (identical? (replace-unidentified-object-in-selectors s7 fred-id)
                      s7)))))

(deftest changes-to-merge-elements-test
  (is (check (changes-to-merge-elements [2 3 4] [1 2 3])
             [[1] []]))
  (is (check (changes-to-merge-elements [2 3 4] ['(nil 1) 2 3])
             [['(nil 1)] []]))
  (is (check (changes-to-merge-elements ['(2 1 3) 3] [2 '(nil 1) '(3 4)])
             [(as-set ['(3 4) 2]) [3]]))
  (is (check (changes-to-merge-elements ['(2 5) 4] [2 '(nil 1) 3])
             [(as-set [3 '(nil 1)]) []]))
  ;; Mergers of complex elements are preferred: (1 2) must merge with
  ;; (1 2 3), not with 1, so the result has 1 and (1 2 3), whichever
  ;; side each came from.
  (is (check (changes-to-merge-elements [1 '(1 2 3)] ['(1 2)])
             [[] []]))
  (is (check (changes-to-merge-elements ['(1 2)] [1 '(1 2 3)])
             [(as-set [1 '(1 2 3)]) ['(1 2)]])))

(deftest merge-element-lists-test
  ;; The first elements are kept, in order, minus those to remove, and
  ;; the elements to add follow them.
  (is (check (merge-element-lists [2 3 4] [1 2 3])
             [2 3 4 1]))
  (is (check (merge-element-lists ['(2 1 3) 3] [2 '(nil 1) '(3 4)])
             (as-set ['(2 1 3) '(3 4) 2])))
  (is (check (merge-element-lists ['(1 2)] [1 '(1 2 3)])
             (as-set [1 '(1 2 3)])))
  ;; Only one copy of a repeated element is removed.
  (is (check (merge-element-lists [1 1] ['(1 2)])
             [1 '(1 2)]))
  (is (check (merge-element-lists [] [1])
             [1]))
  (is (check (merge-element-lists [1] [])
             [1])))

(defn object-canonical-elements
  "The canonical semantic form of each of the object's elements."
  [object]
  (map entity->canonical-semantic (all-elements object)))

(deftest merge-objects-test
  ;; merge-objects requires interned (here, named) objects. A semantic
  ;; element the recipient object lacks is moved to it from the donor,
  ;; a non-semantic element of the donor is not, and the donor object
  ;; is left empty.
  (let [[s1 recipient-id] (add-object (new-element-store)
                                 (make-tree-object
                                  [`("A" (~name-label) (~o1 :order))
                                   `("x" (~o2 :order))]))
        [s2 donor-id] (add-object s1
                                 (make-tree-object
                                  [`("B" (~name-label) (~o3 :order))
                                   `("x" (~o4 :order))
                                   `("y" (~o5 :order))
                                   `(~o6 :order)]))
        y-id (:item-id (first (filter #(= (content %) "y")
                                      (all-elements (id->object donor-id s2)))))
        merged (merge-objects s2 recipient-id donor-id)]
    ;; The "y" element is now an element of the recipient object.
    (is (= (id->target merged y-id) recipient-id))
    (is (= (to-tree (id->object donor-id merged)) [:object]))
    (is (check (object-canonical-elements (id->object recipient-id merged))
               (as-set (map canonicalize
                            [`("A" (~name-label))
                             `("B" (~name-label))
                             "x"
                             "y"])))))
  ;; The recipient object's general element is subsumed by the donor
  ;; object's more specific one, so the general element is removed.
  (let [[s1 recipient-id] (add-object (new-element-store)
                                 (make-tree-object
                                  [`("C" (~name-label) (~o1 :order))
                                   `("a" (~o2 :order))]))
        [s2 donor-id] (add-object s1
                                 (make-tree-object
                                  [`("D" (~name-label) (~o3 :order))
                                   `("a" (~o4 :order) ("b" (~o5 :order)))]))
        merged (merge-objects s2 recipient-id donor-id)
        recipient (id->object recipient-id merged)]
    (is (= (to-tree (id->object donor-id merged)) [:object]))
    (is (check (object-canonical-elements (id->object recipient-id merged))
               (as-set (map canonicalize
                            [`("C" (~name-label))
                             `("D" (~name-label))
                             `("a"
                               "b")])))))
  ;; A single element joining the two objects (here the donor object
  ;; has an element whose content is the recipient object) is re-pointed to
  ;; reference the recipient object at both endpoints, not removed.
  ;; We also test merging objects with the same name.
  (let [[s1 recipient-id] (add-object (new-element-store)
                                 (make-tree-object
                                  [`("A" (~name-label) (~o1 :order))
                                   `("x" (~o2 :order))]))
        recipient (id->object recipient-id s1)
        [s2 donor-id] (add-object s1
                                 (make-tree-object
                                  [`("A" (~name-label) (~o3 :order))
                                   `("y" (~o4 :order))
                                   `(~recipient (~o5 :order))]))
        donor (id->object donor-id s2)
        y-id (:item-id (first (filter #(= (content %) "y")
                                      (all-elements donor))))
        merged (merge-objects s2 recipient-id donor-id)
        recipient (id->object recipient-id merged)]
    ;; The "y" element was moved to the recipient object.
    (is (= (id->target merged y-id) recipient-id))
    (is (= (to-tree (id->object donor-id merged)) [:object]))
    (is (check (object-canonical-elements (id->object recipient-id merged))
               (as-set (map canonicalize
                            [`("A" (~name-label))
                             "x"
                             "y"
                             ;; The self-link appears once, forward.
                             (list recipient)])))))
  ;; Elements of a non-object item whose source is the donor object are
  ;; re-pointed to have the recipient object as source, even if an
  ;; element already sourced at the recipient makes one redundant.
  (let [[s1 recipient-id] (add-object (new-element-store)
                                 (make-tree-object
                                  [`("A" (~name-label) (~o1 :order))]))
        recipient (id->object recipient-id s1)
        [s2 donor-id] (add-object s1
                                 (make-tree-object
                                  [`("B" (~name-label) (~o2 :order))]))
        donor (id->object donor-id s2)
        [s3 holder-id] (add-object s2
                                 (make-tree-object
                                  [`("x" (~o3 :order) (~donor))
                                   `("y" (~o4 :order) (~recipient) (~donor))]))
        element-id (fn [store text]
                     (:item-id (first (filter #(= (content %) text)
                                              (all-elements
                                               (id->object holder-id store))))))
        x-id (element-id s3 "x")
        y-id (element-id s3 "y")
        x-donor-id (first (target-source->ids s3 x-id donor-id))
        merged (merge-objects s3 recipient-id donor-id)]
    ;; The "x" element's label was moved, not copied.
    (is (= (id->source merged x-donor-id) recipient-id))
    (is (= (count (target-source->ids merged x-id recipient-id)) 1))
    (is (empty? (target-source->ids merged x-id donor-id)))
    ;; The "y" element's donor label was re-pointed too, so it now has
    ;; two labels sourced at the recipient.
    (is (= (count (target-source->ids merged y-id recipient-id)) 2))
    (is (empty? (target-source->ids merged y-id donor-id)))
    (is (= (to-tree (id->object donor-id merged)) [:object]))))

(deftest get-or-make-ordered-object-by-name-test
  (let
      ;; First, make a new object.
      [[s1 id1 order1] (get-or-make-ordered-object-by-name
                        store
                        "Tina" (make-tree-object [`("Tina" (~name-label)) 1 2])
                        unused-orderable :before false)
       ;; Ask for it again.
       [s2 id2 order2] (get-or-make-ordered-object-by-name
                        s1
                        "Tina" (make-tree-object [`("Tina" (~name-label)) 1 2])
                        order1 :before false)
       ;; Ask for it again, with fewer required elements.
       [s3 id3 order3] (get-or-make-ordered-object-by-name
                        s2
                        "Tina" (make-tree-object [`("Tina" (~name-label)) 1])
                        order2 :before false)
       ;; Ask for it, with no additional required elements.
       [s4 id4 order4] (get-or-make-ordered-object-by-name
                        s3
                        "Tina" (make-tree-object [`("Tina" (~name-label))])
                        order3 :before false)
       ;; Ask for it, with different required elements.
       [s5 id5 order5] (get-or-make-ordered-object-by-name
                        s4
                        "Tina" (make-tree-object [`("Tina" (~name-label))
                                                  2 '(3 4)])
                        order4 :before false)
       ;; Ask for it, with elements that have some commonality with
       ;; existing ones.
       [s6 id6 order6] (get-or-make-ordered-object-by-name
                        s5
                        "Tina" (make-tree-object [`("Tina" (~name-label))
                                                  '(1 2) 3])
                        order5 :before false)
       ;; Ask for an object with a different name than existing ones.
       [s7 id7 order7] (get-or-make-ordered-object-by-name
                        s6
                        "Tony" (make-tree-object [`("Tony" (~name-label))])
                        order6 :before false)
       ;; Ask for Tina, passing the already-interned Tina object as the
       ;; fixed term.
       [s8 id8 order8] (get-or-make-ordered-object-by-name
                        s7
                        "Tina" (id->object id1 s7)
                        order7 :before false)]
    
    ;; The new Tina object should match the template.
    (is (check (object-semantic-to-tree (id->object id1 s1))
               (as-set (make-tree-object
                        [(all-presumed-interned-in-different-store
                          `("Tina" (~name-label)) s1)
                         '(1) '(2)]))))
    ;; Nothing should have changed when it was asked for again.
    (is (= s1 s2))
    (is (= id1 id2))
    (is (= order1 order2))
    ;; Nothing should have changed when it was asked for with fewer elements.
    (is (= s1 s3))
    (is (= id1 id3))
    (is (= order1 order3))
    ;; Nothing should have changed when it was asked for with no elements.
    (is (= s1 s4))
    (is (= id1 id4))
    (is (= order1 order4))
    ;; The Tina object should have gotten an additional element so it
    ;; matches the additional template.
    (is (= id1 id5))
    (is (check (object-semantic-to-tree (id->object id1 s5))
               (as-set (make-tree-object
                        [(all-presumed-interned-in-different-store
                          `("Tina" (~name-label)) s5)
                         '(1) '(2) '(3 4)]))))
    ;; The Tina object should have gotten rid of a redundant element.
    (is (= id1 id6))
    (is (check (object-semantic-to-tree (id->object id1 s6))
               (as-set (make-tree-object
                        [(all-presumed-interned-in-different-store
                          `("Tina" (~name-label)) s6)
                         '(1 2) '(2) '(3 4)]))))
    ;; The new Tony object should match its (empty) template.
    (is (not= id1 id7))
    (is (check (object-semantic-to-tree (id->object id7 s7))
               (as-set (all-presumed-interned-in-different-store
                        (make-tree-object [`("Tony" (~name-label))])
                        s7))))
    ;; Passing an already-interned object as the fixed term returns that
    ;; object unchanged.
    (is (= id1 id8))
    (is (= s7 s8))
    (is (= order7 order8))
    ;; The -without-revisiting version registers the object under
    ;; seen-key.
    (let [[_ id _ seen]
          (get-or-make-ordered-object-by-name-without-revisiting
           s7 "Tina" (id->object id1 s7) order7
           :before false {} :k)]
      (is (= id id1))
      (is (= (:k seen) id1)))
    ;; A name that doesn't match the interned object's name is an error.
    (is (thrown? java.lang.AssertionError
                 (get-or-make-ordered-object-by-name
                  s7 "Nobody" (id->object id1 s7) order7
                  :before false))))
  ;; A generic name is an error.
  (is (thrown? java.lang.AssertionError
               (get-or-make-ordered-object-by-name
                store 'nothing (make-tree-object [`(~'nothing (~name-label)) 1])
                unused-orderable
                :before false))))

(deftest update-add-element-with-order-and-ephemeral-test
  (let [[s id order] (update-add-element-with-order-and-ephemeral
                      store joe-id 6
                      unused-orderable :before true)
        joe (id->entity joe-id s)
        new-entity (first (matching-elements 6 joe))
        [o5 o6] (orderable/split unused-orderable :before)]
    (is (= (to-tree new-entity)
           `(6 (~o5 :order))))
    (is (= order o6))
    (is (= (:item-id new-entity) id)))
  (let [[s id order] (update-add-element-with-order-and-ephemeral
                      store joe-id 6
                      unused-orderable :before false)
        joe (id->entity joe-id s)
        new-entity (first (matching-elements 6 joe))
        [o5 o6] (orderable/split unused-orderable :after)]
    (is (= (to-tree new-entity)
           `(6 (~o5 :order))))
    (is (= order o6))
    (is (= (:item-id new-entity) id)))    
  (let [[s id order] (update-add-element-with-order-and-ephemeral
                      store joe-id 6
                      unused-orderable :after true)
        joe (id->entity joe-id s)
        new-entity (first (matching-elements 6 joe))
        [o5 o6] (orderable/split unused-orderable :after)]
    (is (= (to-tree new-entity)
           `(6 (~o6 :order))))
    (is (= order o5))
    (is (= (:item-id new-entity) id)))
  (let [[s id order] (update-add-element-with-order-and-ephemeral
                      store joe-id `(6 (~(link-type-object "height")))
                      unused-orderable :before true)
        joe (id->entity joe-id s)
        height-label-obj (find-object-by-name
                          s "height" (link-type-object ""))
        new-entity (first (label->elements joe height-label-obj))]
    (is (= (:item-id new-entity) id))
    (is (check (to-tree new-entity)
               (as-set `(6 (~(any) :order)
                           (~height-label-obj (~(any) :order)))))))
   ;; Try adding something that requires adding an non-identified object.
  (let [[s id order] (update-add-element-with-order-and-ephemeral
                      store joe-id `(6 (~(make-tree-object
                                          [1 2])))
                      unused-orderable :before true)
        joe (id->entity joe-id s)
        new-entity (first (content->elements joe 6))]
    (is (= (:item-id new-entity) id))
    (is (check (ordered-semantic-to-tree new-entity)
               `(6 (~(make-tree-object [1 2]))))))
  ;; Try adding something that requires adding an identified object.
  (let [[s id order] (update-add-element-with-order-and-ephemeral
                      store joe-id `(6 (~(make-tree-object
                                          [`("Tina" (~name-label)) 1 2])))
                      unused-orderable :before true)
        joe (id->entity joe-id s)
        new-entity (first (content->elements joe 6))
        tina (find-object-by-name s "Tina" (make-tree-object nil))]
    (is (= (:item-id new-entity) id))
    (is (check (ordered-semantic-to-tree new-entity)
               `(6 (~tina))))
    (is (check (object-semantic-to-tree tina)
               (as-set (make-tree-object
                        [(all-presumed-interned-in-different-store
                          `("Tina" (~name-label)) s)
                         '(1) '(2)]))))
    ;; Now try adding another element that references the same object.
    (let [[s1 id1 order1] (update-add-element-with-order-and-ephemeral
                           s joe-id `(7 (~(make-tree-object
                                           [`("Tina" (~name-label)) 2 3])))
                           order :before true)
          joe (id->entity joe-id s1)
          new-entity (first (content->elements joe 7))
          tina (find-object-by-name s1 "Tina" (make-tree-object nil))]
      (is (= (:item-id new-entity) id1))
      (is (check (ordered-semantic-to-tree new-entity)
                 `(7 (~tina))))
      (is (check (object-semantic-to-tree tina)
                 (as-set
                  (make-tree-object
                   ;; Tina should have gotten an extra property.
                   [(all-presumed-interned-in-different-store
                     `("Tina" (~name-label)) s1)
                    '(1) '(2) '(3)]))))))
  
  ;; Check that order in the list style entity is preserved in the
  ;; :order values.
  ;; Also check and that non-semantic elements don't get order information
  ;; and that the entity is marked ephemeral, if requested.
  (let [[s id order] (update-add-element-with-order-and-ephemeral
                      store joe-id `(6 (~(link-type-object "height"))
                                       (~(link-type-object "other"))
                                       :ephemeral
                                       (:other-keyword ""))
                      unused-orderable :after false)
        joe (id->entity joe-id s)
        height-label-obj (find-object-by-name
                          s "height" (link-type-object ""))
        other-label-obj (find-object-by-name
                          s "other" (link-type-object ""))
        new-entity (first (label->elements joe height-label-obj))]
    (is (check (to-tree new-entity)
               (as-set
                `(6 (~(any) :order)
                    (~height-label-obj (~(any) :order))
                    (~other-label-obj (~(any) :order))
                    :ephemeral
                    (:other-keyword "")))))
    (is ((:ephemeral-ids s) id))
    (is (= (:item-id new-entity) id))))

(deftest cycle-detection-test
  ;; Create two non-interned objects A and B with a single link A -> B
  ;; in the store. Because elements include reversed links between
  ;; objects, A's elements list contains B and B's elements list
  ;; contains A. Without cycle detection, walking the template would
  ;; bounce between them forever, reversing direction each time.
  (let [s0 (new-element-store)
        [s1 a-id] (add-object s0 (make-tree-object []))
        [s2 b-id] (add-object s1 (make-tree-object []))
        [s3 _] (add-element s2 a-id `(~(id->object b-id s2)))
        ;; A primitive anchor (with order) for the adjacent-to variant.
        [s4 anchor-id] (add-isolated-element
                        s3 `("anchor" (~unused-orderable :order)))
        a-template (id->object a-id s4)]
    ;; First case: copy a-template with update-add-object-with-order.
    ;; Without cycle detection, this call would not return.
    (let [[s5 new-a-id _]
          (update-add-object-with-order
           s4 a-template unused-orderable :before false)
          new-a (id->entity new-a-id s5)
          new-b (content (first (filter #(object? (content %))
                                        (all-elements new-a))))
          new-b-id (:item-id new-b)]
      (is (not= new-a-id a-id))
      ;; new-a's to-tree: an object with new-a's own :order and the
      ;; forward link to new-b. new-b only contributes its :order here
      ;; because the reverse link back to new-a is skipped as the
      ;; parent element.
      (is (check (to-tree new-a)
                 (as-set (make-tree-object
                          [`(~(any) :order)
                           `(~(as-set (make-tree-object
                                       [`(~(any) :order)]))
                             (~(any) :order))]))))
      (is (not= new-b-id b-id))
      ;; new-b's to-tree is symmetric: the back-pointer to new-a is
      ;; rendered as a (:reverse ...) element.
      (is (check (to-tree (id->entity new-b-id s5))
                 (as-set (make-tree-object
                          [`((:reverse ~(as-set (make-tree-object
                                                [`(~(any) :order)])))
                             (~(any) :order))
                           `(~(any) :order)])))))
    ;; Second case: same A->B setup, but exercising
    ;; update-add-object-adjacent-to and using B as the template, so
    ;; the recursion traverses the link in the opposite order (from B
    ;; through its reverse-link view to A).
    (let [anchor (id->entity anchor-id s4)
          b-template (id->object b-id s4)
          [s5 new-b-id]
          (update-add-object-adjacent-to s4 b-template anchor :before false)
          new-b (id->entity new-b-id s5)
          new-a-id (:item-id (content (first (filter #(object? (content %))
                                                     (all-elements new-b)))))]
      (is (not= new-b-id b-id))
      ;; Because the element's :target orientation is honored, the new
      ;; link is added in the same direction as the original A->B
      ;; link, so new-b's to-tree is structurally the same as case 1's
      ;; new-b: the back-pointer to new-a appears with (:reverse ...).
      (is (check (to-tree new-b)
                 (as-set (make-tree-object
                          [`((:reverse ~(as-set (make-tree-object
                                                [`(~(any) :order)])))
                             (~(any) :order))
                           `(~(any) :order)]))))
      (is (not= new-a-id a-id))))
  ;; Three non-interned objects A, B, C connected A->B->C. The
  ;; bidirectional element view exposes the chain in both directions
  ;; (A<->B<->C); without cycle detection the recursion would bounce
  ;; between adjacent pairs forever. (A fully-closed triangle of
  ;; non-interned objects isn't allowed by the store: it disallows new
  ;; links between two non-interned objects that both already have
  ;; links to other non-interned objects.)
  (let [s0 (new-element-store)
        [s1 a-id] (add-object s0 (make-tree-object []))
        [s2 b-id] (add-object s1 (make-tree-object []))
        [s3 c-id] (add-object s2 (make-tree-object []))
        [s4 _] (add-element s3 a-id `(~(id->object b-id s3)))
        [s5 _] (add-element s4 b-id `(~(id->object c-id s4)))
        a-template (id->object a-id s5)
        [s6 new-a-id _]
        (update-add-object-with-order
         s5 a-template unused-orderable :before false)
        new-a (id->entity new-a-id s6)
        new-b (content (first (filter #(object? (content %))
                                      (all-elements new-a))))
        new-b-id (:item-id new-b)
        ;; The two object-content elements of new-b are new-a and
        ;; new-c (in some order).
        new-b-obj-ids (set (map #(:item-id (content %))
                                (filter #(object? (content %))
                                        (all-elements new-b))))
        new-c-id (first (disj new-b-obj-ids new-a-id))
        new-c (id->entity new-c-id s6)]
    (is (not= new-a-id a-id))
    (is (not= new-b-id b-id))
    (is (not= new-c-id c-id))
    (is (distinct? new-a-id new-b-id new-c-id))
    (is (contains? new-b-obj-ids new-a-id))
    ;; new-a's to-tree walks the chain forward. At each step the
    ;; reverse link back to the parent is filtered out.
    (is (check
         (to-tree new-a)
         (as-set (make-tree-object
                  [`(~(any) :order)
                   `(~(as-set (make-tree-object
                               [`(~(any) :order)
                                `(~(as-set (make-tree-object
                                            [`(~(any) :order)]))
                                  (~(any) :order))]))
                     (~(any) :order))]))))
    ;; new-b's to-tree shows both directions: the (:reverse ...) entry
    ;; is the reverse link to new-a; the bare object entry is the
    ;; forward link to new-c.
    (is (check
         (to-tree new-b)
         (as-set (make-tree-object
                  [`((:reverse ~(as-set (make-tree-object
                                        [`(~(any) :order)])))
                     (~(any) :order))
                   `(~(any) :order)
                   `(~(as-set (make-tree-object [`(~(any) :order)]))
                     (~(any) :order))]))))
    ;; new-c's to-tree walks the chain backward; the back-pointer to
    ;; new-b appears as (:reverse ...), and inside that new-b the
    ;; further back-pointer to new-a appears the same way.
    (is (check
         (to-tree new-c)
         (as-set (make-tree-object
                  [`((:reverse ~(as-set (make-tree-object
                                        [`((:reverse
                                            ~(as-set (make-tree-object
                                                      [`(~(any) :order)])))
                                           (~(any) :order))
                                         `(~(any) :order)])))
                     (~(any) :order))
                   `(~(any) :order)]))))))

(deftest adjust-flavors-and-create-entity-test
  (let [s0 (add-universal-objects (new-element-store))
        [s1 subject-id] (add-isolated-element s0 `("subject" (~o1 :order)))
        [s1 holder-id] (add-object s1 (make-tree-object ["holder"]))
        object-template (make-tree-object
                         ['("Fred" ("Flintstone"))
                          "Wilma"])]
    ;; When the template is an object and the subject-id is non-nil,
    ;; adjust-flavors-and-create-entity sets the content of the subject to
    ;; the id of the new object.
    (let [[s2 new-id] (adjust-flavors-and-create-entity
                       object-template subject-id subject-id :before false
                       s1)]
      (is (check (canonicalize object-template)
                 (canonicalize (semantic-to-tree (id->entity new-id s2)
                                                 [subject-id]))))
      (is (= (id->source s2 subject-id) new-id))
      (is (transparent? (id->entity subject-id s2))))
    ;; When the subject-id is reverse, the content of the subject is the
    ;; target of its link, so that is what gets set. The subject's link
    ;; then becomes a forward element of the new object.
    (let [[s2 new-id] (adjust-flavors-and-create-entity
                       object-template (make-reverse-item-id subject-id)
                       subject-id :before false s1)]
      (is (check (canonicalize object-template)
                 (canonicalize (semantic-to-tree (id->entity new-id s2)
                                                 [subject-id]))))
      (is (= (id->target s2 subject-id) new-id))
      (is (= (id->source s2 subject-id) "subject"))
      (is (not (transparent? (id->entity subject-id s2))))
      (is (transparent?
           (id->entity (make-reverse-item-id subject-id) s2))))
    ;; When the template is a forward element, the subject is the
    ;; target of the new link.
    (let [[s2 new-id] (adjust-flavors-and-create-entity
                       '("Barney") subject-id subject-id :before false s1)]
      (is (= (id->target s2 new-id) subject-id))
      (is (= (id->source s2 new-id) "Barney"))
      (is (not (transparent? (id->entity new-id s2)))))
    ;; A forward element template holding a new object is marked
    ;; transparent.
    (let [[s2 new-id] (adjust-flavors-and-create-entity
                       (list (make-tree-object ["Barney"]))
                       subject-id subject-id :before false s1)]
      (is (transparent? (id->entity new-id s2))))
    ;; When the template is a named object, the subject whose content
    ;; becomes the new object is not marked transparent.
    (let [named-template (make-tree-object [`("Fred" (~name-label))])
          [s2 _] (adjust-flavors-and-create-entity
                  named-template subject-id subject-id :before false s1)]
      (is (not (transparent? (id->entity subject-id s2))))
      ;; Nor is a forward element template holding the named object.
      (let [[s2 new-id] (adjust-flavors-and-create-entity
                         (list named-template)
                         subject-id subject-id :before false s1)]
        (is (not (transparent? (id->entity new-id s2)))))
      ;; A subject that was transparent loses its mark.
      (let [[s2 transparent-id] (add-isolated-element
                                 s1 `("subject" ~forward-transparent-mark
                                      (~o1 :order)))
            [s3 _] (adjust-flavors-and-create-entity
                    named-template transparent-id transparent-id
                    :before false s2)]
        (is (not (transparent? (id->entity transparent-id s3))))))
    ;; Nor does a new object held by a selector.
    (let [[s2 selector-id] (add-isolated-element
                            s1 (mark-template-as-selector
                                `("subject" (~o1 :order))))
          [s3 _] (adjust-flavors-and-create-entity
                  object-template selector-id selector-id :before false s2)]
      (is (not (transparent? (id->entity selector-id s3)))))
    ;; When the template is a reverse element, the subject is the
    ;; source of the new link, so it must be an object.
    (let [[s2 new-id] (adjust-flavors-and-create-entity
                       (make-tree-element object-template [] :reverse)
                       holder-id subject-id :before false s1)]
      (is (= (id->source s2 new-id) holder-id))
      (is (check (canonicalize object-template)
                 (canonicalize (semantic-to-tree
                                (id->entity (id->target s2 new-id) s2)
                                [new-id])))))))

(deftest starting-store-test
  (let [s (starting-store "hi")
        hi-label-obj (find-object-by-name
                      s "hi" (object-type-object ""))
        tabs (matching-items tab-query s)
        tab (first tabs)
        rows (matching-items
              (add-non-selector-to-fixed-term
               (pattern->term-query
                (make-tree-object [`(~(object-type-object "hi"))])))
              s)
        table (tab-topic tab)
        row-conditions (matching-elements '(nil :row-condition) table)
        column-headers-list (matching-elements '(nil :column-headers) table)]
    (is (= (count tabs) 1))
    (is (= (count row-conditions) 1))
    (is (= (count column-headers-list) 1))
    (is (check (to-tree tab)
               (as-set
                (make-tree-object
                 [:tab
                  :non-semantic
                  :root
                  `(~(any) :order)
                  `("hi" (~(any) :order))
                  `(~(any) :tab-topic)]))))
    (is (check (to-tree table)
               (as-set
                (make-tree-object
                 [:table
                  :non-semantic
                  `(~(any) :order)
                  (as-set
                   `(~(as-set (make-tree-object
                               [(as-set
                                 `(~hi-label-obj :forward-selector
                                   (~(any) :order)))
                                `(~(any) :order)
                                :object-selector :query]))
                     :row-condition
                     (~(any) :order)))
                  (as-set
                    `(~'anything
                      (~(any) :order)
                      :forward-selector
                      ~(as-set
                        `(~'anything
                          (~(any) :order)
                          ~(as-set `(~(any stored-entity?) :forward-selector
                                     (~(any) :order)))
                          :forward-selector :query))
                      :column-headers))
                  `(~(any) :tab-topic)]))))
    (is (= rows []))
    (is (check (object-semantic-to-tree (content (first row-conditions)))
               (make-tree-object [`(~hi-label-obj)])))
    (is (check (map semantic-to-tree
                    (ordered-entities
                     (semantic-elements (first column-headers-list))))
               [`(~'anything (~(any)))]))))

(deftest add-table-test
  (let [s (starting-store "hi")
        s1 (add-table s "there" [["a" "b"] [1 2] [3]])
        there-label-obj (find-object-by-name
                         s1 "there" (object-type-object ""))
        a-label-obj (find-object-by-name
                     s1 "a" (link-type-object ""))
        b-label-obj (find-object-by-name
                     s1 "b" (link-type-object ""))
        tabs (ordered-entities (matching-items tab-query s1))
        tab (last tabs)
        rows (matching-items
              (add-non-selector-to-fixed-term
               (pattern->term-query
                (make-tree-object [`(~(object-type-object "there"))])))
              s1)
        table (tab-topic tab)
        row-condition (first (matching-elements '(nil :row-condition) table))
        column-headers (first (matching-elements '(nil :column-headers) table))]
    (is (= (count tabs) 2))
    (is (check (to-tree tab)
               (as-set
                (make-tree-object
                 [:tab
                  :non-semantic
                  :root
                  `(~(any) :order)
                  `("there" (~(any) :order))
                  `(~(any) :tab-topic)]))))
    (is (check (to-tree table)
               (as-set
                (make-tree-object
                 [:table
                  :non-semantic
                  `(~(any) :order)
                  (as-set
                   `(~(as-set (make-tree-object
                               [(as-set `(~there-label-obj
                                          (~(any) :order) :forward-selector))
                                `(~(any) :order)
                                :object-selector :query]))
                     (~(any) :order)
                     :row-condition))
                  (as-set
                    `(~'anything
                      ~(as-set `(~'anything
                                 (~(any) :order)
                                 ~(as-set `(~a-label-obj
                                            (~(any) :order) :forward-selector))
                                 :forward-selector :query))
                      ~(as-set `(~'anything
                                 (~(any) :order)
                                 ~(as-set `(~b-label-obj
                                            (~(any) :order) :forward-selector))
                                 :forward-selector :query))
                      :forward-selector :column-headers
                      (~(any) :order)))
                  `(~(any) :tab-topic)]))))
    (is (check (map semantic-to-tree
                    (ordered-entities rows))
               [(as-set (make-tree-object
                         [`(~there-label-obj)
                          `(1 (~a-label-obj))
                          `(2 (~b-label-obj))]))
                (as-set (make-tree-object
                         [`(~there-label-obj)
                          `(3 (~a-label-obj))]))]))
    (is (check (object-semantic-to-tree (content row-condition))
               (make-tree-object [`(~there-label-obj)])))
    (is (check (map semantic-to-tree (ordered-entities
                                      (semantic-elements column-headers)))
               [`(~'anything (~a-label-obj))
                `(~'anything (~b-label-obj)) ]))))

(deftest item-tab-name-test
  (let [[s joe-id] (add-object (starting-store "hi")
                               (make-tree-object [`("Joe" (~name-label))]))
        [s long-id] (add-object s (make-tree-object
                                   [`("Joseph Jonathan" (~name-label))]))]
    (is (= (item-tab-name (id->entity joe-id s)) "Joe"))
    (is (= (item-tab-name (id->entity long-id s)) "Joseph Jon"))))

(deftest add-item-tab-test
  (let [s (starting-store "hi")
        [s1 joe-id] (add-object s (make-tree-object [`("Joe" (~name-label))]))
        [s2 tab-id] (add-item-tab s1 joe-id)
        tabs (ordered-entities (matching-items tab-query s2))
        tab (id->entity tab-id s2)
        link (first (label->elements (id->entity joe-id s2) :tab-topic))]
    ;; The new tab is last, is named for the object, and has it as its
    ;; topic.
    (is (= (count tabs) 2))
    (is (= (:item-id (last tabs)) tab-id))
    (is (seq (matching-elements "Joe" tab)))
    (is (= (:item-id (tab-topic tab)) joe-id))
    ;; The link is a non-semantic element of the object, so the
    ;; object's semantic information is unchanged.
    (is (not (semantic-element? link)))
    (is (check (entity->canonical-semantic (id->entity joe-id s2))
               (entity->canonical-semantic (id->entity joe-id s1))))))

(deftest tabs-cleanup-test
  (let [s (starting-store "hi")
        [s1 joe-id] (add-object s (make-tree-object [`("Joe" (~name-label))]))
        [s2 x-id] (add-element s1 joe-id "x")
        [s3 joe-tab-id] (add-item-tab s2 joe-id)
        [s4 x-tab-id] (add-item-tab s3 x-id)
        tab-ids (fn [store]
                  (set (map :item-id (matching-items tab-query store))))]
    ;; A consistent store is unchanged.
    (is (= (tabs-cleanup s4) s4))
    ;; Deleting a tab removes the link that made the item its topic,
    ;; leaving nothing to clean up.
    (let [deleted (remove-entity-by-id s4 joe-tab-id)]
      (is (= (tab-ids deleted) (disj (tab-ids s4) joe-tab-id)))
      (is (= (count (forward-elements (id->entity joe-id deleted)))
             (count (forward-elements (id->entity joe-id s2)))))
      (is (= (tabs-cleanup deleted) deleted)))
    ;; Deleting an element that is a topic removes its tab.
    (let [cleaned (tabs-cleanup (remove-entity-by-id s4 x-id))]
      (is (= (tab-ids cleaned) (disj (tab-ids s4) x-tab-id))))
    ;; Deleting an object that is a topic removes its tab, and the tab
    ;; of its element.
    (let [cleaned (tabs-cleanup (remove-entity-by-id s4 joe-id))]
      (is (= (tab-ids cleaned) (disj (tab-ids s4) joe-tab-id x-tab-id))))
    ;; An object that is a topic, and about which nothing else is
    ;; known, loses its tab.
    (let [cleaned (tabs-cleanup (remove-semantic-elements s4 joe-id))]
      (is (= (tab-ids cleaned) (disj (tab-ids s4) joe-tab-id x-tab-id)))
      (is (not (id-known-object? cleaned joe-id))))
    ;; Deleting a tab whose topic is a table removes the table too,
    ;; since the tab was all that kept it alive.
    (let [table (first (matching-items (make-tree-object [:table]) s4))
          table-tab (content (first (label->elements table :tab-topic)))
          deleted (remove-entity-by-id s4 (:item-id table-tab))]
      (is (not (id-known-object? deleted (:item-id table))))
      (is (= (tabs-cleanup deleted) deleted)))))

(deftest avoid-problems-test
  (let [store (starting-store "test")
        columns (first (matching-items '(nil :column-headers) store))
        column (first (semantic-elements columns))
        label (first (semantic-elements column))
        bad-store (remove-entity-by-id store (:item-id label))
        good-store (update-source bad-store (:item-id column) "something")]
    (is (not (column-header-problem column)))
    (is (column-header-problem (in-different-store column bad-store)))
    (is (not (column-header-problem (in-different-store column good-store))))
    (is (= (abandon-problem-changes store bad-store (:item-id column))
           store))
    (is (= (abandon-problem-changes bad-store good-store (:item-id column))
           good-store))))

(deftest remove-entity-by-id-test
  (let [;; Pre-store the link-type-objects so they exist in the store.
        [s0 holder-id] (-> (new-element-store)
                           add-universal-objects
                           (add-link-type-object "test") first
                           (add-link-type-object "by") first
                           (add-object (make-tree-object [root-mark])))
        test-label (find-object-by-name s0 "test" (link-type-object ""))
        by-label (find-object-by-name s0 "by" (link-type-object ""))
        by-label-id (:item-id by-label)
        [added-store e1]
        (add-element s0 holder-id
                    `("foo" (~test-label)))]
    ;; Orphan case: the "by" label is referenced only by e2, so removing
    ;; e2 also removes the (now orphaned) bare label's own elements.
    (let [[added-store2 e2]
          (add-element added-store e1 `(~(make-tree-object '("Fred" 1))
                                        (~by-label)))
          removed-store (remove-entity-by-id added-store2 e2)]
      (is (check (canonicalize (id->element e1 added-store2))
                 (canonicalize `("foo"
                                 (~test-label)
                                 (~(make-tree-object '("Fred" 1))
                                  (~by-label))))))
      (is (= (canonicalize (id->element e1 removed-store))
             (canonicalize `("foo" (~test-label)))))
      ;; The orphaned label's name is gone.
      (is (nil? (label->content (id->entity by-label-id removed-store)
                                name-label))))
    ;; Non-orphan case: two elements use the "by" label, so removing one
    ;; leaves the label, and the other element, intact.
    (let [[s2 e2] (add-element added-store e1 `("bar" (~by-label)))
          [added-store3 e3] (add-element s2 e1 `("baz" (~by-label)))
          removed-store (remove-entity-by-id added-store3 e2)]
      (is (= (canonicalize (id->element e3 removed-store))
             (canonicalize `("baz" (~by-label)))))
      ;; The still-referenced label keeps its name.
      (is (= "by" (label->content (id->entity by-label-id removed-store)
                                  name-label)))))
  ;; Removing an unnamed object that was the content of a single link
  ;; used to try to delete the object's elements twice by descending
  ;; from that link back into the object.
  (let [[s1 holder-id] (add-object (new-element-store)
                                   (make-tree-object ["x"]))
        [s2 obj-id] (add-object s1 (make-tree-object ["a" "b"]))
        x-id (:item-id (first (all-elements (id->object holder-id s2))))
        [s3 link-id] (add-element s2 x-id (list (id->object obj-id s2)))
        removed-store (remove-entity-by-id s3 obj-id)]
    (is (= (count (target->ids s3 obj-id)) 2))
    (is (= (count (source->ids s3 obj-id)) 1))
    (is (empty? (target->ids removed-store obj-id)))
    (is (empty? (source->ids removed-store obj-id)))))

(deftest garbage-collection-test
  (let [s0 (add-universal-objects (new-element-store))
        [s1 fred-id] (add-object s0 (make-tree-object
                                     [`("Fred" (~name-label))]))
        [s2 joe-id] (add-object s1 (make-tree-object
                                    [`("Joe" (~name-label))]))
        [s3 x-id] (add-object s2 (make-tree-object ["x"]))
        x (id->object x-id s3)
        [s4 fred-x-id] (add-element s3 fred-id `(~x))
        [s5 joe-x-id] (add-element s4 joe-id `(~x))]
    ;; An unnamed object held by two links survives losing one, and
    ;; dies with the other, taking its elements.
    (let [removed (remove-entity-by-id s5 fred-x-id)]
      (is (id-known-object? removed x-id))
      (is (= (id->source removed joe-x-id) x-id))
      (is (not (id-known-object? (remove-entity-by-id removed joe-x-id)
                                 x-id))))
    ;; An object with an object type is a root unless it is held
    ;; transparently. Then it dies with its transparent holder, taking
    ;; its other holder, and its type dies when nothing else uses it.
    (let [[s6 type-id] (add-object s5 (object-type-object "Thing"))
          [s7 _] (add-element s6 x-id `(~(id->object type-id s6)))
          [s8 holder-id] (add-element s7 fred-id
                                      `(~x ~forward-transparent-mark))]
      (is (id-known-object? (remove-entity-by-id s7 fred-x-id) x-id))
      (let [removed (remove-entity-by-id s8 joe-x-id)]
        (is (id-known-object? removed x-id))
        (is (id-known-object? removed type-id)))
      (let [removed (remove-entity-by-id s8 holder-id)]
        (is (not (id-known-object? removed x-id)))
        (is (not (id-valid-link? removed joe-x-id)))
        (is (not (id-known-object? removed type-id)))))
    ;; A selector object is supported by a reverse selector element of
    ;; a query root whose content it is, but not by a selector element
    ;; marked for the other direction.
    (let [[s6 query-link-id] (add-element
                              s5 fred-id
                              (list (make-tree-object [object-selector-mark
                                                       query-mark])))
          query-id (id->source s6 query-link-id)
          selector (make-tree-object [object-selector-mark])
          supported (fn [mark]
                      (let [[s7 element-id] (add-element
                                             s6 query-id
                                             (make-tree-element
                                              selector [mark] :reverse))
                            selector-id (id->target s7 element-id)
                            [s8 extra-id] (add-element
                                           s7 joe-id
                                           `(~(id->object selector-id s7)))]
                        (id-known-object? (remove-entity-by-id s8 extra-id)
                                          selector-id)))]
      (is (supported reverse-selector-mark))
      (is (not (supported forward-selector-mark))))
    ;; An object held by a sub-link of a link whose target is a symbol
    ;; is supported by that link's source.
    (let [[s6 anything-id] (add-link s5 'anything fred-id)
          [s7 _] (add-element s6 anything-id `(~x))
          removed (-> s7
                      (remove-entity-by-id fred-x-id)
                      (remove-entity-by-id joe-x-id))]
      (is (id-known-object? removed x-id)))))

(deftest remove-table-test
  ;; Removing a table removes its row condition, which is a query root
  ;; only while the table holds it.
  (let [store (starting-store "hi")
        table (first (matching-items (make-tree-object [:table]) store))
        condition-id (:item-id (label->content table :row-condition))
        removed (remove-entity-by-id store (:item-id table))]
    (is (id-known-object? store condition-id))
    (is (not (id-known-object? removed condition-id)))))



