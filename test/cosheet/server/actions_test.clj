(ns cosheet.server.actions-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.data :refer [diff]]
            [clojure.pprint :refer [pprint]]
            (cosheet
             [utils :refer [dissoc-in]]
             [orderable :refer [initial split]]
             [map-reporter :refer [make-map-reporter]]
             [entity :as entity :refer [id->entity id->element id->object
                                        make-reverse-item-id
                                        content label->element
                                        label->elements label->content
                                        name-label link-type
                                        make-tree-object make-tree-element
                                        add-elements-to-entity
                                        uniquely-identified-object?
                                        all-presumed-interned-in-different-store
                                        in-different-store]]
             [calculator :refer [make-calculator-data]]
             [debug :refer [simplify-for-print]]
             entity-impl
             [query :refer [matching-elements matching-items]]
             [store :refer [new-element-store new-mutable-store
                            source->ids id->source
                            target-label->ids
                            current-store id-valid-link? id-known?
                            id->target id->string
                            object-id? id-known-object?
                            update-source store-update!
                            update-equivalent-undo-point]]
             [store-utils :refer [add-isolated-element add-element add-object
                                  add-universal-objects
                                  add-link-type-object
                                  find-object-by-name
                                  link-type-object]]
             [task-queue :refer [make-priority-task-queue]]
             mutable-store-impl
             [canonical :refer [canonicalize]]
             [test-utils :refer [check any as-set]])
            (cosheet.server
             [dom-manager :refer [make-dom-manager add-root-dom
                                  relative-ids->client-id
                                  client-id->relative-ids]]
             [actions :refer :all]
             [action-data :refer [get-id-action-data default-get-action-data
                                  update-action-data-for-component
                                  get-virtual-action-data]]
             [server-test-setup :refer [add-order-elements
                                        add-order-elements-inside-object]]
             [model-utils :refer [label-object-template
                                  create-possible-selector-entities
                                  update-add-object-with-order
                                  update-add-element-with-order-and-ephemeral
                                  tab-query tab-topic
                                  add-at-end-of-tabs
                                  tab-object-template table-object-template
                                  table-row-condition-id column-header-template
                                  table-column-headers-id starting-store]]
             [flavors :refer [entity->canonical-semantic semantic-elements
                              semantic-to-tree object-semantic-to-tree
                              pattern->term-query
                              object-selector? forward-selector?
                              forward-selector-mark root-mark
                              transparent? forward-transparent-mark
                              mark-template-as-selector
                              replace-non-selector-anythings-with-nothing
                              selector-elements]]
             [session-state :refer [update-add-session-ephemeral-object]]
             [item-render :refer [render-item-DOM-R]])
            ; :reload
            ))

(def orderables (reduce (fn [os _]
                          (vec (concat (pop os)
                                       (split (peek os) :after))))
                        [initial]
                        (range 5)))
(def o1 (nth orderables 0))
(def o2 (nth orderables 1))
(def o3 (nth orderables 2))
(def o4 (nth orderables 3))
(def o5 (nth orderables 4))
(def unused-orderable (nth orderables 4))
;; Pre-store the link-type-objects so that add-order-elements does not
;; recurse into them and pollute their internal structure with orders.
(def base-store (-> (new-element-store)
                    add-universal-objects
                    (add-link-type-object "age") first
                    (add-link-type-object "c2") first
                    (add-link-type-object "name") first))
(def age-label (find-object-by-name base-store "age" (link-type-object "")))
(def c2-label (find-object-by-name base-store "c2" (link-type-object "")))

(def row-condition-elements [`(~'anything (~age-label))])
(def column-headers [`(~'anything (~age-label))
                     `(~'anything (~c2-label))])
;; A real table object, but marked as a root, since no tab holds it.
(def table-object (first (add-order-elements-inside-object
                          (add-elements-to-entity
                           (table-object-template row-condition-elements
                                                  column-headers)
                           [root-mark])
                          initial)))
(def joe-object-list
  (make-tree-object
   (concat (map add-order-elements
                `(("Joe" (~name-label))
                  "male"
                  (39 (~age-label) ("doubtful" "confidence"))
                  "married"
                  (45 (~age-label))))
           ;; A top-level order, as real row objects have.
           [`(~o1 :order)])))
(def jane-object-list
  ;; Jane is a selector. Identified objects aren't marked as selectors,
  ;; so "Jane" is a plain element, not a name. She is held by an
  ;; element of a named object, so that garbage collection keeps her.
  (mark-template-as-selector
   (make-tree-object
    (concat (map add-order-elements
                 `("Jane" "female"
                   (45 (~age-label))))
            ;; A top-level order, as real row objects have.
            [`(~o2 :order)]))))
(def t0 (let [[s1 table-id] (add-object base-store table-object)
              ;; A top-level order, as real row conditions have.
              [s2 _] (add-element s1 (id->source
                                       s1 (table-row-condition-id table-id s1))
                                  `(~o3 :order))]
          [s2 table-id]))
(def table-id (second t0))
(def t1 (add-object (first t0) joe-object-list))
(def joe-id (second t1))
(def t2 (let [[s1 holder-id] (add-object (first t1)
                                         (make-tree-object
                                          [`("Jane holder" (~name-label))]))
              [s2 h-id] (add-element s1 holder-id "h")
              [s3 link-id] (add-element s2 h-id (list jane-object-list))]
          [s3 (id->source s3 link-id)]))
(def jane-id (second t2))
(def t3 (update-add-session-ephemeral-object (first t2)))
(def ephemeral-id (second t3))
(def store (first t3))
(def headers-id (first (target-label->ids
                       store table-id :column-headers)))
(def header-ids (map :item-id (semantic-elements
                               (id->entity headers-id store))))       
(def joe (id->entity joe-id store))
(def joe-age (first (matching-elements 45 joe)))
(def joe-bogus-age (first (matching-elements 39 joe)))
(def joe-age-label (first (matching-elements `(~age-label) joe-age)))
(def joe-male (first (matching-elements "male" joe)))
(def joe-married (first (matching-elements "married" joe)))
(def jane (id->entity jane-id store))
(def jane-female (first (matching-elements "female" jane)))
(def jane-age (first (matching-elements 45 jane)))

(def session-state {:session-ephemeral-id ephemeral-id
                    :store (new-mutable-store store)
                    :client-state (make-map-reporter {})})

;; A component with no sub-components, as do-set-content needs.
(def stub-component (atom {:id->subcomponent {}}))

;; The arguments common to most action calls in these tests.
(def stub-args {:component stub-component
                :session-state session-state
                :client-id nil})

(deftest current-content-matches-from?-test
  ;; Test numbers
  (let [[store five-id] (add-element store joe-id `(5 (~o5 :order)))]
    (is (current-content-matches-from? store five-id "5"))
    (is (not (current-content-matches-from? store five-id "6")))
    ;; A nil from always matches.
    (is (current-content-matches-from? store five-id nil)))
  ;; Test a string matching the name of an interned object in the store.
  (let [[store friend-id] (add-element store jane-id
                                       `(~(id->object joe-id nil)
                                         (~o5 :order)))]
    (is (current-content-matches-from? store friend-id "Joe"))
    (is (not (current-content-matches-from? store friend-id "Jane"))))
  ;; Test uninterned objects.
  (let [common-elements [`(~'nothing (~name-label)
                           `(~o5 :order))
                          `(~link-type)]
        ;; Make two objects that differ only in a non-semantic element
        ;; and one object that differs from them semantically
        common-object1 (make-tree-object (conj common-elements `(~o1 :order)))
        common-object2 (make-tree-object (conj common-elements `(~o2 :order)))
        longer-object (make-tree-object
                       (conj common-elements `(~o1 :order) `(5 (~o4 order))))
        [s1 common-id1] (add-element store joe-id `(~common-object1))
        [s2 common-id2] (add-element s1 joe-id `(~common-object2))
        [store longer-id] (add-element s2 joe-id `(~longer-object))]
    (let [[store anything-id] (add-element store joe-id 'anything)
          [store nothing-id] (add-element store joe-id 'nothing)
          [store empty-id] (add-element store joe-id "")
          [store a-id] (add-element store joe-id "A")]
      ;; "" in place of 'anything or 'nothing
      (is (current-content-matches-from? store anything-id ""))
      (is (current-content-matches-from? store nothing-id ""))
      (is (not (current-content-matches-from? store nothing-id "\"\"")))
      ;; A pair of double quotes in place of ""
      (is (current-content-matches-from? store empty-id "\"\""))
      (is (not (current-content-matches-from? store a-id "\"\"")))
      ;; A universal header matching something random
      (is (current-content-matches-from? store common-id1 "\u00A0...")))))

(deftest do-set-content-test
  ;; Joe is not a selector, so a blank becomes 'nothing.
  (let [new-store (do-set-content store
                                  (assoc stub-args
                                         :subject-ids [(:item-id joe-age)]
                                         :from "45" :to ""))]
    (is (= (id->source new-store (:item-id joe-age))
           'nothing)))
  ;; Jane is a selector, so a blank becomes 'anything.
  (let [new-store (do-set-content store
                                  (assoc stub-args
                                         :subject-ids [(:item-id jane-age)]
                                         :from "45" :to ""))]
    (is (= (id->source new-store (:item-id jane-age))
           'anything)))
  ;; A blank set into new subjects keeps them, with the blank content
  ;; appropriate to whether each is a selector, even though the blank
  ;; matches what the client showed.
  (let [[s1 [joe-elem-id jane-elem-id]]
        (create-possible-selector-entities
         `(~'anything) [joe-id jane-id] [joe-id jane-id] :after false store)
        new-store (do-set-content s1 (assoc stub-args
                                            :subject-ids [joe-elem-id
                                                          jane-elem-id]
                                            :from "" :to "  "
                                            :new-subjects true))]
    (is (= (id->source new-store joe-elem-id) 'nothing))
    (is (= (id->source new-store jane-elem-id) 'anything))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids
                [nil [joe-elem-id jane-elem-id]]}))
    ;; Without new subjects, the same blank is no change.
    (is (nil? (do-set-content s1 (assoc stub-args
                                        :subject-ids [joe-elem-id
                                                      jane-elem-id]
                                        :from "" :to "  ")))))
  ;; Text set into a reverse element makes an object to hold it.
  (let [[empty-reverse-link-store link-id]
        (add-element store joe-id
                     (make-tree-element 'nothing [`(~o5 :order)] :reverse))
        reverse-id (make-reverse-item-id link-id)]
    ;; With a template that allows anything, the object has just the
    ;; text, besides the link that holds the object.
    (let [new-store (do-set-content empty-reverse-link-store
                                    (assoc stub-args
                                           :subject-ids [reverse-id]
                                           :from "" :to "Fred"
                                           :template 'anything))
          object (content (id->element reverse-id new-store))]
      (is (entity/object? object))
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object ["Fred" `(~joe)]))))
      (is (check (:ephemeral-data new-store)
                 {:following-selection-by-ids [nil [reverse-id]]})))
    ;; With a template whose object has an element that allows
    ;; anything, that element gets the text.
    (let [new-store (do-set-content
                     empty-reverse-link-store
                     (assoc stub-args
                            :subject-ids [reverse-id]
                            :from "" :to "42"
                            :template (list (make-tree-object
                                             [`(~'anything (~age-label))
                                              "x"]))))
          object (content (id->element reverse-id new-store))]
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object
                                [`(42 (~age-label)) "x" `(~joe)])))))
    ;; With a template whose object has no such element, a new
    ;; unlabeled element gets the text.
    (let [new-store (do-set-content
                     empty-reverse-link-store
                     (assoc stub-args
                            :subject-ids [reverse-id]
                            :from "" :to "Fred"
                            :template (list (make-tree-object ["x"]))))
          object (content (id->element reverse-id new-store))]
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object ["Fred" "x" `(~joe)]))))))
  ;; Text set into a virtual element that was just created holding a
  ;; new object goes into the object, rather than replacing it.
  (let [joe-link (make-tree-element joe [] :reverse)
        set-in-new-object
        (fn [object-template to]
          (let [template (list object-template)
                [s1 [elem-id]] (create-possible-selector-entities
                                template [joe-id] [joe-id] :after false store)
                new-store (do-set-content s1 (assoc stub-args
                                                    :subject-ids [elem-id]
                                                    :from "" :to to
                                                    :virtual true
                                                    :template template))]
            [(content (id->element elem-id new-store)) new-store]))
        selected-ids (fn [new-store]
                       (let [[client-id select-ids]
                             (get-in new-store [:ephemeral-data
                                                :following-selection-by-ids])]
                         select-ids))]
    ;; The only empty slot gets the text, even though it has a label,
    ;; and is selected.
    (let [[object new-store] (set-in-new-object
                              (make-tree-object
                               [`(~'anything (~age-label)) "x"])
                              "42")
          slot (first (matching-elements `(42 (~age-label)) object))]
      (is (entity/object? object))
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object
                                [`(42 (~age-label)) "x" joe-link]))))
      (is (check (selected-ids new-store) [(:item-id slot)])))
    ;; With no empty slot, a new unlabeled element gets the text, and
    ;; is selected.
    (let [[object new-store] (set-in-new-object (make-tree-object ["x"])
                                                "42")
          new-element (first (matching-elements 42 object))]
      (is (entity/object? object))
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object [42 "x" joe-link]))))
      (is (check (selected-ids new-store) [(:item-id new-element)])))
    ;; With several empty slots, the one with no elements of its own
    ;; gets the text.
    (let [[object] (set-in-new-object
                    (make-tree-object [`(~'anything (~age-label)) 'anything])
                    "42")]
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object
                                [`(~'nothing (~age-label)) 42 joe-link])))))
    ;; An element already holding the text is chosen over an empty
    ;; slot, so nothing changes, but that element is selected.
    (let [[object new-store] (set-in-new-object
                              (make-tree-object [42 'anything]) "42")
          holder (first (matching-elements 42 object))]
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object [42 'nothing joe-link]))))
      (is (check (selected-ids new-store) [(:item-id holder)])))
    ;; The text is parsed as a number before being compared.
    (let [[object] (set-in-new-object (make-tree-object [47 'anything])
                                      " 47 ")]
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object [47 'nothing joe-link])))))
    ;; Two quotation marks stand for the empty string, which an
    ;; element already holds.
    (let [[object] (set-in-new-object (make-tree-object ["" 'anything])
                                      "\"\"")]
      (is (check (entity->canonical-semantic object)
                 (canonicalize (make-tree-object ["" 'nothing joe-link]))))))
  ;; Test doing nothing when the old doesn't match.
  (let [new-store (do-set-content store
                                  (assoc stub-args
                                         :subject-ids [(:item-id joe-age)]
                                         :from "47" :to "46"))]
    (is (= (id->source (or new-store store) (:item-id joe-age))
           45)))
  ;; Test updating multiple ids
  (let [new-store (do-set-content store
                                  (assoc stub-args
                                         :subject-ids [(:item-id jane-age)
                                                       (:item-id joe-age)]
                                         :from "45" :to ""))]
    (is (= (id->source new-store (:item-id joe-age))
           'nothing))
    (is (= (id->source new-store (:item-id jane-age))
           'anything)))
  ;; Blanking a non-selector that holds a label object is a delete.
  (let [arguments (assoc stub-args
                         :subject-ids [(:item-id joe-age-label)]
                         :from "age" :to "")
        new-store (do-set-content store arguments)]
    (is new-store)
    (is (= new-store (do-delete store arguments))))
  ;; Test that setting a column to 'anything does nothing.
  (let [[store columns-id] (add-isolated-element
                            store
                            (mark-template-as-selector
                             `(~'anything :column-headers
                               (~'anything (~name-label (~o1 :order))
                                (~o1 :order)))))
        columns (id->entity columns-id store)
        column1 (first (matching-elements `(~'anything (~name-label))
                                          columns))
        name-header (first (matching-elements `(~name-label) column1))
        new-store (do-set-content store
                                  (assoc stub-args
                                         :subject-ids [(:item-id name-header)]
                                         :from "name" :to ""))]
    (is (= (id->source (or new-store store) (:item-id name-header))
           (:item-id name-label))))
  ;; Giving a selector object's generic name real content makes it
  ;; uniquely identified, so a non-selector object with the name and
  ;; the selector's semantics replaces it, in its holder, and the new
  ;; name is selected.
  (let [[s1 name-id] (add-element store jane-id
                                  (add-elements-to-entity
                                   (mark-template-as-selector
                                    `(~'anything (~name-label)))
                                   [`(~o5 :order)]))
        holder-id (first (source->ids s1 jane-id))
        new-store (do-set-content s1 (assoc stub-args
                                            :subject-ids [name-id]
                                            :from "" :to "Fred"))
        fred (find-object-by-name new-store "Fred" (make-tree-object []))]
    (is (not (id-known-object? new-store jane-id)))
    (is (not (object-selector? fred)))
    (is (check (map semantic-to-tree (semantic-elements fred))
               (as-set [`("Fred" (~(in-different-store name-label new-store)))
                        '("Jane") '("female")
                        `(45 (~(in-different-store age-label new-store)))])))
    (is (= (id->source new-store holder-id) (:item-id fred)))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids
                [nil [(:item-id (label->element fred name-label))]]})))
  ;; A reverse element's content is the target of its link. Setting it
  ;; to text makes a new object holding the text, and re-points the
  ;; target to that object.
  (let [[s1 holder-id] (add-element store joe-id
                                    (list (id->object jane-id store)))
        [s _] (add-element s1 holder-id `(~unused-orderable :order))
        reverse-holder-id (make-reverse-item-id holder-id)
        new-store (do-set-content s (assoc stub-args
                                           :subject-ids [reverse-holder-id]
                                           :from "Joe" :to "x"))
        new-target (id->target new-store holder-id)]
    (is (object-id? new-target))
    (is (not= new-target joe-id))
    (is (= (count (matching-elements "x" (id->entity new-target new-store)))
           1))
    (is (= (id->source new-store holder-id) jane-id))
    ;; Setting it to a named object re-points the target to that object.
    (let [new-store (do-set-content
                     s (assoc stub-args
                              :subject-ids [reverse-holder-id]
                              :template (list (make-tree-object
                                               `((~'nothing (~name-label)))))
                              :from "Joe" :to "Fred"))
          new-target (id->target (or new-store s) holder-id)]
      (is (some? new-store))
      (is (object-id? new-target))
      (is (not= new-target joe-id))
      (is (= (label->content (id->entity new-target (or new-store s))
                             name-label)
             "Fred"))
      (is (= (id->source (or new-store s) holder-id) jane-id))))
  ;; A transparent element holding an object with only a generic name
  ;; loses its mark when its content becomes text, and when the object
  ;; is given a real name.
  (let [[s0 object-id] (add-object
                        store (make-tree-object [`(~'nothing (~name-label))]))
        object (id->object object-id s0)
        [s1 holder-id] (add-element s0 joe-id
                                    (list object forward-transparent-mark))
        [s2 other-holder-id] (add-element
                              s1 jane-id
                              (list object forward-transparent-mark))
        name-id (:item-id (first (matching-elements 'nothing object)))]
    (is (not (transparent?
              (id->entity holder-id
                          (do-set-content s2 (assoc stub-args
                                                    :subject-ids [holder-id]
                                                    :from "" :to "text"))))))
    (let [renamed (do-set-content s2 (assoc stub-args
                                            :subject-ids [name-id]
                                            :from "" :to "Fred"))]
      (is (not (transparent? (id->entity holder-id renamed))))
      (is (not (transparent? (id->entity other-holder-id renamed)))))))

(deftest set-object-reference-content-test
  (let [header-id (first header-ids)
        bare-template (list (make-tree-object `((~'nothing (~name-label)))))
        run (fn [subject-ids to]
              (set-object-reference-content
               store {:subject-ids subject-ids :template bare-template
                      :from "" :to to}))]
    ;; A generic name on a selector makes a selector object, with a
    ;; selector name element.
    (let [new-store (run [header-id] "")
          object (content (id->entity header-id new-store))
          name-element (first (label->elements object name-label))]
      (is (object-id? (id->source new-store header-id)))
      (is (object-selector? object))
      (is (= (content name-element) 'anything))
      (is (forward-selector? name-element)))
    ;; A non-generic name on a selector makes a non-selector object.
    (let [new-store (run [header-id] "Fred")
          object (content (id->entity header-id new-store))]
      (is (uniquely-identified-object? object))
      (is (not (object-selector? object)))
      (is (not (forward-selector?
                (first (label->elements object name-label))))))
    ;; A generic name gives each subject its own object, marked as a
    ;; selector when that subject is.
    (let [label-id (:item-id joe-age-label)
          new-store (run [header-id label-id] "")
          header-object (content (id->entity header-id new-store))
          label-object (content (id->entity label-id new-store))]
      (is (object-id? (id->source new-store label-id)))
      (is (not= (:item-id header-object) (:item-id label-object)))
      (is (object-selector? header-object))
      (is (not (object-selector? label-object)))
      (is (= (content (first (label->elements label-object name-label)))
             'nothing)))
    ;; A template whose generic name is 'anything, as a label template
    ;; has, gives the object only the name that was set.
    (let [label-id (:item-id joe-age-label)
          template (list (make-tree-object `((~'anything (~name-label)))))
          new-store (set-object-reference-content
                     store {:subject-ids [label-id] :template template
                            :from "" :to "Fred"})
          names (label->elements (content (id->entity label-id new-store))
                                 name-label)]
      (is (= (map content names) ["Fred"])))
    ;; Nothing is done when no subject's content matches from.
    (is (nil? (do-set-content
               store (assoc stub-args
                            :subject-ids [header-id] :template bare-template
                            :from "wrong" :to ""))))
    ;; Nothing is done when the component has sub-components.
    (is (nil? (do-set-content
               store {:subject-ids [(:item-id joe-age)]
                      :from "45" :to "x"
                      :component (atom {:id->subcomponent
                                        {:sub (atom {})}})}))))
  ;; A column header just created from a virtual is not kept if its
  ;; content leaves it vacuous, but is kept with other content.
  (let [[s1 [header-id]] (create-possible-selector-entities
                          column-header-template [headers-id]
                          [(last header-ids)] :after false store)
        set-header (fn [to]
                     (do-set-content s1 (assoc stub-args
                                               :subject-ids [header-id]
                                               :from "" :to to
                                               :new-subjects true)))]
    (is (nil? (set-header "")))
    (is (= (id->source (set-header "x") header-id) "x"))))

(deftest do-set-content-named-object-test
  ;; This tests the whole path from rendering dom, getting its action data,
  ;; and doing a set content to a new object.
  (let [;; First, set up a store with two objects, Fred and Sally, and with
        ;; an element holding Fred.
        [s1 fred-oid order] (update-add-object-with-order
                             (add-universal-objects (new-element-store))
                             (make-tree-object `(("Fred" (~name-label)) "foo"))
                             initial :after false)
        [s1 container-id] (add-isolated-element s1 "container")
        [s2 fred-holder-id order] (update-add-element-with-order-and-ephemeral
                                   s1 container-id
                                   `(~(id->object fred-oid s1))
                                   initial :after false)
        [store sally-oid order] (update-add-object-with-order
                                 s2
                                 (make-tree-object `(("Sally" (~name-label))))
                                 order :after false)
        sally-name (label->element (id->entity sally-oid store) name-label)
        sally-name-id (:item-id sally-name)
        ;; We include an empty name in the templates, to make sure
        ;; that is handled correctly.
        bare-template (make-tree-object `[(~'nothing (~name-label))])
        foo-template (make-tree-object `[(~'nothing (~name-label)) "foo"])
        ;; Now, render the nesting doms: the holding element, the
        ;; object inside, and its name.
        holder-dom-spec {:relative-id fred-holder-id
                         :width 2.0
                         :template `(~foo-template)
                         :get-action-data default-get-action-data
                         :render-dom render-item-DOM-R}
        holder-dom (render-item-DOM-R holder-dom-spec store)
        [_ object-dom-spec] holder-dom
        object-dom ((:render-dom object-dom-spec) object-dom-spec store)
        [_ name-dom-spec] object-dom
        ;; Now, walk the nested doms to get the action data. 
        holder-component-atom (atom {:dom-specification holder-dom-spec})
        object-component-atom (atom {:dom-specification object-dom-spec})
        name-component-atom (atom {:dom-specification name-dom-spec})
        holder-action-data (update-action-data-for-component
                            holder-component-atom {}
                            :set-content store)
        object-action-data (update-action-data-for-component
                            object-component-atom holder-action-data
                            :set-content store)
        name-action-data (update-action-data-for-component
                            name-component-atom object-action-data
                            :set-content store)
        ;; And set up a function to run setting the name.
        run-set-name (fn [from to template]
                       (let [action-data
                             (assoc name-action-data
                                    :template template
                                    :from from
                                    :to to
                                    :session-state session-state)]
                         (-> (do-set-content store action-data)
                             (normalize-handler-response store))))]
    
    ;; Test changing Fred to Sally.
    (let [[new-store for-client] (run-set-name
                                  "Fred" "Sally" `(~bare-template))]
      (is (= (id->source new-store fred-holder-id) sally-oid))
      (is (= (dissoc-in new-store
                        [:ephemeral-data :following-selection-by-ids])
             (update-source store fred-holder-id sally-oid)))
      (is (check (:ephemeral-data new-store)
                 {:following-selection-by-ids [nil [sally-name-id]]})))

    ;; Test changing Fred to Sally, with a template that requires more.
    ;; Also test the template being an element.
    (let [[new-store for-client] (run-set-name "Fred" "Sally" `(~foo-template))]
      (is (check (object-semantic-to-tree (id->object sally-oid new-store))
                 (as-set (make-tree-object `(("Sally" (~(in-different-store
                                                         name-label new-store)))
                                             ("foo"))))))
      (is (check (:ephemeral-data new-store)
                    {:following-selection-by-ids [nil [sally-name-id]]})))

    ;; Test changing Fred to Fred.
    (let [[new-store for-client] (run-set-name "Fred" "Fred" `(~foo-template))]
      (is (= new-store store)))

    ;; Test changing Fred to fred.
    (let [[new-store for-client] (run-set-name "Fred" "fred" `(~foo-template))]
      (is (= new-store store)))

    ;; Test no change if the from field is wrong;
    (let [[new-store for-client] (run-set-name "Joe" "Sally" `(~foo-template))]
      (is (= new-store store)))
    
    ;; Test changing to an object that had to be created.
    (let [[new-store for-client] (run-set-name "Fred" "Bob" `(~foo-template))
          [_ [new-name-id]] (:following-selection-by-ids
                             (:ephemeral-data new-store))
          new-object-id (id->target new-store new-name-id)
          new-object (id->entity new-object-id new-store)]
      (is (= (id->source new-store new-name-id) "Bob"))
      (is (= (id->source new-store fred-holder-id) new-object-id))
      (is (check (map semantic-to-tree (semantic-elements new-object))
                 (as-set [`("Bob" (~(in-different-store name-label new-store)))
                          '("foo")]))))

    ;; Test changing to a blank name. The new object gets just the
    ;; template's one blank name, rather than a second one.
    (let [[new-store for-client] (run-set-name "Fred" "" `(~foo-template))
          [_ [new-name-id]] (:following-selection-by-ids
                             (:ephemeral-data new-store))
          new-object-id (id->target new-store new-name-id)
          new-object (id->entity new-object-id new-store)
          new-name-label (in-different-store name-label new-store)]
      (is (= (id->source new-store fred-holder-id) new-object-id))
      (is (check (map semantic-to-tree (semantic-elements new-object))
                 (as-set [`(~'nothing (~new-name-label)) '("foo")]))))))

(deftest do-add-twin-test
  (let [new-store (do-add-twin store
                               (assoc stub-args
                                      :subject-ids [(:item-id joe-age)
                                                    (:item-id jane-age)]
                                      :template '(anything 5)))
        new-jane (id->entity jane-id new-store)
        new-joe (id->entity joe-id new-store)]
    (is (check (canonicalize (object-semantic-to-tree new-joe))
               (canonicalize
                (make-tree-object
                 `(("Joe" (~name-label)) "male" "married"
                   (~'nothing 5)
                   (45 (~age-label))
                   (39 (~age-label)
                       ("doubtful" "confidence")))))))
    (is (check (canonicalize (object-semantic-to-tree new-jane))
               (canonicalize
                (make-tree-object
                 `("Jane" "female"
                   (~'anything 5)
                   (45 (~age-label)))))))
    (let [new-joe-element (first (matching-elements 'nothing new-joe))
          new-jane-element (first (matching-elements 'anything new-jane))]
      (is (check (:ephemeral-data new-store)
                 {:following-selection-by-ids
                  [nil (as-set [(:item-id new-joe-element)
                                (:item-id new-jane-element)])]})))))

(deftest do-add-element-test
  (let [new-store (do-add-element store
                                  (assoc stub-args
                                         :subject-ids [(:item-id joe-age)
                                                       (:item-id jane-age)]))
        new-jane-age (id->entity (:item-id jane-age) new-store)
        new-joe-age (id->entity (:item-id joe-age) new-store)]
    (is (check (entity->canonical-semantic new-joe-age)
               (canonicalize `(45 (~age-label) ~'nothing))))
    ;; Jane is a selector, so the added element is 'anything.
    (is (check (entity->canonical-semantic new-jane-age)
               (canonicalize `(45 (~age-label) ~'anything))))
    (let [new-joe-element (first (matching-elements 'nothing new-joe-age))
          new-jane-element (first (filter #(= (content %) 'anything)
                                          (semantic-elements new-jane-age)))]
      (is (check (:ephemeral-data new-store)
                 {:following-selection-by-ids
                  [nil (as-set [(:item-id new-joe-element)
                                (:item-id new-jane-element)])]}))))
  ;; Nothing is added to new subjects, but they are selected.
  (is (check (do-add-element store (assoc stub-args
                                          :subject-ids [(:item-id joe-age)]
                                          :new-subjects true))
             (assoc-in store [:ephemeral-data :following-selection-by-ids]
                       [nil [(:item-id joe-age)]]))))

(deftest do-reverse-direction-test
  (let [[s0 object-id] (add-object store (make-tree-object ["x"]))
        [s1 holder-id] (add-element s0 joe-id
                                    (list (id->object object-id s0)
                                          forward-transparent-mark))
        [s2 nothing-id] (add-element s1 joe-id 'nothing)
        new-store (do-reverse-direction
                   s2 (assoc stub-args
                             :subject-ids [holder-id
                                           (make-reverse-item-id nothing-id)
                                           (:item-id joe-age)]))]
    ;; A link between two objects is swapped, and its transparent mark
    ;; moves to the reverse direction.
    (is (= (id->target new-store holder-id) object-id))
    (is (= (id->source new-store holder-id) joe-id))
    (is (not (transparent? (id->entity holder-id new-store))))
    (is (transparent?
         (id->entity (make-reverse-item-id holder-id) new-store)))
    ;; A link between an object and a symbol is swapped.
    (is (= (id->target new-store nothing-id) 'nothing))
    (is (= (id->source new-store nothing-id) joe-id))
    ;; A link whose source is a primitive is left alone.
    (is (= (id->target new-store (:item-id joe-age)) joe-id))
    (is (= (id->source new-store (:item-id joe-age)) 45))
    ;; The swapped links are selected as seen from their subjects' new
    ;; directions.
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids
                [nil [(make-reverse-item-id holder-id) nothing-id]]})))
  ;; An object subject whose past subject is a link stands for that
  ;; link.
  (let [[s0 object-id] (add-object store (make-tree-object ["x"]))
        [s1 holder-id] (add-element s0 joe-id
                                    (list (id->object object-id s0)))
        new-store (do-reverse-direction
                   s1 (assoc stub-args
                             :subject-ids [object-id]
                             :past-subject-ids [[holder-id] [joe-id]]))]
    (is (= (id->target new-store holder-id) object-id))
    (is (= (id->source new-store holder-id) joe-id))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids
                [nil [(make-reverse-item-id holder-id)]]})))
  ;; Does nothing if no subject is a link that can be swapped.
  (is (nil? (do-reverse-direction
             store (assoc stub-args
                          :subject-ids [joe-id (:item-id joe-age)])))))

(deftest do-add-label-test
  ;; Test for adding a label when there is more than one subject id.
  (let [new-store (do-add-label store
                                (assoc stub-args
                                       :subject-ids [(:item-id joe-age)
                                                     (:item-id jane-age)]))
        new-jane-age (id->entity (:item-id jane-age) new-store)
        new-joe-age (id->entity (:item-id joe-age) new-store)
        generic-label (all-presumed-interned-in-different-store
                       (replace-non-selector-anythings-with-nothing
                        label-object-template)
                       new-store)
        ;; Jane is a selector, so its label keeps 'anything.
        selector-label (all-presumed-interned-in-different-store
                        label-object-template
                        new-store)]
    (is (check (entity->canonical-semantic new-joe-age)
               (canonicalize `(45 (~age-label)
                                  (~generic-label)))))
    (is (check (entity->canonical-semantic new-jane-age)
               (canonicalize `(45 (~age-label)
                                  (~selector-label)))))
    (let [new-joe-element (first (matching-elements `(~generic-label)
                                                    new-joe-age))
          new-jane-element (first (matching-elements `(~selector-label)
                                                     new-jane-age))]
      (is (check (:ephemeral-data new-store)
                 {:following-selection-by-ids
                  [nil (as-set [(:item-id new-joe-element)
                                (:item-id new-jane-element)])]}))))
  ;; Test that adding a label to a label does nothing.
  (let [result (do-add-label store
                             (assoc stub-args
                                    :subject-ids [(:item-id joe-age-label)]))]
    (is (not result))))

(deftest do-make-name-test
  ;; Adds a name-label element to a subject that is an element whose
  ;; target is an object and whose content is a string, making the
  ;; subject a name of that object.
  (let [new-store (do-make-name store
                                (assoc stub-args
                                       :subject-ids [(:item-id joe-male)]))
        new-joe-male (id->entity (:item-id joe-male) new-store)
        new-name (first (matching-elements `(~name-label) new-joe-male))]
    (is (check (entity->canonical-semantic new-joe-male)
               (canonicalize `("male" (~name-label)))))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids [nil [(:item-id new-name)]]})))
  ;; Adds a blank name element to a subject that is an object.
  (let [new-store (do-make-name store
                                (assoc stub-args
                                       :subject-ids [joe-id]))
        new-joe (id->entity joe-id new-store)
        new-name (first (matching-elements `(~'nothing (~name-label))
                                           new-joe))]
    (is (check (entity->canonical-semantic new-name)
               (canonicalize `(~'nothing (~name-label)))))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids [nil [(:item-id new-name)]]})))
  ;; Does nothing to an element whose target is an object but whose
  ;; content is not a string or 'anything.
  (is (not (do-make-name store
                         (assoc stub-args
                                :subject-ids [(:item-id joe-age)]))))
  ;; Naming a selector object makes it uniquely identified, so a
  ;; non-selector object with the name replaces it, with its
  ;; 'anythings become 'nothing, and the new name is selected.
  (let [jane-name-id (:item-id (first (matching-elements "Jane" jane)))
        blanked (do-set-content store (assoc stub-args
                                             :subject-ids [(:item-id jane-age)]
                                             :from "45" :to ""))
        _ (is (= (id->source blanked (:item-id jane-age)) 'anything))
        new-store (do-make-name blanked (assoc stub-args
                                               :subject-ids [jane-name-id]))
        new-jane (find-object-by-name new-store "Jane" (make-tree-object []))]
    (is (not (id-known-object? new-store jane-id)))
    (is (not (object-selector? new-jane)))
    (is (check (map semantic-to-tree (semantic-elements new-jane))
               (as-set [`("Jane" (~(in-different-store name-label new-store)))
                        '("female")
                        `(~'nothing (~(in-different-store age-label
                                                           new-store)))])))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids
                [nil [(:item-id (label->element new-jane name-label))]]})))
  ;; Naming an object held by a transparent element removes the mark.
  (let [[s0 object-id] (add-object store
                                   (make-tree-object [`("x" (~o3 :order))]))
        object (id->object object-id s0)
        [s1 holder-id] (add-element s0 joe-id
                                    (list object forward-transparent-mark))
        x-id (:item-id (first (matching-elements "x" object)))
        new-store (do-make-name s1 (assoc stub-args
                                          :subject-ids [x-id]))]
    (is (not (transparent? (id->entity holder-id new-store)))))
  ;; Naming a table's row condition would make it identify one object,
  ;; rather than describe rows, so the change is abandoned, and
  ;; nothing is selected.
  (let [row-condition-id (id->source store (table-row-condition-id
                                             table-id store))
        [s1 x-id] (add-element store row-condition-id
                               (add-elements-to-entity
                                (mark-template-as-selector "Fred")
                                [`(~o5 :order)]))
        new-store (do-make-name s1 (assoc stub-args :subject-ids [x-id]))]
    (is (= new-store s1))))

(deftest do-make-object-test
  ;; When the argument is the content of an element (its subject is the
  ;; element link), set the element's content to a new object. A virtual
  ;; element is handled the same way, since its element has already been
  ;; created by the action data getter.
  (let [new-store (do-make-object store
                                 (assoc stub-args
                                        :subject-ids [(:item-id joe-age)]
                                        :template 'anything))
       new-content-id (id->source new-store (:item-id joe-age))]
    (is (object-id? new-content-id))
    ;; It is a fresh object, not one that was already in the store.
    (is (not (id-known-object? store new-content-id)))
    (is (id-known-object? new-store new-content-id))
    ;; The old content moved into it.
    (is (seq (matching-elements 45 (id->entity new-content-id new-store))))
    ;; Joe is not a selector, so the element becomes transparent.
    (is (transparent? (id->entity (:item-id joe-age) new-store)))
    ;; The new content is queued to be selected.
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids [nil [new-content-id]]})))
  ;; Jane is a selector, so the new object and its element are
  ;; selectors, and the subject does not become transparent.
  (let [new-store (do-make-object store
                                 (assoc stub-args
                                        :subject-ids [(:item-id jane-female)]
                                        :template 'anything))
        new-object (id->object (id->source new-store (:item-id jane-female))
                               new-store)]
    (is (object-selector? new-object))
    (is (forward-selector? (first (matching-elements "female" new-object))))
    (is (not (transparent? (id->entity (:item-id jane-female) new-store)))))
  ;; Does nothing when the content is a name.
  (let [age-name (first (label->elements age-label name-label))]
    (assert (= (content age-name) "age"))
    (is (not (do-make-object store
                            (assoc stub-args
                                   :subject-ids [(:item-id age-name)])))))
  ;; With the generic template, a name's content moves into a new
  ;; object, as its name, and the subject stops being a name. The new
  ;; object is fresh, not the object the name was a name of.
  (let [joe-name-id (:item-id (first (label->elements joe name-label)))
        ;; The new object takes its order from the subject.
        [s _] (add-element store joe-name-id `(~unused-orderable :order))
        new-store (do-make-object s
                                 (assoc stub-args
                                        :subject-ids [joe-name-id]
                                        :template 'anything))
        new-content-id (id->source new-store joe-name-id)
        new-object (id->entity new-content-id new-store)]
    (is (object-id? new-content-id))
    (is (not (id-known-object? s new-content-id)))
    (is (check (object-semantic-to-tree new-object [joe-name-id])
               (make-tree-object
                [`("Joe" (~(in-different-store name-label new-store)))])))
    (is (empty? (label->elements (id->entity joe-id new-store) name-label)))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids [nil [new-content-id]]})))
  ;; With any other template, nothing is done for a non-blank primitive.
  (is (nil? (do-make-object store
                            (assoc stub-args
                                   :subject-ids [(:item-id joe-age)]
                                   :template (make-tree-object ["x"])))))
  ;; Does nothing when the subject is not an element.
  (is (not (do-make-object store
                          (assoc stub-args
                                 :subject-ids [(:item-id age-label)]))))
  ;; A reverse element's content is the target of its link. Making an
  ;; object for it sets the target to the new object.
  (let [[s1 holder-id] (add-element store joe-id
                                    (make-tree-element 'anything nil :reverse))
        [s _] (add-element s1 holder-id `(~unused-orderable :order))
        new-store (do-make-object s (assoc stub-args
                                           :subject-ids [(make-reverse-item-id
                                                          holder-id)]))
        new-content-id (id->target new-store holder-id)]
    (is (object-id? new-content-id))
    (is (not (id-known-object? s new-content-id)))
    (is (id-known-object? new-store new-content-id))
    (is (= (id->source new-store holder-id) joe-id))
    (is (check (:ephemeral-data new-store)
               {:following-selection-by-ids [nil [new-content-id]]}))))

(deftest empty-content?-test
  (let [[s1 anything-id] (add-isolated-element (new-element-store) 'anything)
        [s2 nothing-id] (add-isolated-element s1 'nothing)
        [s3 empty-id] (add-isolated-element s2 "")
        [s4 full-id] (add-isolated-element s3 "x")
        ;; An element of a link, so its object content has no reverse
        ;; elements.
        [store object-id] (add-element
                           s4 full-id (make-tree-element (make-tree-object [])
                                                         []))]
    (is (empty-content? store anything-id))
    (is (empty-content? store nothing-id))
    (is (empty-content? store empty-id))
    (is (not (empty-content? store full-id)))
    (is (empty-content? store object-id))))

(deftest do-delete-test
  (let [new-store (do-delete store
                             {:subject-ids [(:item-id joe-age)
                                            (:item-id jane-age)]})
        new-jane (id->entity jane-id new-store)
        new-joe (id->entity joe-id new-store)]
    ;; The deleted ages held content, so they are blanked rather than
    ;; removed: to 'nothing for Joe (not a selector) and to 'anything
    ;; for Jane (a selector).
    (is (check (canonicalize (object-semantic-to-tree new-joe))
               (canonicalize
                (make-tree-object
                 `(("Joe" (~name-label)) "male" "married"
                   (39 (~age-label)
                       ("doubtful" "confidence"))
                   (~'nothing (~age-label)))))))
    (is (check (canonicalize (object-semantic-to-tree new-jane))
               (canonicalize
                (make-tree-object
                 `("Jane" "female"
                   (~'anything (~age-label))))))))
  ;; With :complete-entity, the same ages are removed rather than blanked.
  (let [new-store (do-delete store
                             {:subject-ids [(:item-id joe-age)
                                            (:item-id jane-age)]
                              :complete-entity true})
        new-jane (id->entity jane-id new-store)
        new-joe (id->entity joe-id new-store)]
    (is (check (canonicalize (object-semantic-to-tree new-joe))
               (canonicalize
                (make-tree-object
                 `(("Joe" (~name-label)) "male" "married"
                   (39 (~age-label)
                       ("doubtful" "confidence")))))))
    (is (check (canonicalize (object-semantic-to-tree new-jane))
               (canonicalize
                (make-tree-object
                 `("Jane" "female"))))))
  ;; When the template requires an object as content, the element is
  ;; removed rather than blanked.
  (let [new-store (do-delete store
                             {:subject-ids [(:item-id joe-age)]
                              :template (list (make-tree-object []))})
        new-joe (id->entity joe-id new-store)]
    (is (check (canonicalize (object-semantic-to-tree new-joe))
               (canonicalize
                (make-tree-object
                 `(("Joe" (~name-label)) "male" "married"
                   (39 (~age-label)
                       ("doubtful" "confidence"))))))))
  ;; Test that deleting the only element of a column does nothing.
  (let [[store columns-id] (add-isolated-element
                            store
                            `(~'anything :column-headers ~forward-selector-mark
                              (~'anything
                               (~name-label (~o1 :order))
                               (~o1 :order))))
        columns (id->entity columns-id store)
        column1 (first (matching-elements `(~'anything (~name-label))
                                          columns))
        name-header (first (matching-elements `(~name-label) column1))
        new-store (do-delete store
                             {:subject-ids [joe-id
                                            (:item-id name-header)]})]
    (is (not (id-known-object? new-store joe-id)))
    (is (id-valid-link? new-store (:item-id name-header))))
  ;; On a virtual, a subject with a forward element that would be
  ;; displayed (one that is semantic and whose content is not a
  ;; universal object) stops the delete from doing anything.
  (is (nil? (do-delete store {:subject-ids [(:item-id joe-age)]
                              :virtual true})))
  ;; On a virtual, a subject whose only semantic element has a
  ;; universal object as content is still acted on (here, blanked).
  (let [joe-name-id (:item-id (first (label->elements joe name-label)))
        new-store (do-delete store {:subject-ids [joe-name-id]
                                    :virtual true})]
    (is (= (content (id->entity joe-name-id new-store)) 'nothing)))
  ;; Anonymous objects are removed from the previous subjects that
  ;; held them, which are kept, with empty content and their other
  ;; elements intact.
  (let [[s1 holder-id] (add-element store joe-id
                                    `(~(make-tree-object '("Fred" 1))
                                      (~age-label)))
        object-id (id->source s1 holder-id)
        [s holder2-id] (add-element s1 joe-id (list (id->object object-id s1)))
        new-store (do-delete s {:subject-ids [object-id]
                                :past-subject-ids [[holder-id]]})]
    (is (id-valid-link? new-store holder-id))
    (is (= (content (id->entity holder-id new-store)) 'nothing))
    (is (= (count (semantic-elements (id->entity holder-id new-store))) 1))
    ;; The other holder wasn't a previous subject, so it keeps the
    ;; object, which therefore survives.
    (is (= (id->source new-store holder2-id) object-id))
    (is (id-known-object? new-store object-id))
    ;; With both holders as previous subjects, the object goes too.
    (let [new-store (do-delete s {:subject-ids [object-id]
                                  :past-subject-ids [[holder-id holder2-id]]})]
      (is (= (content (id->entity holder2-id new-store)) 'nothing))
      (is (not (id-known-object? new-store object-id))))
    ;; But if the template calls for an object, the holders go too.
    (let [new-store (do-delete s {:subject-ids [object-id]
                                  :past-subject-ids [[holder-id]]
                                  :template (list (make-tree-object ["x"]))})]
      (is (not (id-valid-link? new-store holder-id)))
      (is (not (id-valid-link? new-store holder2-id)))
      (is (not (id-known-object? new-store object-id)))))
  ;; An object held by a reverse element is removed from it,
  ;; leaving the element with 'nothing as content.
  (let [[s1 object-id] (add-object store (make-tree-object ["Fred"]))
        [s holder-id] (add-element s1 joe-id
                                   (make-tree-element
                                    (id->object object-id s1)
                                    [`(~o5 :order)] :reverse))
        new-store (do-delete s {:subject-ids [object-id]
                                :past-subject-ids
                                [[(make-reverse-item-id holder-id)]]})]
    (is (id-valid-link? new-store holder-id))
    (is (= (id->target new-store holder-id) 'nothing))
    (is (= (id->source new-store holder-id) joe-id))
    (is (not (id-known-object? new-store object-id))))
  ;; Deleting through a reverse id with non-trivial content blanks the
  ;; content to 'nothing, keeping the link and both objects.
  (let [[s holder-id] (add-element store joe-id
                                   (list (id->object jane-id store)))
        new-store (do-delete s {:subject-ids [(make-reverse-item-id
                                               holder-id)]})]
    (is (id-valid-link? new-store holder-id))
    (is (= (id->target new-store holder-id) 'nothing))
    (is (= (id->source new-store holder-id) jane-id))
    (is (id-known-object? new-store joe-id))
    (is (id-known-object? new-store jane-id)))
  ;; Deleting through a reverse id whose link's target is a symbol
  ;; removes the link.
  (let [[s holder-id] (add-element store joe-id '((:reverse anything)))
        new-store (do-delete s {:subject-ids [(make-reverse-item-id
                                               holder-id)]})]
    (is (not (id-valid-link? new-store holder-id)))
    (is (id-known-object? new-store joe-id))))

(deftest unidentified-object-in-selectors-test
  ;; A column header holds the named object Fred. Removing Fred's name
  ;; makes the header hold a selector object approximating him instead.
  ;; This uses a starting store, whose table is held by a rooted tab.
  (let [persons-store (starting-store "Persons")
        tab (first (matching-items tab-query persons-store))
        headers-id (table-column-headers-id (:item-id (tab-topic tab))
                                            persons-store)
        header-id (:item-id (first (semantic-elements
                                    (id->entity headers-id persons-store))))
        [s1 fred-id] (add-object persons-store
                                 (make-tree-object
                                        [`("Fred" (~name-label) (~o4 :order))
                                         `("male" (~o5 :order))
                                         `(~o5 :order)]))
        fred-name-id (:item-id (label->element (id->object fred-id s1)
                                               name-label))
        s2 (update-source s1 header-id fred-id)
        generic-name (fn [new-store]
                       `(~'anything (~(in-different-store name-label
                                                          new-store))))
        ;; A function checking that an object made to replace Fred as
        ;; the content of header-id has the given name elements, plus
        ;; the expected other element matching Fred's.
        check-replacement
        (fn [new-store name-elements]
          (let [new-content (id->object (id->source new-store header-id)
                                        new-store)]
            (is (not= (:item-id new-content) fred-id))
            (is (object-selector? new-content))
            (is (check (map semantic-to-tree (selector-elements new-content))
                       (as-set (concat name-elements ['("male")]))))))]
    ;; Deleting the whole name element. Fred, with nothing holding him,
    ;; is removed.
    (let [new-store (do-delete s2 {:subject-ids [fred-name-id]
                                   :complete-entity true})]
      (check-replacement new-store [])
      (is (not (id-known-object? new-store fred-id))))
    ;; Deleting the name's content blanks it. Fred's blank name doesn't
    ;; make him a root, so he is removed.
    (let [new-store (do-delete s2 {:subject-ids [fred-name-id]})]
      (check-replacement new-store [(generic-name new-store)])
      (is (not (id-known-object? new-store fred-id))))
    ;; Setting the name to blank.
    (let [new-store (do-set-content s2 (assoc stub-args
                                              :subject-ids [fred-name-id]
                                              :from "Fred" :to ""))]
      (check-replacement new-store [(generic-name new-store)])
      (is (not (id-known-object? new-store fred-id))))))

(deftest do-delete-tab-test
  (let [[s _] (add-isolated-element
               store (list unused-orderable :unused-orderable))
        [s tab1-id] (add-at-end-of-tabs s (tab-object-template nil nil))
        [s tab2-id] (add-at-end-of-tabs s (tab-object-template nil nil))
        ;; Deleting an unnamed tab targets the tab itself.
        new-store (do-delete s {:subject-ids [tab2-id] :tab-id tab2-id
                                :virtual true})]
    (is (not (id-known-object? new-store tab2-id)))
    (is (= (map :item-id (matching-items tab-query new-store)) [tab1-id]))
    ;; The only tab can't be deleted.
    (is (nil? (do-delete new-store {:subject-ids [tab1-id] :tab-id tab1-id
                                    :virtual true})))))

(deftest do-open-in-new-window-test
  ;; When the subject's target is a symbol, the subject itself is opened.
  (let [[s holder-id] (add-element store joe-id '((:reverse anything)))
        session-state {:client-state (make-map-reporter {:root-id nil})}]
    (is (check (do-open-in-new-window s {:subject-ids [holder-id]
                                         :session-state session-state})
               {:store s
                :open (str "?root=" (id->string holder-id))}))))

(deftest do-open-in-new-tab-test
  ;; When the subject's target is a symbol, the subject itself becomes
  ;; the topic of a new tab, which becomes the root.
  (let [[s holder-id] (add-element store joe-id '((:reverse anything)))
        [s _] (add-isolated-element s (list unused-orderable :unused-orderable))
        session-state {:client-state (make-map-reporter {:root-id nil})
                       :url-path "foo"}
        {new-store :store :keys [root-id set-url]}
        (do-open-in-new-tab s {:subject-ids [holder-id]
                               :session-state session-state})
        tab (first (matching-items tab-query new-store))]
    (is (= root-id (:item-id tab)))
    (is (= set-url (str "foo?root=" (id->string (:item-id tab)))))
    (is (= (:item-id (tab-topic tab)) holder-id))))

(deftest do-add-row-test
  (let [first-header-id (first header-ids)
        new-store (do-add-row store
                              {:target-key ["jane" "jane-age"]
                               :table-id table-id
                               :row-id jane-id
                               :column-ids [first-header-id]
                               :client-id (relative-ids->client-id
                                           [table-id jane-id first-header-id])})
        row-pattern (pattern->term-query
                     (make-tree-object row-condition-elements))
        rows (matching-items row-pattern store)
        new-rows (matching-items row-pattern new-store)]
    (is (= (count new-rows)
           (+ 1 (count rows))))
    (let [new-id (first (clojure.set/difference (set (map :item-id new-rows))
                                                (set (map :item-id rows))))]
      (is (check (client-id->relative-ids
                  (:following-selection (:ephemeral-data new-store)))
                 [table-id new-id first-header-id])))))

(deftest do-add-column-test
  (let [first-header-id (first header-ids)
        new-store (do-add-column store
                                 {:target-key ["jane" "jane-age"]
                                  :table-id table-id
                                  :column-ids [first-header-id]
                                  :row-id jane-id
                                  :client-id (relative-ids->client-id
                                              [table-id jane-id
                                               first-header-id])})
        new-table-entity (id->entity table-id new-store)
        new-headers-entity (first (label->elements new-table-entity
                                                   :column-headers))
        new-headers (semantic-elements new-headers-entity)]
    (is (= (count new-headers)
           (+ 1 (count header-ids))))
    (let [new-id (first (clojure.set/difference (set (map :item-id new-headers))
                                                (set header-ids)))]
      (is (check (client-id->relative-ids
                  (:following-selection (:ephemeral-data new-store)))
                 [table-id jane-id new-id])))))

()
(deftest do-delete-row-test
  (let [result (do-delete-row store
                              {:target-key ["jane" "jane-age"]
                               :table-id table-id
                               :row-id jane-id})
        [new-store client-data] (normalize-handler-response result store)
        row-condition (pattern->term-query
                       (make-tree-object row-condition-elements))
        rows (matching-items row-condition store)
        new-rows (matching-items row-condition new-store)]
    (is (= (count new-rows)
           (- (count rows) 1)))))

(deftest do-delete-column-test
  (let [table-entity (id->entity table-id store)
        headers-entity (first (label->elements table-entity :column-headers))
        headers (semantic-elements headers-entity)
        first-header-id (:item-id (first headers))
        result (do-delete-column store
                                 {:target-key ["jane" "jane-age"]
                                  :table-id table-id
                                  :column-ids [first-header-id]})
        [new-store client-data] (normalize-handler-response result store)
        new-table-entity (id->entity table-id new-store)
        new-headers-entity (first (label->elements new-table-entity
                                                   :column-headers))
        new-headers (semantic-elements new-headers-entity)]
    (is (= (count new-headers)
           (- (count headers) 1)))
    ;; Make sure that an attempt to delete two columns does nothing.
    (let [second-header-id (:item-id (first headers))
          result (do-delete-column store
                              {:target-key ["jane" "jane-age"]
                               :table-id table-id
                               :column-ids [first-header-id second-header-id]})
          [new-store client-data] (normalize-handler-response result store)
          new-headers-entity (id->entity headers-id new-store)
          new-headers (semantic-elements new-headers-entity)]
      (is (= (count new-headers)
             (count headers))))))

(deftest do-selected-test
  (let [ms (new-mutable-store store)  ; We use a new mutable store,
                                      ; so we don't mess up the starting one.
        queue (make-priority-task-queue 0)
        cd (make-calculator-data queue)
        manager (make-dom-manager ms cd)
        ss (assoc session-state :store ms :dom-manager manager)]
    (add-root-dom manager {:relative-id :Larry
                           :render-dom (fn [& _] [:div])
                           :get-action-data [get-id-action-data :Larry]})
    (let [for-client (do-selected ms ss "Larry")]
      (is (nil? for-client)))))

(deftest do-undo-redo-test
  (let [preceding-client-id "preceding-client-id"
        following-client-id "following-client-id"
        ms (new-mutable-store store)
        initial-store (current-store ms)
        ;; Create an undoable state with :preceding-selection and
        ;; :following-selection set.
        _ (store-update! ms
                   (fn [s]
                     (-> (update-equivalent-undo-point s false)
                         (update-source (:item-id joe-age) 56)
                         (assoc :ephemeral-data
                                {:preceding-selection preceding-client-id
                                 :following-selection following-client-id}))))
        following-store (current-store ms)]
    ;; do-undo should select the :preceding-selection from before the undo.
    (is (check (do-undo ms nil) {:select preceding-client-id}))
    (is (= (current-store ms) initial-store))
    ;; No more history to undo, so do-undo returns nil.
    (is (nil? (do-undo ms nil)))
    (is (= (current-store ms) initial-store))
    ;; do-redo should select the :following-selection from after the redo.
    (is (check (do-redo ms nil) {:select following-client-id}))
    (is (= (current-store ms) following-store))
    ;; No more future to redo, so do-redo returns nil.
    (is (nil? (do-redo ms nil)))
    (is (= (current-store ms) following-store))))

(defn make-session-state-with-joe-child
  "Return a session state on a new mutable store for the test store,
  with a dom manager whose root component shows joe, and holds a child
  component with the given properties."
  [child-component-properties]
  (let [queue (make-priority-task-queue 0)
        cd (make-calculator-data queue)
        mutable-store (new-mutable-store store)
        manager (make-dom-manager mutable-store cd)
        session-state {:session-ephemeral-id ephemeral-id
                       :dom-manager manager
                       :store mutable-store
                       :client-state (make-map-reporter {:last-action nil})}]
    (add-root-dom
     manager
     {:relative-id :root
      :get-action-data [get-id-action-data :root]
      :render-dom
      (fn [spec store]
        [:div [:component
               {:relative-id joe-id
                :get-action-data [get-id-action-data joe-id]
                :render-dom (fn [spec store]
                              [:div [:component
                                     child-component-properties]])}]])})
    session-state))

(deftest do-contextual-action-test
  (let [joe-client-id (relative-ids->client-id [:root joe-id])
        virtual-client-id (relative-ids->client-id [:root joe-id :virtual])
        {mutable-store :store :as session-state}
        (make-session-state-with-joe-child
         {:relative-id :virtual
          :virtual true
          :template 'anything
          :render-dom (fn [spec store] [:div])
          :get-action-data get-virtual-action-data})
        ;; A handler that records its arguments and makes no changes.
        arguments (atom nil)
        capture-handler (fn [store args] (reset! arguments args) nil)]
    (with-redefs [get-contextual-handler (constantly capture-handler)]
      ;; A subject that is already in the store is not new.
      (do-contextual-action mutable-store session-state
                            [:set-content joe-client-id])
      (is (check (select-keys @arguments [:subject-ids :new-subjects])
                 {:subject-ids [joe-id]}))
      ;; A subject that the action data instantiated for a virtual
      ;; component is new.
      (do-contextual-action mutable-store session-state
                            [:set-content virtual-client-id])
      (is (not (id-known? store (first (:subject-ids @arguments)))))
      (is (check (select-keys @arguments [:new-subjects])
                 {:new-subjects true})))))

(deftest do-actions-test
  (let [joe-age-id (:item-id joe-age)
        joe-client-id (relative-ids->client-id
                       [:root joe-id])
        joe-age-client-id (relative-ids->client-id
                           [:root joe-id joe-age-id])
        {mutable-store :store :as session-state}
        (make-session-state-with-joe-child
         {:relative-id joe-age-id
          :render-dom (fn [spec store]
                        [:div 45])
          :get-action-data [get-id-action-data
                            joe-age-id]})]
    (let [for-client (do-actions
                      mutable-store session-state
                      [[:set-content joe-age-client-id
                        :from 45 :to "56"]])
          new-store (current-store mutable-store)]
      (is (= (id->source new-store joe-age-id) 56))
      (is (check for-client
                 {:select nil
                  :select-by-ids [joe-age-client-id [joe-age-id]]
                  :if-selected [joe-age-client-id]}))
      (is (check (:ephemeral-data new-store)
                 {:following-selection-by-ids [joe-age-client-id [joe-age-id]]
                  :preceding-selection joe-age-client-id}))
      ;; TODO: Once we support selected, check that undo and redo ask
      ;; for the old selection.

      ;; Check undo.
      (let [for-client (do-actions mutable-store session-state [[:undo]])])
      (is (check (current-store mutable-store)
                 (assoc store :modified-ids #{})))
      ;; Check redo.
      (do-actions mutable-store session-state [[:redo]])
      (is (check (current-store mutable-store) new-store))
      (is (= (:following-selection-by-ids
              (:ephemeral-data (current-store mutable-store)))
             [joe-age-client-id [joe-age-id]])))))
