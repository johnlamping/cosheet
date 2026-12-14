(ns cosheet.store-utils
  (:require
   (cosheet
    [store :refer [add-link get-new-object-id
                   generic-primitive? item-id?
                   id-endpoint->value update-target update-source
                   name-label-id link-type-id object-type-id]]
    [entity :refer [element? object? stored-entity?
                    store-item-id reverse-id?
                    tree-entity?
                    uniquely-identified-object?
                    id-identified-object?
                    link-type-object? object-type-object? non-type-object?
                    conflux-tree-object? conflux-tree-object-id
                    content reverse? all-elements to-tree
                    in-different-store
                    label->elements content->elements
                    make-tree-object name-label link-type object-type]]
    [query :refer [matching-items extended-by?]]
    query-impl)))

;;; These are utilities for adding and removing elements and objects
;;; from the store.

(defn directed-id->content-value
  "Return the content of the entity with the given directed id: the
  target of its link for a reverse id, otherwise the source."
  [store directed-id]
  (id-endpoint->value store (store-item-id directed-id)
                      (if (reverse-id? directed-id) :target :source)))

(defn directed-id->subject-value
  "Return the subject of the entity with the given directed id: the
  source of its link for a reverse id, otherwise the target."
  [store directed-id]
  (id-endpoint->value store (store-item-id directed-id)
                      (if (reverse-id? directed-id) :source :target)))

(defn update-directed-id-content-value
  "Return the store updated so that directed-id->content-value returns the
  given value for the directed id."
  [store directed-id value]
  (let [id (store-item-id directed-id)]
    (if (reverse-id? directed-id)
      (update-target store id value)
      (update-source store id value))))

;;; The conflux-map threaded through the internal-* functions maps a
;;; conflux-tree-object's id to the item-id of the stored object made
;;; for it Then when a conflux-tree-object re-encountered that item-id
;;; is used, instead of making a duplicate object.

(declare internal-add-elements)

(defn template-type-test
  "Return a function that tests whether an object's type (link-type or
  object-type) matches that of the template."
  [template-object]
  (cond (link-type-object? template-object) link-type-object?
        (object-type-object? template-object) object-type-object?
        true non-type-object?))

(defn find-object-by-name
  "Find an object with the given name, and with the type that matches
   the template's type. Never finds an object if the name is generic."
  [store name template]
  (when (not (generic-primitive? name))
    (let [query (make-tree-object [`(~name (~name-label))])
          matches (matching-items query store)
          filtered (filter (template-type-test template) matches)]
      (when (seq filtered)
        (assert (= (count filtered) 1))
        (first filtered)))))

(defn- internal-add-object-with-given-elements
  "Allocate a new item-id for an object, record the template's
  conflux-id -> item-id in the conflux-map (when the template is a
  conflux-tree-object), then add the given elements to the new
  object. Return [store object-id conflux-map]."
  [store conflux-map template elements]
  (let [[store object-id] (get-new-object-id store)
        conflux-map (cond-> conflux-map
                      (conflux-tree-object? template)
                      (assoc (conflux-tree-object-id template) object-id))
        [store conflux-map] (internal-add-elements
                             store conflux-map object-id elements)]
    [store object-id conflux-map]))

(defn internal-get-or-make-object-by-name
  "Find or make an object with the given name, and satisfying the
  template. If an object is found that matches the name and template
  type, but doesn't satisfy the template, make a object.
  Threads the conflux-map.
  Return [store object-id conflux-map]."
  [store conflux-map name template]
  (assert (tree-entity? template))
  (assert (object? template) template)
  (if-let [object (let [object (find-object-by-name store name template)]
                    (when (extended-by? template object) object))]
    [store (:item-id object) conflux-map]
    (let [;; Remove any existing name in the template, replacing it
          ;; with the name we are looking for.
          pattern (-> (remove #(seq (content->elements % name-label))
                              (all-elements template))
                      (conj `(~name (~name-label)))
                      make-tree-object)]
      (internal-add-object-with-given-elements
       store conflux-map template (all-elements pattern)))))

(defn internal-add-object
  "Like add-object, but also thread and consult the conflux-map.
  Return [store object-id conflux-map]."
  [store conflux-map template]
  (assert (tree-entity? template))
  (assert (object? template) template)
  (cond (id-identified-object? template)
        [store (:item-id template) conflux-map]
        ;; Accept references to uniquely identified ids that are
        ;; already in the store.
        (and (stored-entity? template) (nil? (:store template)))
        (do (assert (uniquely-identified-object?
                     (in-different-store template store))
                    template)
            [store (:item-id template) conflux-map])
        (uniquely-identified-object? template)
        ;; The template doesn't have a string id, so it must have a name.
        (let [name (->> (label->elements template name-label)
                        (map content)
                        (remove generic-primitive?)
                        first)
              _ (assert name name)]
          (internal-get-or-make-object-by-name
           store conflux-map name template))
        true
        (internal-add-object-with-given-elements
         store conflux-map template (all-elements template))))

(defn add-object
  "Add an object to the store.
  But if it is uniquely identified and there is
  already one in the store, that satisfies its template, return that object.
  Likewise, if the template is a stored entity with a nil store, check
  that the store already has a uniquely identified object with the
  same id, and return the unmodified store and that id.
  Return the new store and the id of the object."
  [store template]
  (let [[store object-id _] (internal-add-object store {} template)]
    [store object-id]))

(defn internal-add-element
  "Like add-element, but also thread and consult the conflux-map.
  Return [store entity-link conflux-map]."
  [store conflux-map container-id template]
  (assert (not (stored-entity? template)) template)
  (assert (not (object? template)) template) ; Use add-object.
  (assert (not (element? (content template))) template)
  (let [element-content (content template)
        ;; A conflux-tree-object whose id has already been added
        ;; resolves to the same item-id.
        repeated-object-id (when (conflux-tree-object? element-content)
                             (let [id (conflux-tree-object-id element-content)]
                               (get conflux-map id)))
        ;; Look up or make the content, if needed
        [store content-endpoint-value conflux-map]
        (cond
          repeated-object-id
          [store repeated-object-id conflux-map]
          
          ;; If we have an expanded object, we need to make an instance of it.
          (and (object? element-content)
               (not (stored-entity? element-content)))
          (internal-add-object store conflux-map element-content)
          
          :else
          (let [content-representation (if (stored-entity? element-content)
                                         (:item-id element-content)
                                         element-content)]
            [store content-representation conflux-map]))
        ;; Add the link
        [store entity-link] (apply add-link store
                                   (if (reverse? template)
                                     [content-endpoint-value container-id]
                                     [container-id content-endpoint-value]))
        ;; Add the elements.
        [store conflux-map] (internal-add-elements
                             store conflux-map entity-link
                             (all-elements template))]
    [store entity-link conflux-map]))

(defn- internal-add-elements
  "Add the given elements, all to the given container, threading the
  conflux-map. Return [store conflux-map]."
  [store conflux-map container-id elements]
  (reduce (fn [[store conflux-map] element]
            (let [[store _ conflux-map]
                  (internal-add-element store conflux-map
                                        container-id element)]
              [store conflux-map]))
          [store conflux-map] elements))

(defn add-element
  "In the store, add an element matching the template to the containing
  entity with the given id.
  Return the new store and the id of the new element."
  [store container-id template]
  (when container-id (assert (item-id? container-id)))
  (let [[store entity-link _] (internal-add-element
                               store {} container-id template)]
    [store entity-link]))

(defn add-isolated-element
  "Add a new element whose target is a new empty object.
  Return the updated store and the id of the element."
  [store element]
  (let [[store object-id] (add-object store (make-tree-object []))]
    (add-element store object-id element)))

(defn add-universal-objects
  "Add the 'name', 'link-type', and 'object-type' objects to the store.
  Only the name-label object has a name; link-type and object-type
  are anonymous."
  [store]
  (let [[s1 _] (add-element store link-type-id `(~object-type))
        [s2 _] (add-element s1 object-type-id `(~object-type))
        [s3 _] (add-element s2 name-label-id `(~link-type))
        [s4 _] (add-element s3 name-label-id `("name" (~name-label)))]
    s4))

(defn link-type-object
  "Return the list representation of a link type object with the given name."
  [name]
  (make-tree-object [`(~name (~name-label)) `(~link-type)]))

(defn add-link-type-object
  "Add a label object with the given name to the store.
   Return the updated store and the id of the label object."
  [store name]
  (add-object store (link-type-object name)))

(defn object-type-object
  "Return the list representation of a link type object with the given name."
  [name]
  (make-tree-object [`(~name (~name-label)) `(~object-type)]))

(defn add-object-type-object
  "Add an object-type object with the given name to the store.
   Return the updated store and the id of the object-type object."
  [store name]
  (add-object store (object-type-object name)))

