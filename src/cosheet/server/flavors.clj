(ns cosheet.server.flavors
  (:require
   (cosheet
    [canonical :refer [canonicalize]]
    [entity :refer [object? element? label-element? reverse? primitive?
                    non-type-object? presumed-interned-object? tree-entity?
                    interned-object? id->entity presumed-identified-object?
                    content all-elements forward-elements entity-direction
                    content->elements label->content link-type object-type
                    make-tree-element make-tree-object make-tree-id
                    make-tree-object-copying-id add-elements-to-entity
                    make-conflux-tree-object conflux-tree-object-id
                    conflux-tree-object? non-conflux-tree-object?
                    conflux-uninterned-object?
                    convert-unneeded-conflux-tree-objects
                    identity-post-fn threaded-traverse
                    repetition-avoiding-threaded-traverse
                    mutable-entity? store-item-id in-different-store
                    stored-entity? label->forward-elements
                    label->reverse-elements]]
    [store :refer [id-known?]]
    [query :refer [make-not-query make-variable-query special-form?
                   variable-query? variable-name variable-qualifier
                   variable-reference]]
    [category-change-calculator :refer [category-change-R]]
    [reporter-macros :refer [let-R]])
   (cosheet.server
    [order-utils :refer [ordered-entities]])))

;;; Entities can have various "flavors". These are interpretations
;;; defined in terms of the basic entity structure. There are three
;;; flavors, and an entity can have more than one of them:
;;;   * Semantic: The entity can participate in a match of a user
;;;     query.
;;;   * Selector: The entity describes a user query, not part of the
;;;     world model.
;;;   * Transparent: The entity is an element whose content is an
;;;     object that should be expanded in the UI when the element is
;;;     displayed in the forward direction.

;;; There is another set of weaker "flavors" that describe ways
;;; entities may be used: queries, pattern, template, and generic.
;;; There are handled later in this file.

;;; This file handles the flavor of entities. But changing flavors in
;;; the store is handled by model_utils.

;;; Semantic flavor

;;; For purposes of comparing two entities, not all of their elements
;;; matter. In particular, order information, or other information
;;; about how to display the elements, is considered irrelevant for
;;; matching a condition. We call the elements that do matter the
;;; semantic elements.

;;; Specifically, an object is semantic unless it is marked with
;;; :non-semantic, and an element is semantic unless it is marked with
;;; :non-semantic, or its content is non-semantic or is something the
;;; user can't enter, like an order or a keyword.

;;; Note that this test depends on direction: the content of a reverse
;;; element is the link's target. So a link whose source is a
;;; non-semantic object is non-semantic seen from its target, but seen
;;; from its source it is a reverse element whose content is the
;;; target, and so is semantic if the target is a semantic object.

;;; Once an element is put in the store, if will have an :order
;;; element if it is semantic. But is possible for a store object to
;;; have an :order element even if it is non-semantic. (This happens
;;; with tabs.)

(defn semantic-element?
  "Return true if an element counts as semantic information. An element
  whose content is an object marked :non-semantic does not."
  [immutable-entity]
   (let [cont (content immutable-entity)]
     (or (string? cont)
         (number? cont)
         (= cont 'anything)
         (= cont 'nothing)
         (and (object? cont)
              (empty? (content->elements cont :non-semantic))))))

(defn make-non-semantic-tree-object
  "Make the tree representation of an object with the given elements
  that is marked as non-semantic."
  [elements]
  (make-tree-object (cons :non-semantic elements)))

(defn semantic-elements
  "Return the elements of an entity that are semantic."
  [immutable-entity]
  (filter semantic-element? (all-elements immutable-entity)))

(defn semantic-label-elements
  "Return the semantic elements of an entity that are labels."
  [entity]
  (filter #(and (label-element? %) (semantic-element? %))
          (all-elements entity)))

(defn semantic-non-label-elements
  "Return the semantic elements of an entity that are not labels."
  [entity]
  (filter #(and (not (label-element? %)) (semantic-element? %))
          (all-elements entity)))

(defn internal-semantic-to-tree
  "Make a tree form of the entity that includes only its semantic
  information. Interned objects encountered during the traversal are
  not expanded; they appear as references. elements-fn is called on
  each entity to obtain its semantic elements and their order."
  [entity elements-fn]
  (letfn [(pre-fn [_ e _ conflux-tree-possible]
            (cond (and (object? e) (not (presumed-interned-object? e)))
                  [(make-tree-object (elements-fn e))
                   ;; The traversal may have made a conflux-tree-object.
                   true]
                  
                  (element? e)
                  [(make-tree-element
                    (content e) (elements-fn e) (entity-direction e))
                   conflux-tree-possible]
                  
                  :else
                  [e conflux-tree-possible]))]
    (let [[tree conflux-tree-possible]
          (repetition-avoiding-threaded-traverse
           entity pre-fn identity-post-fn false)]
      (cond-> tree
        conflux-tree-possible convert-unneeded-conflux-tree-objects))))

(defn remove-elements-fn
  "Given a function from an entity to its elements, and a seq of element
  ids, return a function that calls it and removes the elements with
  those ids, ignoring direction on both sides."
  [elements-fn element-ids-to-remove]
  (if (seq element-ids-to-remove)
    (let [ids-to-remove (set (map store-item-id element-ids-to-remove))]
      (fn [entity]
        (remove #(ids-to-remove (store-item-id (:item-id %)))
                (elements-fn entity))))
    ;; There is nothing to remove, so as an optimization, we return
    ;; the elements function unchanged.
    elements-fn))

(defn semantic-to-tree
  "Given an immutable entity, make a list representation of the
  semantic information of the entity. If element-ids-to-exclude is
  given, omit any semantic elements whose ids are in it."
  ([immutable-entity]
   (semantic-to-tree immutable-entity nil))
  ([immutable-entity element-ids-to-exclude]
   (internal-semantic-to-tree
    immutable-entity
    (remove-elements-fn semantic-elements element-ids-to-exclude))))

(defn entity->canonical-semantic
  "Return the canonical form of the semantic information for the entity.
  Only works on immutable entities."
  [entity]
  (canonicalize (semantic-to-tree entity)))

(defn orderable-entity?
  "Return whether this entity should get an order position."
  [entity]
  (and (semantic-element? entity) (not (keyword? (content entity)))))

(defn ordered-semantic-elements
  "Return the semantic elements of an entity, in the order that the
  :order information calls for."
  [immutable-entity]
  (ordered-entities (semantic-elements immutable-entity)))

(defn ordered-semantic-to-tree
  "Given an immutable entity, make a list representation of the
  semantic information of the entity, putting elements in the order that the
  :order information calls for. If element-ids-to-exclude is given,
  omit any semantic elements whose ids are in it."
  ([immutable-entity]
   (ordered-semantic-to-tree immutable-entity nil))
  ([immutable-entity element-ids-to-exclude]
   (internal-semantic-to-tree
    immutable-entity
    (remove-elements-fn ordered-semantic-elements element-ids-to-exclude))))

(defn object-semantic-to-tree
  "Given an immutable object, make a list representation of its semantic
  information, even if the object is identified. Put elements in the
  order that the :order information calls for. If element-ids-to-exclude
  is given, omit any semantic elements whose ids are in it."
  ;; internal-semantic-to-tree wouldn't expand an interned object, so
  ;; do the first expansion here and call internal-semantic-to-tree on
  ;; each of the resulting sub-elements.
  ([immutable-entity]
   (object-semantic-to-tree immutable-entity nil))
  ([immutable-entity element-ids-to-exclude]
   (let [elements-fn (remove-elements-fn ordered-semantic-elements
                                         element-ids-to-exclude)]
     (->> (elements-fn immutable-entity)
          (map #(internal-semantic-to-tree % elements-fn))
          make-tree-object))))

;;; Selector flavor

;;; Some entities are descriptions of user queries, rather than
;;; ordinary data. In particular, they should normally not be returned
;;; as the result of queries. For example, a table's row condition is
;;; an entity, which can be edited like any other, but it's
;;; description of query; it shouldn't be returned as one of the rows
;;; of its table. And even a sub-part of that row condition should
;;; normally not be returned for a query that would otherwise match
;;; it.

;;; These entities are called selectors. Since they are queries, all
;;; their parts will be semantic; that's what user queries search
;;; over. In the store, each item that is part of a query is marked
;;; with a special tag. A selector link only participates in the query
;;; in a single direction, and its tag indicates which direction that
;;; is. The tags and what their items represent are:
;;;    :object-selector, an object
;;;    :forward-selector, a forward element
;;;    :reverse-selector, a reverse element
;;; In addition, the item corresponding to the root of all of a query
;;; is marked with :query.

;;; The query consists of everything reachable from the root, by
;;; following selector links in the indicated directions, and
;;; continuing through contents that are uninterned objects (and which
;;; must be marked as selector). But the traversal does not proceed
;;; past primitives or named objects. Selector items are never allowed
;;; to connect to semantic items that are not selectors, except for
;;; named objects, which must not be selectors.

;;; The direction information allows resolving what would otherwise be
;;; ambiguous situations, like knowing which links connecting with an
;;; object are part of its entity in the query, vs which hold that
;;; entity in the query. And they allow finding the root entity of a
;;; query.

;;; While the elements of a query form a directed graph, that graph
;;; can still have sharing or loops. They indicate variables in the
;;; underlying query. The root of the query can be identified, even
;;; when when it occurs in a loop, by its :query tag.

;;; Selector marks may only be added when an entity is first created,
;;; never aftwerwards. And named objects may never be marked as
;;; selectors; if a selector object gains a name, a non-selector
;;; interned object is created, and replaces the selector object in
;;; the query.

;;; A query may be associated with follow-up queries, which are
;;; independent queries intended to match elements of the result of a
;;; query, whether or not those elements participated in the match of
;;; the main query. For example, the columns of a table are each
;;; follow-up queries of its row query, because they match elements of
;;; the row.

;;; There are two kinds of follow-up queries, depending on whether
;;; they match elements of the matches of the main query or match
;;; elements of the content of matches of the main query. A follow-up
;;; query is marked with :query, as well, but also has a
;;; :subsidiary-query, or content-subsidiary-query tag on its :query
;;; tag, indicating which kind of follow-up query it is. Follow-Up
;;; queries will always be elements, but they don't count as selector
;;; links of their main query. In other words, their selector markings
;;; belong to their query, not to the containing query. Further, no
;;; links, besides the follow-up query element itself, may go between
;;; the follow-up query and its main query.

;;; While user queries usually shouldn't match against selectors, they
;;; do need to when the user wants to edit many similar items with a
;;; single change. In case similar queries need to be edited too to
;;; keep matching the data items after user edits. For purposes of
;;; these matches, the direction of elements in a query is irrelevant,
;;; because the direction the user if viewing an element from doesn't
;;; have to be the same as the direction from which a query matches
;;; it. In addition these matches may span between a query and its
;;; follow-up query.

(def object-selector-mark
  "The element that marks an object as a selector."
  '(:object-selector))

(def forward-selector-mark
  "The element that marks a forward element as a selector."
  '(:forward-selector))

(def reverse-selector-mark
  "The element that marks a reverse element as a selector."
  '(:reverse-selector))

(def query-mark
  "The element that marks the root entity of a query."
  '(:query))

(defn selector-marking-elements
  "Return the entity's elements that are selector marks of any kind."
  [entity]
  (concat (content->elements entity :object-selector)
          (content->elements entity :forward-selector)
          (content->elements entity :reverse-selector)))

(defn object-selector?
  "Return whether the entity is an object marked as a selector."
  [entity]
  (and (object? entity)
       (seq (content->elements entity :object-selector))))

(defn forward-selector?
  "Return whether the entity is a forward element marked as a forward
  selector."
  [entity]
  (and (element? entity)
       (not (reverse? entity))
       (seq (content->elements entity :forward-selector))))

(defn reverse-selector?
  "Return whether the entity is a reverse element marked as a reverse
  selector."
  [entity]
  (and (element? entity)
       (reverse? entity)
       (seq (content->elements entity :reverse-selector))))

(defn selector?
  "Return whether the entity is a selector."
  [entity]
  (or (object-selector? entity)
      (forward-selector? entity)
      (reverse-selector? entity)))

(defn mark-template-as-selector
  "Return the template with a selector markings added to it and,
  recursively, to each of its semantic elements and non-identified,
  non-interned objects."
  [template]
  (if (primitive? template)
    ;; Our recursion doesn't touch primitives, because it will have
    ;; marked their holders as selectors. So if we start with a bare
    ;; primitive, we have to handle it specially.
    (make-tree-element template [forward-selector-mark])
    (convert-unneeded-conflux-tree-objects
     (first
      (repetition-avoiding-threaded-traverse
       template
       (fn [_ entity _ caller-data]
         (if (or (and (element? entity) (semantic-element? entity))
                 (and (object? entity)
                      (not (presumed-identified-object? entity))))
           [entity caller-data]
           [[:entity/do-not-process entity] caller-data]))
       (fn [_ assembled _ caller-data]
         [(add-elements-to-entity
           assembled [(cond (object? assembled) object-selector-mark
                            (reverse? assembled) reverse-selector-mark
                            :else forward-selector-mark)])
          caller-data])
       nil)))))

(defn replace-non-selector-anythings-with-nothing
  "Return the template with every 'anything value replaced by 'nothing,
  except that any selector entity is left unchanged. Cycles and
  objects reached by multiple paths are handled by
  repetition-avoiding-threaded-traverse."
  [template]
  (convert-unneeded-conflux-tree-objects
   (first
    (repetition-avoiding-threaded-traverse
     template
     (fn [_parent entity _ caller-data]
       [(cond (= entity 'anything) 'nothing
              (selector? entity) [:entity/do-not-process entity]
              :else entity)
        caller-data])
     identity-post-fn
     nil))))

(defn selector-elements
  "Return the semantic elements of an entity that are selectors."
  [entity]
  (concat (label->forward-elements entity :forward-selector)
          (label->reverse-elements entity :reverse-selector)))

(defn entity-with-only-selector-elements
  "Return a shallow tree copy of the entity holding only its selector
  elements."
  [entity]
  (if (object? entity)
    (make-tree-object (selector-elements entity))
    (make-tree-element (content entity)
                       (selector-elements entity)
                       (entity-direction entity))))

(defn selector-sub-entities
  "Returns the selector entities, starting from the given one, that are
  reachable via selectors. We include a starting entity that is an
  interned object, if it is also marked as a selector - presumably
  because it is in the process of getting its selector marking
  removed."
  [entity]
  (repetition-avoiding-threaded-traverse
   entity
   (fn [_ entity _ entities]
     (if (selector? entity)
       [(entity-with-only-selector-elements entity) (conj entities entity)]
       [:entity/omit entities]))
   nil
   []))

(defn selector-non-interned-sub-objects
  "Return the non-interned objects that are reachable from the
  starting-entity it via selectors. Don't include the starting-entity."
  [starting-entity]
  (repetition-avoiding-threaded-traverse
   starting-entity
   (fn [_ entity _ objects]
     (if (selector? entity)
       [(entity-with-only-selector-elements entity)
        (cond-> objects
          (and (stored-entity? entity)
               (object? entity)
               (not (interned-object? entity))
               (not= entity starting-entity))
          (conj entity))]
       [:entity/omit objects]))
   nil
   []))

(defn updating-selector-immutable
  "Return a reporter whose value is an immutable version of the mutable
  entity, like updating-immutable, but that also updates on a change
  inside any of the entity's selector sub-objects, since those can
  change its selector semantics."
  [entity]
  (if (mutable-entity? entity)
    (let [{:keys [item-id store]} entity
          id (store-item-id item-id)
          categories-fn (fn [immutable-store]
                          (cons id (when (id-known? immutable-store id)
                                     (->> (id->entity item-id immutable-store)
                                          selector-non-interned-sub-objects
                                          (map :item-id)))))]
      (let-R [immutable-store (category-change-R categories-fn store)]
        (in-different-store entity immutable-store)))
    entity))

(defn selector-to-tree
  "Like semantic-to-tree, but only includes entities that are
  selectors. If an object that isn't a selector is encountered as a
  content, it will appear in the tree, but with no elements."
  [immutable-entity]
  (internal-semantic-to-tree immutable-entity
                             (fn [entity]
                               (when (selector? entity)
                                 (selector-elements entity)))))

(defn ordered-selector-elements
  "Return the selector semantic elements of an entity, in the order that
  their :order information calls for."
  [entity]
  (ordered-entities (selector-elements entity)))

(defn selector-object-semantic-to-tree
  "Like object-semantic-to-tree, but only includes entities that are
  selectors."
  [immutable-entity]
  (->> (ordered-selector-elements immutable-entity)
       (map (fn [element]
              (internal-semantic-to-tree
               element
               (fn [entity] (when (selector? entity)
                              (ordered-selector-elements entity))))))
       make-tree-object))

;;; Transparency flavor

;;; The only entities that may be marked transparent are non-selector
;;; elements whose content is a non-interned object. A forward element
;;; is marked with a :forward-transparent mark, and a reverse element
;;; with a :reverse-transparent mark. (A mark for the other direction
;;; does not make an element transparent.)

;;; When a transparent element is displayed in the UI, the object that
;;; is its content should be expanded. (Displayed selectors also
;;; expand their non-interned object contents, without being
;;; transparent.)

(def forward-transparent-mark
  "The element that marks a forward element as transparent."
  '(:forward-transparent))

(def reverse-transparent-mark
  "The element that marks a reverse element as transparent."
  '(:reverse-transparent))

(defn transparent-mark-for
  "Return the transparent mark for the entity's direction."
  [entity]
  (if (reverse? entity) reverse-transparent-mark forward-transparent-mark))

(defn transparent-mark-elements
  "Return the entity's elements that are transparent marks for its
  direction."
  [entity]
  (content->elements entity (content (transparent-mark-for entity))))

(defn transparent-mark-elements-in-either-direction
  "Return the entity's elements that are transparent marks of either
  direction."
  [entity]
  (concat (content->elements entity (content forward-transparent-mark))
          (content->elements entity (content reverse-transparent-mark))))

(defn transparent?
  "Return whether the element is transparent: marked, for its direction,
  to show the object it holds expanded."
  [entity]
  (seq (transparent-mark-elements entity)))

(defn opposite-transparent-mark
  "Return the transparent mark for the direction opposite to that of the
  given transparent mark."
  [mark]
  (if (= (content mark) (content forward-transparent-mark))
    reverse-transparent-mark
    forward-transparent-mark))

(defn transparency-allowed-to?
  "Return true if an element that has the argument as its content is
  allowed to be made transparent."
  [entity]
  (and (object? entity)
       (not (presumed-identified-object? entity))))

(defn make-object-holders-transparent
  "Return the template with transparency added, for its direction, to
  each element that is not a selector and whose content is an object
  that permits it."
  [template]
  (convert-unneeded-conflux-tree-objects
   (first
    (repetition-avoiding-threaded-traverse
     template
     (fn [_ entity _ caller-data]
       [(if (selector? entity) [:entity/do-not-process entity] entity)
        caller-data])
     (fn [_ assembled _ caller-data]
       [(let [contents (content assembled)]
          (cond-> assembled
            (and (element? assembled)
                 (not (transparent? assembled))
                 (transparency-allowed-to? contents))
            (add-elements-to-entity [(transparent-mark-for assembled)])))
        caller-data])
     nil))))

;;; Root mark

;;; Objects in the store normally stay alive only while something
;;; leads to them. An object marked with :root stays alive on its own.

(def root-mark
  "The element that marks an object that stays alive on its own, rather
  than only while something leads to it."
  '(:root))

;;; Weaker flavors

;;; We have various list forms of entities for different purposes:
;;;      query: a form suitable for use as a query. It can have nils,
;;;             which means it can't be saved in the store. It may
;;;             include non-semantic information, like :order to
;;;             restrict what it matches.
;;;    pattern: a form of a query that can be saved in the store. It
;;;             uses 'anything for wildcards, where a query would have
;;;             nil. We need to distiguish wildcards from an empty
;;;             value, because the user might want to search for an
;;;             empty value, and the only natural way to express that
;;;             is with an empty value, distinct from a wildcard.
;;;  template:  the list form for the semantic content of a new item.
;;;             It may have 'anything as they are allowed in items.
;;;    generic: a pattern or template that has '??? to indicate values
;;;             that need to be filled in with unique strings.

(defn transform-pattern-toward-fixed-term
  "Given a pattern, alter it in accordance with the options. Specifically:
    * Replace 'anything by nil.
    * Replace conflux-tree-objects with reference variables. The first
      occurrence of a conflux gets a fresh name and a qualifier whose
      elements are the original conflux's elements; later occurrences
      use just the name. The caller-data is a map from conflux-id to
      variable name.
    * If require-not-type is true and an object is not a type, then
      require it not to have a link-type or object-type element, so it
      won't match those.
    * If require-semantic is true, make the pattern only match semantic
      items. There are two cases where a match could be non-semantic.
      Here they are, and how they are resolved.
         * An element with nil content: add a '(nil :order).
         * A non-interned object: add a (not :non-semantic). This also
           handles elements with content of a non-interned object.
      In addition, in this case, we don't want to match the universal
      objects. We add a '(nil :order) to avoid matching them."
  [pattern {:keys [require-not-type require-semantic] :as options}]
  (assert (tree-entity? pattern))
  (letfn [(pre-fn [_ entity _ conflux-map]
            (cond
              (= entity 'anything)
              [nil conflux-map]

              (conflux-tree-object? entity)
              (let [id (conflux-tree-object-id entity)]
                (if-let [cached-var (get conflux-map id)]
                  ;; Already encountered: substitute with the cached
                  ;; reference variable, which needs no further
                  ;; processing.
                  [[:entity/do-not-process cached-var] conflux-map]
                  ;; First encounter: store a qualifier-less reference
                  ;; variable in the map, to use when recursing into
                  ;; the conflux's elements, which might mention the
                  ;; same conflux id. They will turn into the
                  ;; qualifier for the variable, and that is the one
                  ;; place where variables with the same name don't
                  ;; have to repeat the qualifier.
                  [entity
                   (assoc conflux-map id
                          (make-variable-query (gensym "v") :reference true
                                               :form :object))]))

              :else
              [entity conflux-map]))
          (post-fn [original assembled _ conflux-map]
            (cond
              (element? original)
              (let [c (content assembled)
                    new-elements
                    (cond-> (or (forward-elements assembled) [])
                      (and (nil? c) require-semantic)
                      (concat ['(nil :order)]))]
                [(make-tree-element
                  c new-elements (entity-direction original))
                 conflux-map])

              (presumed-interned-object? original)
              [original conflux-map]

              (conflux-tree-object? original)
              ;; First encounter (back-references don't reach here):
              ;; assembled is the rebuilt conflux with post-recursion
              ;; elements. Build the qualifier from them, produce a
              ;; reference variable carrying that qualifier, and
              ;; record it in the map, to use for all occurrences of
              ;; the same conflux-id elsewhere.
              (let [id (conflux-tree-object-id original)
                    v-name (label->content (get conflux-map id)
                                           :cosheet.query/name)
                    qualifier (make-tree-object (all-elements assembled))
                    qualified-var (make-variable-query v-name
                                                  :qualifier qualifier
                                                  :reference true)]
                [qualified-var (assoc conflux-map id qualified-var)])

              (object? original)
              [(make-tree-object-copying-id
                original
                (cond-> (or (all-elements assembled) [])
                  (and require-not-type (non-type-object? original))
                  (concat [(make-not-query `(~link-type))
                           (make-not-query `(~object-type))])
                  require-semantic
                  (concat ['(nil :order)
                           (make-not-query '(:non-semantic))])))
               conflux-map]

              :else  ; primitive
              [assembled conflux-map]))]
    (let [[tree _] (repetition-avoiding-threaded-traverse
                    pattern pre-fn post-fn {})]
      tree)))

(defn selector->fixed-term
  "Convert the selector entity to a list, and change 'anything to nil."
  [selector-entity]
  (assert (selector? selector-entity) selector-entity)
  (-> selector-entity
      selector-to-tree
      (transform-pattern-toward-fixed-term {})))

(defn selector->fixed-term-with-negations
  "Given a selector entity, alter it to work as a query that assumes
  everything it is querying over is semantic. Specifically:
    * Replace 'anything by nil.
    * If an element is not a label, then require it to not match labels."
  [selector-entity]
  (assert (selector? selector-entity) selector-entity)
  (-> selector-entity
      selector-to-tree
      (transform-pattern-toward-fixed-term {:require-not-type true})))

(defn pattern->fixed-term-query
  "Given a pattern, alter it to work as a fixed-term query. Specifically:
    * Replace 'anything by nil.
    * If an element is not a label, require it not to not match labels.
    * Make it only match semantic items: add a '(nil :order) element to
      an element with nil content and to an object, and require a
      non-interned object not to have a :non-semantic element."
  [pattern]
  (transform-pattern-toward-fixed-term
   pattern {:require-not-type true :require-semantic true}))

(defn selector->fixed-term-query
  "Given an selector entity, turn it into a fixed-term query."
  [selector-entity]
  (assert (selector? selector-entity) selector-entity)
  (pattern->fixed-term-query (selector-to-tree selector-entity)))


(defn add-non-selector-to-fixed-term
  "Given a fixed-term pattern, return a pattern that additionally
  requires that the matched item not have the selector mark for its
  kind: the object mark if the pattern is an object, otherwise either
  element mark. This doesn't guarantee that no sub-entities of a
  selector are found. So callers to this should generally filter the
  results to make sure they are not selectors."
  [pattern]
  (add-elements-to-entity pattern
                          (map make-not-query
                               (if (object? pattern)
                                 [object-selector-mark]
                                 [forward-selector-mark
                                  reverse-selector-mark]))))

(defn fixed-term-to-template
  "Given a fixed-term, turn it into a template by removing any (nil :order),
  removing any negations, replacing any nil by the specified
  replacement (which defaults to 'anything) and turning
  reference variables into conflux tree objects.
  The first occurrence of a reference variable becomes a conflux tree
  object with a fresh identity and with elements matching the
  variable's qualifier; later occurrences of the same variable become
  conflux tree objects with that identity and no elements.
  A non-reference variable is replaced by its qualifier, if it has one,
  and otherwise by the replacement."
  ([query]
   (fixed-term-to-template query 'anything))
  ([query nil-replacement]
   (letfn [(pre-fn [_ entity _ conflux-map]
             (cond
               (variable-query? entity)
               (if (variable-reference entity)
                 (let [name (variable-name entity)]
                   (if-let [id (get conflux-map name)]
                     [(make-conflux-tree-object id []) conflux-map]
                     (let [id (make-tree-id (:next-number conflux-map))]
                       [(make-conflux-tree-object
                         id (all-elements (variable-qualifier entity)))
                        (-> conflux-map
                            (assoc name id)
                            (update :next-number inc))])))
                 [(or (variable-qualifier entity) nil-replacement) conflux-map])
               (nil? entity)
               [nil-replacement conflux-map]
               (and (element? entity)
                    (or (= entity '(nil :order)) (special-form? entity)))
               [:entity/omit conflux-map]
               true
               [entity conflux-map]))]
     (first
      (threaded-traverse
       query pre-fn identity-post-fn {:next-number 1})))))
