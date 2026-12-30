(ns cosheet.server.model-utils
  (:require
   (cosheet
    [utils :refer [threaded-map
                   extract-first]]
    [orderable :refer [initial split]]
    [reporter-macros :refer [let-R]]
    [canonical :refer [canonicalize equivalent-primitives?]]
    [store :refer [new-element-store
                   update-source update-target id->source id->target
                   add-link remove-link declare-ephemeral-id
                   target->ids source->ids id-valid-link?
                   id-known-object?
                   item-id? link-id? object-id? interned-object-id?
                   generic-primitive?
                   target-label->ids get-new-object-id]]
    [entity :refer [object?
                    object-type-object? non-type-object? universal-object?
                    uniquely-identified-object? interned-object?
                    id-identified-object?
                    element? label-element? name-element? id->entity
                    content all-elements forward-elements entity-direction
                    reverse? reverse-id? store-item-id DirectedItemId
                    make-reverse-item-id named-object? label-object?
                    containing-elements replace-matching-contents
                    link-type object-type name-label
                    content->elements label->elements label->element
                    label->content
                    target-entity entity-key
                    make-tree-element make-tree-object primitive?
                    make-tree-object-copying-id make-tree-id
                    make-conflux-tree-object conflux-tree-object-id
                    conflux-tree-object? non-conflux-tree-object?
                    convert-unneeded-conflux-tree-objects
                    identity-post-fn
                    threaded-traverse
                    repetition-avoiding-threaded-traverse
                    add-elements-to-entity
                    entity-complexity stored-entity?
                    tree-entity? presumed-interned-object?
                    in-different-store]]
    [store-utils :refer [add-element add-object add-isolated-element
                         update-directed-id-content-value
                         find-object-by-name add-universal-objects
                         link-type-object object-type-object]]
    [query :refer [matching-items
                   make-not-query special-form? variable-query?
                   variable-name variable-qualifier variable-reference
                   make-variable-query
                   extended-by?]]
    [query-calculator :refer [matching-item-ids-R]])
   (cosheet.server
    [order-utils :refer [ordered-ids-R ordered-entities
                         order-element-for-item furthest-item]]
    [flavors :refer [semantic-element? orderable-entity? semantic-elements
                     internal-semantic-to-tree semantic-to-tree
                     selector? object-selector? reverse-selector?
                     forward-selector? object-selector-mark
                     forward-selector-mark query-mark root-mark
                     transparent? transparency-allowed-to?
                     transparent-mark-for transparent-mark-elements
                     transparent-mark-elements-in-either-direction
                     opposite-transparent-mark
                     mark-template-as-selector
                     make-object-holders-transparent
                     replace-non-selector-anythings-with-nothing
                     selector-object-semantic-to-tree
                     fixed-term-to-template
                     selector->simple-term
                     make-non-semantic-tree-object]])))

;;; Utilities that know about how information is encoded in terms of the store.

(def current-format 7)

;;; Creating new labels

(defn next-new-string
  "Given a string, return the next string."
  [string]
  (if (empty? string)
    "A"
    (let [prefix (subs string 0 (dec (count string)))
          end (last string)]
      (if (>= (int end) (int \Z))
        (str (next-new-string prefix) "A")
        (str prefix (char (inc (int end))))))))

(defn get-new-string
  "Given an immutable store, return a new short string of all cap letters
   that does not occur in the store, and an updated store that knows what
   the last new string was."
  [store]
  (let [last-string-item (first (matching-items
                                 '(nil :last-new-string) store))]
    (loop [last-new (when last-string-item (content last-string-item))]
      (let [next-new (next-new-string last-new)]
        (if (seq (matching-items next-new store))
          (recur next-new)
          [next-new
           (if last-string-item
             (update-source
              store (:item-id last-string-item) next-new)
             (first (add-object store (make-non-semantic-tree-object
                                       [root-mark
                                        `(~next-new :last-new-string)]))))])))))

(defn get-n-new-strings
  "Get n new strings"
  [store n]
  (reduce (fn [[strings store] _]
            (let [[new-string store] (get-new-string store)]
              [(conj strings new-string) store]))
          [[] store] (range n)))

(defn- minimal-named-object?
  "Return true if the semantic elements of the object with the given id
  are at most one name, plus any number of elements whose content is a
  universal object. That is, the object is as simple as it can be
  while having a name and being able to form labels."
  [store id]
  (let [elements (semantic-elements (id->entity id store))]
    (and (<= (count (filter name-element? elements)) 1)
         (every? (fn [element]
                   (or (name-element? element)
                       (universal-object? (content element))))
                 elements))))

(defn- has-object-type-label?
  "Return true if the object with the given id has an element whose
  content is a non-universal object-type object."
  [store id]
  (some (fn [element]
          (let [element-content (content element)]
            (and (object-type-object? element-content)
                 (not (universal-object? element-content)))))
        (forward-elements (id->entity id store))))

;;; Garbage collection

;;; Removing an entity must remove not just the one entity, but all
;;; entities that logically depend on it. When we remove an entity, we
;;; need to find all these dead entities, and then remove them.

;;; A link is dead if either of its endpoints is dead. An object is
;;; dead if it is the content of a transparent dead link and is not
;;; uniquely identified, or if it is not a root and no path of live
;;; elements leads to it from a root.

;;; A selector object is never a root. Neither is a universal object,
;;; although one is never deleted; it just doesn't support anything.
;;; For other objects, the roots are:
;;;   * objects marked :root
;;;   * objects with an object type that are not held transparently
;;;   * uniquely identified objects that are not label objects
;;;   * label objects with semantic elements beyond a single name and
;;;     universal objects

;;; Paths have two restrictions. They must:
;;;   * follow a selector element only in the direction of its mark.
;;;   * And leave a label object only in the forward direction
;;;    - because a label object should not support what it labels.
;;; Any other link may be followed in either direction.

(defn- held-transparently?
  "Return whether some link holds the object as the content it is
  transparent toward."
  [store object-id]
  (or (some #(transparent? (id->entity % store))
            (source->ids store object-id))
      (some #(transparent? (id->entity (make-reverse-item-id %) store))
            (target->ids store object-id))))

(defn- transparent-content-id
  "Return the id of the object the link is transparent toward, if any,
  unless that object is uniquely identified."
  [store link-id]
  (let [content (cond (transparent? (id->entity link-id store))
                      (id->source store link-id)
                      (transparent? (id->entity (make-reverse-item-id link-id)
                                                store))
                      (id->target store link-id))]
    (when (and (object-id? content)
               (not (uniquely-identified-object? (id->entity content store))))
      content)))

(defn- root-object?
  "Return whether the object is a root: one that can support other objects,
  including itself."
  [store object-id]
  (let [object (id->entity object-id store)]
    (cond (or (object-selector? object) (universal-object? object))
          false
          (label-object? object)
          (not (minimal-named-object? store object-id))
          :else
          (or (seq (content->elements object :root))
              (uniquely-identified-object? object)
              (and (has-object-type-label? store object-id)
                   (not (held-transparently? store object-id)))))))

(defn- object-id-supporting-reverse-link
  "Return the id of the link's source, if the support path may go from
  it to the link. Otherwise return nil."
  [store link-id]
  (let [source (id->source store link-id)]
    (when (and (object-id? source)
               (not (label-object? (id->entity source store)))
               ;; Not a selector point the wrong way.
               (not (selector? (id->entity link-id store))))
      source)))

(defn- link-next-support-candidates
  "Return the ids of the final objects that any paths that support the
  link with the given id will traverse: its source, if a path may go
  from there to the link, plus the first objects its target leads to."
  [store link-id]
  (let [source (object-id-supporting-reverse-link store link-id)
        target (id->target store link-id)
        from-target (cond (link-id? target)
                          (link-next-support-candidates store target)
                          (object-id? target)
                          [target])]
    (cond->> from-target
      source (cons source))))

(defn- object-next-support-candidates
  "Return the ids of the final objects that any paths that supports the
  object with the given id will traverse before reaching the object."
  [store object-id]
  (concat (keep #(object-id-supporting-reverse-link store %)
                (target->ids store object-id))
          (mapcat (fn [link-id]
                    (when ;; not a selector pointing the wrong way.
                        (not (selector? (id->entity
                                         (make-reverse-item-id link-id)
                                         store)))
                      (let [target (id->target store link-id)]
                        (cond (object-id? target)
                              [target]
                              (link-id? target)
                              (link-next-support-candidates store target)))))
                  (source->ids store object-id))))

(declare remove-dead resolve-to-check remove-dead-object)

;;; The following group of functions removes entities and everything
;;; that depends on them entities. They pass a state map holding:
;;;             :store  the store, updated as entities are removed
;;;          :to-check  objects whose support still needs checking
;;;   These next two are only updated during resolve-to-check:
;;;        :known-dead  objects known to be dead: either removed or their
;;;                     removal is in process
;;;     :alive-objects  objects known to be alive

(defn remove-entities-by-ids
  "Remove the entities with the given ids, and all their elements, with
  the garbage collection that follows done once for all of them."
  [store ids]
  (as-> {:store store
         :to-check #{}
         :known-dead (set ids)
         :alive-objects #{}}
        state
    ;; All the kills must happen before any support is checked, because
    ;; support checking can mark objects as alive. Otherwise, an object
    ;; that has support after one kill might be marked alive by support
    ;; checking, and the code wouldn't then notice that it was dead
    ;; after a subsequent kill.
    (reduce remove-dead state ids)
    ;; At this point, nothing more will become dead, but we don't yet
    ;; know what is definitely alive, or of anything that is dead
    ;; beyond what has already been removed.
    (into state {})
    (resolve-to-check state)
    (:store state)))

(defn- remove-dead-link
  "Return the state with the link and its elements removed, elements
  first, with the object the link was transparent toward recorded as
  dead and removed, unless it is uniquely identified, and with the
  other objects at its endpoints queued for checking, unless they are
  known to be dead."
  [state link-id]
  (let [store (:store state)]
    (if (id-valid-link? store link-id)
      (let [transparent-content (transparent-content-id store link-id)
            state (cond-> state
                    transparent-content
                    (update :known-dead conj transparent-content))
            endpoints (filter object-id? [(id->source store link-id)
                                          (id->target store link-id)])]
        (-> (reduce remove-dead-link state (target->ids store link-id))
            (update :store remove-link link-id)
            (update :to-check into (remove (:known-dead state) endpoints))
            (cond-> transparent-content
              (remove-dead-object transparent-content))))
      state)))

(defn- remove-dead-object
  "Return the state with every link that has the object as an endpoint
  removed."
  [state object-id]
  (let [store (:store state)]
    (reduce remove-dead-link state (concat (target->ids store object-id)
                                           (source->ids store object-id)))))

(defn- remove-dead
  [state id]
  (if (link-id? id)
    (remove-dead-link state id)
    (remove-dead-object state id)))

(defn- find-support
  "Search from the objects for a root or an object known to be alive,
  looking first among the objects themselves and then, depth first,
  from each of them through its support candidates, without entering
  any object in visited or known to be dead. Return whether support
  was found, and a set of objects. If it was found, the set is the
  objects on the path to it, which are known to be alive. If it was
  not, the set is the visited argument plus every object examined;
  assuming the search started with visited empty, they are then known
  to be dead."
  [state visited object-ids]
  (let [{:keys [store alive-objects known-dead]} state
        unvisited (remove (some-fn visited known-dead) object-ids)]
    (if-let [found (or (some alive-objects unvisited)
                       (first (filter #(root-object? store %) unvisited)))]
      [true #{found}]
      (loop [remaining unvisited
             visited (into visited unvisited)]
        (if-let [[object-id & more] (seq remaining)]
          (let [[found objects]
                (find-support state visited
                              (object-next-support-candidates store object-id))]
            (if found
              [true (conj objects object-id)]
              (recur more objects)))
          [false visited])))))

(defn- check-object
  "Find out whether the object is dead or alive; update the state with
  the life or death information that search for its support learned;
  and if the object is dead, remove it."
  [state object-id]
  (let [[found objects] (find-support state #{} [object-id])]
    (if found
      (update state :alive-objects into objects)
      (reduce remove-dead-object
              (update state :known-dead into objects)
              objects))))

(defn- resolve-to-check
  "Resolve the objects in to-check until there are no more to resolve."
  [state]
  (loop [state state]
    (if-let [id (first (:to-check state))]
      (let [state (update state :to-check disj id)
            store (:store state)]
        (recur (if (or (not (id-known-object? store id))
                       (contains? (:alive-objects state) id)
                       ;; A universal object is never deleted.
                       (universal-object? (id->entity id store)))
                 state
                 (check-object state id))))
      state)))

(defn remove-entity-by-id
  "Remove the entity with the given id, and all its elements."
  [store id]
  (assert (item-id? id))
  (remove-entities-by-ids store [id]))

(defn remove-unsupported-objects
  "Remove each of the objects with the given ids that has no support.
  And remove everything that depends on them."
  [store ids]
  (:store (resolve-to-check {:store store
                             :to-check (set ids)
                             :known-dead #{}
                             :alive-objects #{}})))

;;; TODO: !!! This is currently only used by the obsolete batch-edit
;;; code, and in some unit tests. Try to get rid of it once batch-edit
;;; is rewritten.
(defn remove-semantic-elements
  "Return the store with all semantic elements of the given id removed."
  [immutable-store id]
  (let [item (id->entity id immutable-store)]
    (reduce remove-entity-by-id
            immutable-store
            (map (fn [element] (store-item-id (:item-id element)))
                 (semantic-elements item)))))

(defn ensure-transparent
  "Return the store with the link with the given directed id transparent
  in its direction, if it isn't already."
  [store link-id]
  (let [link (id->entity link-id store)]
    (cond-> store
      (not (transparent? link))
      (-> (add-element (store-item-id link-id) (transparent-mark-for link))
          first))))

(defn ensure-not-transparent
  "Return the store with the link with the given directed id not
  transparent in its direction."
  [store id]
  (reduce remove-entity-by-id store
          (map entity-key
               (transparent-mark-elements (id->entity id store)))))

(defn set-link-transparency
  "Return the store with the link with the given directed id transparent
  in its direction if transparent is true, and not transparent
  otherwise."
  [store link-id transparent]
  (if transparent
    (ensure-transparent store link-id)
    (ensure-not-transparent store link-id)))

(defn reverse-transparency-direction
  "Return the store with the link with the given id transparent in each
  direction if and only if it was transparent in the other direction."
  [store link-id]
  (reduce (fn [store mark]
            (update-source store (entity-key mark)
                           (content (opposite-transparent-mark mark))))
          store
          (transparent-mark-elements-in-either-direction
           (id->entity link-id store))))

(defn remove-stale-transparency
  "Return the store with the link with the given id made not
  transparent, if it is transparent and its source no longer permits
  transparency."
  [store id]
  (cond-> store
    (let [element (id->entity (store-item-id id) store)]
      (and (transparent? element)
           (not (transparency-allowed-to? (content element)))))
    (ensure-not-transparent id)))

(defn remove-stale-holder-transparency
  "Return the store with every link whose content, in either direction,
  is the object with the given id made not transparent in that
  direction, if that object may no longer be held transparently."
  [store object-id]
  (if (transparency-allowed-to? (id->entity object-id store))
    store
    (reduce ensure-not-transparent store
            (concat (source->ids store object-id)
                    (map make-reverse-item-id
                         (target->ids store object-id))))))

(declare get-or-make-ordered-object-by-name merge-element-lists)

(defn replace-selector-by-named-object
  "Return the store with the selector object with the given id replaced
  by a non-selector object with a tree form equal to the
  selector-to-tree of the selector, except for having an element
  matching the name element. In addition, the new object should have
  the selectors 'anythings replaced by 'nothing and its object contents
  transparent, so that opening it looks much like the selector did.
  Every link that held the old object holds the new one, and the old
  object is removed. Return the updated store and the id holding the
  name element. Return nil, doing nothing, if the selector is the root
  of a query, since a name there makes no sense."
  [store selector-id name-element]
  (let [selector (id->entity selector-id store)]
    (when (empty? (content->elements selector :query))
      (let [name (content name-element)
            name-element (replace-non-selector-anythings-with-nothing
                          name-element)
            reverse-selector-id? (fn [link-id]
                                   (reverse-selector?
                                    (id->entity (make-reverse-item-id link-id)
                                                store)))
            ;; Links from the selector object hold it, except its own
            ;; reverse selector elements, which are part of the
            ;; template. Links to it are its elements (some
            ;; non-semantic) except reverse selector elements of other
            ;; entities, which hold it.
            source-holder-ids (remove reverse-selector-id?
                                      (source->ids store selector-id))
            target-holder-ids (filter reverse-selector-id?
                                      (target->ids store selector-id))
            order-element (order-element-for-item selector store)
            template (-> (selector->simple-term selector)
                         make-object-holders-transparent)
            ;; The merge is done with nil for the generic contents, so
            ;; that a generic name is a wildcard.
            template (-> (make-tree-object-copying-id
                          template
                          (merge-element-lists (all-elements template)
                                               [name-element]))
                         (replace-matching-contents nil? 'nothing))
            [store new-id remainder] (get-or-make-ordered-object-by-name
                                      store name template
                                      (content order-element) :after false)
            store (update-source store (:item-id order-element) remainder)
            store (reduce (fn [store link-id]
                            (update-source store link-id new-id))
                          store source-holder-ids)
            store (reduce (fn [store link-id]
                            (update-target store link-id new-id))
                          store target-holder-ids)
            new-name (first (filter #(extended-by? name-element %)
                                    (label->elements (id->entity new-id store)
                                                     name-label)))]
        [(remove-entity-by-id store selector-id) (entity-key new-name)]))))

(declare update-add-object-adjacent-to abandon-problem-changes)

(defn- object-selector-holder-ids
  "Return the directed ids of the selector elements whose content is
  the object with the given id."
  [store object-id]
  (concat (filter #(forward-selector? (id->entity % store))
                  (source->ids store object-id))
          (filter #(reverse-selector? (id->entity % store))
                  (map make-reverse-item-id (target->ids store object-id)))))

(defn- selector-root-id
  "Return the id of the query root above the entity with the given id,
  found by following elements to their subjects, and objects to the
  selector elements holding them. The root is the first entity found
  that has a :query element. Return nil if there is none."
  ([store id]
   (selector-root-id store id #{}))
  ([store id visited]
   (when (and (item-id? id) (not (visited id)))
     (let [entity (id->entity id store)
           visited (conj visited id)]
       (cond (seq (content->elements entity :query))
             id
             (link-id? id)
             (selector-root-id
              store
              (if (forward-selector? entity)
                (id->target store id)
                ;; It's a selector, so it must be a reverse selector.
                (id->source store id))
              visited)
             :else
             (some #(selector-root-id store (store-item-id %) visited)
                   (object-selector-holder-ids store id)))))))

(defn- approximating-selector-template
  "Return a selector template approximating the object with the given
  id. Each of its semantic elements whose content is a primitive, a
  label object or an object type, or that is transparent, becomes a
  selector element, recursively, with 'nothing becoming 'anything."
  [store object-id]
  (-> (internal-semantic-to-tree
       (id->entity object-id store)
       (fn [entity]
         (filter (fn [element]
                   (let [element-content (content element)]
                     (or (primitive? element-content)
                         (label-object? element-content)
                         (transparent? element))))
                 (semantic-elements entity))))
      (replace-matching-contents #{'nothing} 'anything)
      mark-template-as-selector))

(defn replace-unidentified-object-in-selectors
  "If the object with the given id is a non-selector that is not
  uniquely identified, but is the content of selector elements, those
  elements must hold a selector object instead. Return the store with
  the content of each of them replaced by a selector object
  approximating the object, with one new object per query root among
  the elements, so that different queries don't share, and with the
  original object removed if nothing supports it any more. If a
  replacement would cause a problem, return the store unchanged."
  [store object-id]
  (let [object (id->entity object-id store)]
    (if (or (selector? object) (uniquely-identified-object? object))
      store
      (if-let [holder-ids (seq (object-selector-holder-ids store object-id))]
        (let [template (approximating-selector-template store object-id)
              holders-by-root (group-by
                               #(selector-root-id store (store-item-id %))
                               holder-ids)
              new-store (reduce
                         (fn [store holder-ids-under-root]
                           (let [[store new-id] (update-add-object-adjacent-to
                                                 store template
                                                 (id->entity object-id store)
                                                 :after false)]
                             (reduce (fn [store holder-id]
                                       (update-directed-id-content-value
                                        store holder-id new-id))
                                     store holder-ids-under-root)))
                         store (vals holders-by-root))
              new-store (remove-unsupported-objects new-store [object-id])]
          (reduce (fn [new-store holder-id]
                    (abandon-problem-changes store new-store holder-id))
                  new-store holder-ids))
        store))))

;;; Adding new elements and objects, noting the orders in their
;;; templates.

(defn changes-to-merge-elements
  "Given two sequences of elements, find a subset of their union with as
  few elements as possible such that an entity with those elements
  would satisfy:
     * All positive queries that an entity with the donor elements would
       satisfiy.
     * All positive queries that an entity with the recipient elements
       would satisfy.
     * No positive queries that aren't satisfied by an entity
       with the union of all the elements.
  
  The last condition implies that you can't merge two elements from
  the seqs, as that could satisfy a query the union of the seqs
  doesn't satisfy. For example, suppose you merged a '(5 1) element
  with a '(5 2) element, to get a '(5 1 2) element, the '(5 1 2)
  satisfies any positive query containing either '(5 1) or '(5 2). But
  it also satisfies the query '(5 1 2), which an object containing
  both '(5 1) and '(5 2) as separate elements doesn't satisfy.
  Instead, you have to start with the union of the elements of the two
  arguments, but you can remove an element from the union if it is
  extended by an element from the other argument.
  
  Return the diff between that union and the recipient elements - the
  changes to the recipients to turn it into the union - a seq of:
     * The subset of donor elements that must be added
     * The subset of the recipient elements that must be removed

  Elements are paired greedily, from most complex to least, so that
  mergers of complex elements are preferred. Each element, when it is
  chosen, is paired with the most complex still unpaired element of
  the other seq that it extends, if there is one. Ties in complexity
  go to the recipient, so that a donor element that an equally
  complex recipient element extends can simply be ignored."
  [recipient-elements donor-elements]
  (let [;; For each element, record its semantic tree, because only semantic
        ;; information matters for whether one element can replace
        ;; another, plus the complexity of that tree.
        element-info (into {}
                           (map (fn [element]
                                  (let [semantic (if (stored-entity? element)
                                                   (semantic-to-tree element)
                                                   element)]
                                    [element
                                     [semantic (entity-complexity semantic)]]))
                                (concat recipient-elements donor-elements)))
        complexity (fn [element] (second (element-info element)))
        by-complexity (fn [elements]
                        (reverse (sort-by complexity elements)))
        ;; Return the most complex of candidates that extender extends,
        ;; and the remaining candidates.
        extract-extended (fn [extender candidates]
                           (let [semantic (first (element-info extender))]
                             (extract-first
                              (fn [candidate]
                                (extended-by? (first (element-info candidate))
                                              semantic))
                              candidates)))]
    (loop [unpaired-recipient (by-complexity recipient-elements)
           unpaired-donor (by-complexity donor-elements)
           donor-elements-to-add []
           recipient-elements-to-remove []]
      (cond
        (and (empty? unpaired-recipient) (empty? unpaired-donor))
        [donor-elements-to-add recipient-elements-to-remove]
        (and (seq unpaired-recipient)
             (or (empty? unpaired-donor)
                 (>= (complexity (first unpaired-recipient))
                     (complexity (first unpaired-donor)))))
        ;; This recipient element is at least as complex as any donor.
        ;; We are going to want to keep it, but we can forget a donor
        ;; that it extends.
        (let [[chosen & remaining-recipient] unpaired-recipient
              [_ remaining-donor] (extract-extended chosen unpaired-donor)]
          (recur remaining-recipient remaining-donor
                 donor-elements-to-add recipient-elements-to-remove))
        :else
        ;; This donor element is more complex than any recipient.
        ;; We are going to want to copy it, but we can remove a
        ;; recipient that it extends.
        (let [[chosen & remaining-donor] unpaired-donor
              [extended remaining-recipient] (extract-extended
                                              chosen unpaired-recipient)]
          (recur remaining-recipient remaining-donor
                 (conj donor-elements-to-add chosen)
                 (cond-> recipient-elements-to-remove
                   extended (conj extended))))))))

(defn merge-element-lists
  "Given two lists of elements, return a subset of their union with as
  few elements as possible such that an entity with those elements
  would satisfy:
     * All positive queries that an entity with the first elements would
       satisfiy.
     * All positive queries that an entity with the second elements
       would satisfy.
     * No positive queries that aren't satisfied by an entity
       with the union of all the elements."
  [first-elements second-elements]
  (let [[second-to-add first-to-remove] (changes-to-merge-elements
                                         first-elements second-elements)]
    (concat (reduce (fn [elements element]
                      (second (extract-first #(= % element) elements)))
                    first-elements first-to-remove)
            second-to-add)))

(defn merge-objects
  "Given a store and the ids of two interned objects, modify the
  recipient object so that it satisfies every positive semantic query
  that either object satisfies, then remove all remaining elements
  from the donor object. Return the updated store.
  Rather than copying elements, a semantic element of the donor object
  that the recipient object needs is moved to the recipient object, by
  re-pointing its target to the recipient. Elements of the recipient
  object that this makes redundant are removed. Likewise, elements
  elsewhere whose source is the donor are re-pointed to have the
  recipient as source.
  Both objects must be interned, so that a link joining them is not a
  cycle that a traversal would have to descend into."
  [store recipient-id donor-id]
  (assert (item-id? recipient-id))
  (assert (item-id? donor-id))
  (let [recipient (id->entity recipient-id store)
        donor (id->entity donor-id store)
        _ (assert (interned-object? recipient) recipient)
        _ (assert (interned-object? donor) donor)
        [elements-to-move elements-to-remove]
        (changes-to-merge-elements
         (filter semantic-element? (forward-elements recipient))
         (filter semantic-element? (forward-elements donor)))
        store (reduce (fn [store element]
                        (update-target store (:item-id element) recipient-id))
                      store elements-to-move)
        store (reduce remove-entity-by-id store
                      (map :item-id elements-to-remove))
        ;; Now re-point the links that have the donor as source.
        store (reduce (fn [store id] (update-source store id recipient-id))
                      store (source->ids store donor-id))]
    ;; Finally, remove the left-over elements in the donor.
    (reduce remove-entity-by-id store
            (map (fn [element] (store-item-id (:item-id element)))
                 (all-elements (in-different-store donor store))))))

(def update-add-object-with-order-without-revisiting)

(def update-add-elements-with-order-without-revisiting)

(defn update-add-position-and-elements-with-order-without-revisiting
  "Given the id of an already-created entity, add an :order element to
   it for its own position, and add the given template-elements to it,
   each with its own order. The provided order is split into a bigger
   and smaller piece, with the entity getting the bigger piece if
   use-bigger is true, otherwise the smaller one. The seen map (stored
   object → entity id) is threaded through for cycle detection.
   Return [store remainder seen]."
  [store entity-id template-elements order position use-bigger seen]
  (assert (or (nil? entity-id) (item-id? entity-id)))
  (let [entity-order-index (case position :before 0 :after 1)
        other-position ([:after :before] entity-order-index)
        split-order (split order (if use-bigger position other-position))
        bigger-index (if use-bigger
                       entity-order-index
                       (- 1 entity-order-index))
        bigger-order (split-order bigger-index)
        smaller-order (split-order (- 1 bigger-index))
        [store bigger-order seen]
        (update-add-elements-with-order-without-revisiting
         store entity-id template-elements bigger-order position seen)
        [store _] (add-element
                   store entity-id
                   `(~(if use-bigger bigger-order smaller-order) :order))]
    [store (if use-bigger smaller-order bigger-order) seen]))

(defn update-add-element-with-order-and-ephemeral-without-revisiting
  "Like update-add-element-with-order-and-ephemeral, but threads the
   seen map for cycle detection. If the element's content is a stored
   object already in seen, the element is treated as a back-reference
   and skipped entirely (no link is added), since the corresponding
   link in the other direction has already been created by the call
   that added the object to seen. The attachment-id is the endpoint
   of the new link that does NOT hold the element's content: for an
   element with :source orientation it becomes the link's target, and
   for :target orientation it becomes the link's source. Return
   [store id remainder seen]."
  [store attachment-id template order position use-bigger seen]
  (assert (or (nil? attachment-id) (item-id? attachment-id)))
  (assert (empty? (label->elements template :order)))
  (let [template-content (content template)
        template-elements (all-elements template)
        is-ephemeral (some (fn [element] (= (content element) :ephemeral))
                           template-elements)]
    (cond
      (and (stored-entity? template-content)
           (object? template-content)
           (not (presumed-interned-object? template-content))
           (contains? seen (entity-key template-content)))
      [store nil order seen]
      (not (orderable-entity? template))
      (if (and (object? template-content)
               (not (stored-entity? template-content)))
        ;; The element is non-semantic, but the semantic parts of the
        ;; new object it holds still need orders.
        (let [[store object-id order seen]
              (update-add-object-with-order-without-revisiting
               store template-content order position false seen)
              [store id] (if (reverse? template)
                           (add-link store object-id attachment-id)
                           (add-link store attachment-id object-id))
              [store order seen]
              (update-add-elements-with-order-without-revisiting
               store id template-elements order position seen)]
          [store id order seen])
        (let [[s id] (add-element store attachment-id template)]
          [s id order seen]))
      :else
      (let [[store value-to-store order seen]
            (if (object? template-content)
              (update-add-object-with-order-without-revisiting
               store template-content order position false seen)
              [store template-content order seen])
            [store id] (if (reverse? template)
                         (add-link store value-to-store attachment-id)
                         (add-link store attachment-id value-to-store))
            [store remainder seen]
            (update-add-position-and-elements-with-order-without-revisiting
             store id template-elements order position use-bigger seen)]
        [(if is-ephemeral (declare-ephemeral-id store id) store)
         id
         remainder
         seen]))))

(defn update-add-elements-with-order-without-revisiting
  "Return [store order seen]."
  [store attachment-id elements order position seen]
  (assert (or (nil? attachment-id) (item-id? attachment-id)))
  (let [[s _ order seen]
        (reduce (fn [[store _ order seen] element]
                  (update-add-element-with-order-and-ephemeral-without-revisiting
                   store attachment-id element order position false seen))
                [store nil order seen]
                (case position
                  :before elements
                  ;; If we are adding them after the current order
                  ;; chunk, then each one is before the previous
                  ;; one, as the chunk shrinks.
                  :after (reverse elements)))]
    [s order seen]))

(defn update-add-object-with-given-elements-and-order-without-revisiting
  "Like update-add-object-with-given-elements-and-order. If seen-key
   is non-nil, register seen-key → new object id in seen before
   recursing into the elements (to break cycles). Return
   [store object-id remainder seen]."
  [store element-templates order position use-bigger seen seen-key]
  (let [[store object-id] (get-new-object-id store)
        seen (cond-> seen seen-key (assoc seen-key object-id))
        [store remainder seen]
        (update-add-position-and-elements-with-order-without-revisiting
         store object-id element-templates order position use-bigger seen)]
    [store object-id remainder seen]))

(defn get-or-make-ordered-object-by-name-without-revisiting
  "Like get-or-make-ordered-object-by-name. If seen-key is non-nil,
   register seen-key → object id in seen before recursing into the
   additional elements. Return [store object-id order seen]."
  [store name fixed-term order position use-bigger seen seen-key]
  (assert (object? fixed-term) fixed-term)
  (if (presumed-interned-object? fixed-term)
    
    ;; The fixed term is an interned object. Make sure it is the
    ;; object we are looking for, and return it
    (do (assert (equivalent-primitives?
                 name
                 (content (label->element fixed-term name-label))))
        (let [object-id (entity-key fixed-term)]
          [store object-id order
           (cond-> seen seen-key (assoc seen-key object-id))]))
    
    ;; It's not interned.
    (let [;; First, get or make an object with the given name.
          [store object-id order seen]
          (if-let [object (find-object-by-name store name fixed-term)]
            [store (entity-key object) order
             (cond-> seen seen-key (assoc seen-key (entity-key object)))]
            (update-add-object-with-given-elements-and-order-without-revisiting
             store [] order position use-bigger seen seen-key))
          ;; Now make it satisfy the fixed term.
          [templates-to-add elements-to-remove]
          (if (presumed-interned-object? fixed-term)
            ;; Don't change anything if the template is already interned.
            [nil nil]
            (let [[terms-to-add elements-to-remove]
                  (changes-to-merge-elements
                   (all-elements (id->entity object-id store))
                   (remove special-form? (all-elements fixed-term)))]
              [(map fixed-term-to-template terms-to-add) elements-to-remove]))
          [store order seen]
          (update-add-elements-with-order-without-revisiting
           store object-id templates-to-add order position seen)
          store (reduce remove-entity-by-id store
                        (map (fn [element] (store-item-id (:item-id element)))
                             elements-to-remove))]
      [store object-id order seen])))

(defn update-add-object-with-order-without-revisiting
  "Like update-add-object-with-order, but checks seen for cycle
   detection. If the template is a stored entity already in seen,
   return its cached id without recursing into its elements. Otherwise
   process the template, registering it in seen before recursing into
   any sub-objects. Return [store id remainder seen]."
  [store template order position use-bigger seen]
  (assert (object? template) template)
  (let [seen-key (when (and (stored-entity? template)
                            (not (presumed-interned-object? template)))
                   (entity-key template))]
    (if-let [cached-id (when seen-key (get seen seen-key))]
      [store cached-id order seen]
      (cond (id-identified-object? template)
            (let [id (entity-key template)]
              [store id order
               (cond-> seen seen-key (assoc seen-key id))])
            (and (stored-entity? template) (nil? (:store template)))
            (do (assert (uniquely-identified-object?
                         (in-different-store template store))
                        template)
                (let [id (entity-key template)]
                  [store id order
                   (cond-> seen seen-key (assoc seen-key id))]))
            (uniquely-identified-object? template)
            (let [name-elements (label->elements template name-label)]
              (assert (seq name-elements) template)
              (get-or-make-ordered-object-by-name-without-revisiting
               store (content (first name-elements)) template order position
               use-bigger seen seen-key))
            true
            (do (assert (empty? (label->elements template :order)))
                (update-add-object-with-given-elements-and-order-without-revisiting
                 store (all-elements template) order position use-bigger seen
                 seen-key))))))

(defn update-add-element-adjacent-to-without-revisiting
  "Like update-add-element-adjacent-to, threading seen. Return
   [store id seen]."
  [store attachment-id element adjacent-to position use-bigger seen]
  (assert (or (nil? attachment-id) (item-id? attachment-id)))
  (let [order-element (order-element-for-item adjacent-to store)
        order (content order-element)
        [store id remainder seen]
        (update-add-element-with-order-and-ephemeral-without-revisiting
         store attachment-id element order position use-bigger seen)]
    [(update-source store (:item-id order-element) remainder) id seen]))

(defn update-add-object-adjacent-to-without-revisiting
  "Like update-add-object-adjacent-to, threading seen. Return
   [store object-id seen]."
  [store object-template adjacent-to position use-bigger seen]
  (assert (object? object-template))
  (assert (empty? (label->elements object-template :order)))
  (let [order-element (order-element-for-item adjacent-to store)
        order (content order-element)
        [store object-id remainder seen]
        (update-add-object-with-order-without-revisiting
         store object-template order position use-bigger seen)]
    [(update-source store (:item-id order-element) remainder)
     object-id
     seen]))

;;; Client-facing wrappers: call the -without-revisiting versions with
;;; an empty seen map.

(defn update-add-element-with-order-and-ephemeral
  "Add an element, described in list form, to the store, attached to
  attachment-id (the endpoint of the new link that does NOT hold the
  element's content). Add ordering information to the element and each
  part of it, except for non-semantic elements, splitting the provided
  order for the orders, and returning an unused piece of it.  Put the
  new entity in the specified position (:before or :after) of the
  returned order, and make the entity use the bigger piece if
  use-bigger is true, otherwise use the smaller piece.  If the
  template has a :ephemeral element, mark it ephemeral in the store.
  Return the new store, the id of the item, and the remaining order."
  [store attachment-id template order position use-bigger]
  (assert (or (nil? attachment-id) (item-id? attachment-id)))
  (let [[store id remainder _]
        (update-add-element-with-order-and-ephemeral-without-revisiting
         store attachment-id template order position use-bigger {})]
    [store id remainder]))

(defn get-or-make-ordered-object-by-name
  "Find or make an object with the name, and satisfying the fixed-term,
  which must have a name element with the name. If an object is
  found, add elements to it if necessary to make it satisfy the fixed
  term, and remove elements that were rendered redundant because we
  added a more specific element. A newly created object gets
  the bigger piece of the order split if use-bigger is true,
  otherwise the smaller piece. The name must not be generic,
  since a generic name can't identify an object. Return the new store,
  the id of the matching object, and the unused part of the order."
  [store name fixed-term order position use-bigger]
  (assert (not (generic-primitive? name)) name)
  (assert (some #(equivalent-primitives? name (content %))
                (label->elements fixed-term name-label))
          fixed-term)
  (let [[store id order _]
        (get-or-make-ordered-object-by-name-without-revisiting
         store name fixed-term order position use-bigger {} nil)]
    [store id order]))

(defn update-add-object-with-order
  "Add an object matching the template to the store, or update a unique
  one to match the template. The new object gets the bigger piece of
  the order split if use-bigger is true, otherwise the smaller piece.
  Return the new store, the id of the object, and the unused part of
  the order."
  [store template order position use-bigger]
  (let [[store id remainder _]
        (update-add-object-with-order-without-revisiting
         store template order position use-bigger {})]
    [store id remainder]))

(defn update-add-element-adjacent-to
  "Add an entity attached to attachment-id (the endpoint of the new
   link that does NOT hold the element's content), taking its order
   from the given item, in the given position, and giving the entity
   the bigger piece if use-bigger is true. Return the updated store
   and the id of the entity."
  [store attachment-id element adjacent-to position use-bigger]
  (assert (or (nil? attachment-id) (item-id? attachment-id)))
  (let [[store id _]
        (update-add-element-adjacent-to-without-revisiting
         store attachment-id element adjacent-to position use-bigger {})]
    [store id]))

(defn update-add-object-adjacent-to
  "Add a top-level object matching the template,
   taking its order from the given item, in the given position,
   and giving the new object the bigger piece of the order
   if use-bigger is true.
   Return the updated store and the id of the new object."
  [store object-template adjacent-to position use-bigger]
  (let [[store id _]
        (update-add-object-adjacent-to-without-revisiting
         store object-template adjacent-to position use-bigger {})]
    [store id]))

;;; Handling of generics and templates

(defn specialize-generic
  "Adjust a generic to make it ready for adding as an
  element. Specifically, replace each '??? with a new unique string.
  Allocating new strings will require updating the store. Return the
  specialized template and the new store."
  [generic store]
  (letfn [(pre-fn [_ e _ store]
            (if (= e '???)
              (let [[s new-store] (get-new-string store)]
                [s new-store])
              [e store]))]
    (repetition-avoiding-threaded-traverse
       generic pre-fn identity-post-fn store)))

(defn adjust-flavors-and-create-entity
  "Create an entity matching the template.
  If the subject-id is a selector, mark the template as a selector
  before adding it. Preserve any selector markings on the template,
  even if the subject-id is not a selector.
  If, instead, the subject-id is not a selector, mark each of the
  template's elements as transparent if their content allows that.
  If the template is an element, make the new link representing it
  have the subject-id as its subject. (Which endpoint that is depends
  on the template's direction.)
  If, instead, the template is an object and the subject-id is
  non-nil, it may be a DirectedItemId. Set its content endpoint to the
  new object, and if it is a non-selector link, mark it be transparent
  in its direction if and only if the template object allows that.
  Return the updated store and the id of the new entity."
  [template subject-id adjacent-id position use-bigger store]
  (assert (or (nil? subject-id) (satisfies? DirectedItemId subject-id)))
  (let [subject (when subject-id (id->entity subject-id store))
        subject-is-selector (and subject (selector? subject))
        template (if subject-is-selector
                   (mark-template-as-selector template)
                   (-> template
                       replace-non-selector-anythings-with-nothing
                       make-object-holders-transparent))]
    (if (object? template)
      (let [[store id] (update-add-object-adjacent-to
                        store template
                        (id->entity adjacent-id store)
                        position use-bigger)]
        [(cond-> store
           subject-id
           (update-directed-id-content-value subject-id id)
           (and subject-id (not subject-is-selector))
           (set-link-transparency subject-id
                                  (transparency-allowed-to? template)))
         id])
      (update-add-element-adjacent-to store (some-> subject-id store-item-id)
                                      template (id->entity adjacent-id store)
                                      position use-bigger))))

(defn create-possible-selector-entities
  "Create entities, specializing the template as appropriate, depending on
   whether each subject is a selector. Return the updated store and the
   new ids."
  [template subjects adjacents position use-bigger store]
  (let [[specialized-template store] (specialize-generic template store)
        [ids store] (threaded-map
                     (fn [[subject adjacent] store]
                       (let [[store id] (adjust-flavors-and-create-entity
                                         specialized-template
                                         subject adjacent position use-bigger
                                         store)]
                         [id store]))
                     (map vector subjects adjacents)
                     store)]
    [store ids]))

;;; Tabs

;;; A tab is a non-semantic object marked with a :tab element.
;;; Its names are its semantic elements, and its :order element gives
;;; its position among the tabs.
;;; The topic of a tab, a table or an item, is the target of a link,
;;; marked :tab-topic, whose source is the tab. The link is
;;; non-semantic, seen from the topic, because its content is the tab.
;;; This way, the topic can be an element, as well as an object. But
;;; if it's an element, the link does not make an element of the tab
;;; object, so it has to be found by looking through the elements
;;; containing the tab object.

;;; This the matching items of this query will be all tabs.
(def tab-query (make-tree-object [:tab]))

(defn ordered-tabs-ids-R
  "Return the ids of the tabs, in order."
  [store]
  (let-R [tab-ids (matching-item-ids-R tab-query store)]
    (ordered-ids-R tab-ids store)))

(defn tab-topic
  "Return the topic of the tab, found through the element of the topic,
  marked :tab-topic, whose content is the tab. Return nil if the tab
  has no topic."
  [tab]
  (when-let [link (first (filter #(seq (content->elements % :tab-topic))
                                 (containing-elements tab)))]
    (target-entity link)))

(def label-object-template
  (make-tree-object [`(~'anything (~name-label)) `(~link-type)]))

;;; A table is a non-semantic object with a :table element, and with
;;; the following elements that describe the table:
;;;   :row-condition  The content is an object that gives the
;;;                   requirements for an item to appear as a row.
;;;                   It is marked as a selector.
;;;  :column-headers  An element, each of whose sub-elements is
;;;                   the condition for a column header. Generally,
;;;                   the sub-elements' content will be the keyword
;;;                   'anything, to indicate no constraint on the
;;;                   content of an element in the row, without
;;;                   breaking the rule that the database doesn't
;;;                   contain nil. The exception is the special
;;;                   content :other, which means to show everything
;;;                   not shown in any other column. (:other not yet
;;;                   implemented.) It is marked as a selector.

;;; For doing matches for batch edits, it is sort of like each header
;;; is part of the row condition, but only aone header at a time. That
;;; means that there are two ways to match the query condition:
;;;    A The row condition matches, by itself.
;;;      In this case, each header gets a chance to match the stack,
;;;      as well as each part of the row condition.

;;;    B Case A fails, but the combination of the row condition and a
;;;      header.
;;;      In this case, only a header that makes the match succeed can
;;;      match the stack.

(defn table-column-headers-id
  [table-id immutable-store]
  (assert (item-id? table-id))
  (first (target-label->ids immutable-store table-id :column-headers)))

(defn table-column-headers-element
  [table-item]
  (label->element table-item :column-headers))

(defn table-row-condition-id
  [table-id immutable-store]
  (assert (item-id? table-id))
  (first (target-label->ids immutable-store table-id :row-condition)))

(defn table-row-condition-element
  [table-item]
  (label->element table-item :row-condition))

(defn table-row-condition-object
  "Return the object inside the row-condition element of the table."
  [table-item]
  (content (table-row-condition-element table-item)))

(defn table-row-condition->row-template
  "Return the row template from the row condition. The template is the
   object each row must extend."
  [row-condition]
  (selector-object-semantic-to-tree (content row-condition)))

(defn table-row-template
  "Return the row condition as a template."
  [table-item]
  (selector-object-semantic-to-tree
   (table-row-condition-object table-item)))

(defn table-item?
  "Return whether the item is a table."
  [item]
  (seq (content->elements item :table)))

(defn table-object-template
  "Return the template for a table with the given row condition
  elements and header elements. One of the row condition elements
  should be an object type, which will give the kind of object the
  rows should contain"
  [row-condition-elements header-elements]
  (make-non-semantic-tree-object
   [:table
    `(~(make-tree-object
        (conj (map mark-template-as-selector row-condition-elements)
              object-selector-mark query-mark))
      :row-condition)
    (concat `(~'anything :column-headers ~forward-selector-mark)
            (map (fn [header]
                   (add-elements-to-entity (mark-template-as-selector header)
                                           [query-mark]))
                 header-elements))]))

(def new-table-object-template
  (table-object-template [`(~(object-type-object '???))]
                         [`(~'anything (~(link-type-object '???)))]))

(defn tab-object-template
  "Return the template for a tab with the given names, and with the
  given topic object, if there is one."
  [names topic]
  (make-non-semantic-tree-object
   (cond-> (into [:tab root-mark] names)
     topic (conj (make-tree-element topic [:tab-topic] :reverse)))))

(def column-header-template
  ;; The minimum content for a column header.
  ;; In addition, a column header must be stored as an element
  ;; of the :column-headers entity.
  `(~'anything ; a keyword here would make this non-semantic and hence
               ; not orderable
    ~forward-selector-mark
    ~query-mark
    ) 
  )

(def unspecified-column-header-template
  ;; A header for a newly created column that we don't know anything about.
  ;; We give it a new label, so that it won't start out match everything.
  (add-elements-to-entity
   column-header-template [(mark-template-as-selector
                            `(~(link-type-object '???)))]))

(defn add-at-end-of-tabs
  "Add a tab matching the template after the last tab, or after the
  unused order if there are no tabs. Return the updated store and the
  id of the new tab."
  [store tab-template]
  (let [tabs (ordered-entities (matching-items tab-query store))
        adjacent (if (seq tabs)
                   (last tabs)
                   (first (matching-items '(nil :unused-orderable) store)))]
    (update-add-object-adjacent-to store tab-template adjacent :after true)))

(defn starting-store
  "Return an initial immutable store. If a tab name is provided, the store
  will have a single tab with that name and a table with that name."
  [tab-name]
  (let [store (add-universal-objects (new-element-store))
        [store _] (add-object store (make-non-semantic-tree-object
                                     [root-mark
                                      (list current-format :format)
                                      (list initial :unused-orderable)]))]
    (if tab-name
      (let [[tab store] (specialize-generic
                         (tab-object-template
                          [tab-name]
                          (table-object-template
                           [`(~(object-type-object tab-name))]
                           [`(~'anything (~(link-type-object '???)))]))
                         store)]
        (first (add-at-end-of-tabs store tab)))
      store)))

;;; Consistency checks

(defn column-header-problem
  "Return something truthy if the given immutable entity is a column header
   with a problem."
  [entity]
  ;; A header is a problem if it has the vacuous condition.
  (and
   (item-id? (:item-id entity))
   ;; It has universal content
   (= 'anything (content entity))
   ;; It is a column header.
   (some #(= (content %) :column-headers) (all-elements (target-entity entity)))
   ;; It has no elements, except 'amything
   (let [semantic (semantic-elements entity)]
     (or (empty? semantic)
         (and (empty? (rest semantic))
              (= (content (first semantic)) 'anything)
              (empty? (semantic-elements (first semantic))))))))

(defn row-condition-problem
  "Return something truthy if the given immutable entity is a table row
   condition with a problem."
  [entity]
  ;; A row condition is a problem if it is uniquely identified, since
  ;; then it would pick out one object, rather than describe rows.
  (and (object? entity)
       (uniquely-identified-object? entity)
       (some #(seq (content->elements % :row-condition))
             (containing-elements entity))))

(defn abandon-problem-changes
  "Given an old store, a new store, both immutable, and an id where
   changes were made, return the new store if the changes don't have any
   problems, otherwise the old store."
  [old-store new-store id]
  (if (and (satisfies? DirectedItemId id)
           ;; No matter which orientation the id has, we examine the
           ;; forward orientation of the underlying link.
           (let [revised-entity (id->entity (store-item-id id) new-store)]
             (or (column-header-problem revised-entity)
                 (column-header-problem (target-entity revised-entity))
                 (row-condition-problem (target-entity revised-entity)))))
    old-store
    new-store))

;;; CSV file importing

(defn add-rows
  "Given a sequence of rows, each of which is a sequence of values,
  add data corresponding to them to the store, each as a new top-level
  object satisfying the row-template (which must be an object).
  Return the store and the column header names."
  [store rows row-template]
  (assert (object? row-template) row-template)
  (let [num-columns (apply max (map count rows))
        first-row (first rows)
        num-first (count first-row)
        first-row-is-header (and (= num-first num-columns)
                                 (every? string? first-row)
                                 (= (count (set (map clojure.string/lower-case
                                                     first-row)))
                                    num-first))
        [headers data-rows store] (if first-row-is-header
                                    [first-row (rest rows) store]
                                    (let [[headers store]
                                          (get-n-new-strings store num-columns)]
                                      [headers rows store]))
        order-element (order-element-for-item nil store)]
    [(reduce
      (fn [store row]
        (let [[store row-id] (update-add-object-adjacent-to
                              store row-template
                              order-element :before false)]
          (reduce
           (fn [store [header-value cell-value]]
             (first (update-add-element-adjacent-to
                     store row-id
                     ;; TODO: This is inefficient, since it looks up
                     ;; the header link-type-object every
                     ;; time. Instead, make a list of all the header
                     ;; objects once, then use them here.
                     `(~cell-value (~(link-type-object header-value)))
                     order-element :before false)))
           store
           (map vector headers row))))
      store
      data-rows)
     headers]))

(defn add-table-tab
  "Given a sequence of header names, add a tab with a table consisting of those
  headers."
  [store table-name headers]
  (first (add-at-end-of-tabs
          store
          (tab-object-template
           [table-name]
           (table-object-template
            [`(~(object-type-object table-name))]
            (map (fn [header]
                   `(~'anything (~(link-type-object header))))
                 headers))))))

(defn item-tab-name
  "Return a name to use for the tab title for an item to be examined.
  A string name longer than 12 characters is truncated to 10."
  [item]
  (let [item-content (if (object? item) item (content item))
        tab-name (cond (or (string? item-content) (number? item-content))
                       item-content
                       (object? item-content)
                       (content (first (label->elements item-content
                                                        name-label))))]
    (cond-> tab-name
      (and (string? tab-name) (> (count tab-name) 12)) (subs 0 10))))

(defn add-item-tab
  "Add a tab, after the last tab, whose topic is the item with the given
  id. The item gets a non-semantic element, marked :tab-topic, whose
  content is the tab. Return the updated store and the id of the new
  tab."
  [store id]
  (let [tab-name (item-tab-name (id->entity id store))
        [store tab-id] (add-at-end-of-tabs
                        store
                        (tab-object-template (when tab-name [tab-name]) nil))
        [store _] (add-element store id `(~(id->entity tab-id store)
                                          :tab-topic))]
    [store tab-id]))

(defn- tab-topic-known?
  "Return whether the topic of the tab still exists, and something is
  known about it besides the link that makes it the topic."
  [tab]
  (when-let [topic (tab-topic tab)]
    (or (element? topic)
        (seq (containing-elements topic))
        (seq (remove #(seq (content->elements % :tab-topic))
                     (forward-elements topic))))))

(defn tabs-cleanup
  "Return the store with every tab removed whose topic is an item that
  no longer exists or is an object about which nothing else is known.
  Removing the tab also removes the link that made the item its topic."
  [store]
  (reduce (fn [store tab]
            (cond-> store
              (not (tab-topic-known? (id->entity (:item-id tab) store)))
              (remove-entity-by-id (:item-id tab))))
          store
          (matching-items tab-query store)))

(defn add-table
  "Given a sequence of rows, each a sequence of values,
  add a table corresponding to them to the store, with its own tab."
  [store table-name rows]
  (let [rows-template (make-tree-object
                       [`(~(object-type-object table-name))])
        [store headers] (add-rows store rows rows-template)]
    (add-table-tab store table-name headers)))
