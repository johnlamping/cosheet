(ns cosheet.server.actions
  (:require
   (cosheet
    [debug :refer [simplify-for-print]]
    [utils :refer [parse-string-as-number replace-first threaded-map
                   truncate-at-value]]
    [canonical :refer [equivalent-primitives?]]
    [map-reporter :refer [map-reporter-get-current map-reporter-reset!
                       map-reporter-change-value!
                       map-reporter-change-value-control-return!]]
    [store :refer [update-source update-target
                   equivalent-undo-point? update-equivalent-undo-point
                   store-update-control-return!
                   id->target target-label->ids
                   source->ids id-known?
                   object-id? link-id? item-id?
                   undo! redo!
                   name-label-id generic-primitive?
                   current-store
                   id->string id->source
                   Store]]
    [store-utils :refer [find-object-by-name
                         directed-id->content-value
                         directed-id->subject-value
                         update-directed-id-content-value]]
    [entity :refer [id->entity id->element make-tree-object
                    make-tree-object-copying-id
                    make-tree-element reverse-id? store-item-id
                    flip-id-direction
                    add-elements-to-entity replace-matching-contents
                    all-elements forward-elements content content->elements
                    label->element label->elements
                    name-label object? element? name-element? label-element?
                    label-object?
                    interned-object? named-object? universal-object?
                    uniquely-identified-object?]]
    mutable-store-impl
    [query :refer [matching-elements matching-items]]
    query-impl
    [orderable :refer [initial]])
   (cosheet.server
    [session-state :refer [queue-to-log]]
    [dom-manager :refer [client-id->action-data
                         client-id->relative-ids
                         relative-ids->client-id]]
    [model-utils :refer [abandon-problem-changes
                         create-possible-selector-entities
                         remove-semantic-elements label-object-template
                         table-row-template table-column-headers-id
                         unspecified-column-header-template
                         update-add-element-with-order-and-ephemeral
                         get-or-make-ordered-object-by-name
                         adjust-flavors-and-create-entity merge-objects
                         remove-entity-by-id
                         reverse-transparency-direction
                         remove-stale-transparency
                         remove-stale-holder-transparency merge-element-lists
                         replace-selector-by-named-object
                         replace-unidentified-object-in-selectors
                         add-item-tab tabs-cleanup
                         tab-query]]
    [flavors :refer [semantic-elements
                     semantic-element? selector->term-query
                     selector? object-selector? ordered-semantic-to-tree
                     object-semantic-to-tree semantic-to-tree]]
    [render-utils :refer [final-template]]
    [order-utils :refer [order-element-for-item ordered-entities]])))

;;; TODO: Validate the data coming in, so mistakes won't cause us to
;;; crash.

;;; TODO: Replace the asserts with log messages, so things are robust.

(defn ensure-response-map
  "If the response is a store, turn it into a map {:store response}"
  [response]
  (if (satisfies? Store response)
    {:store response}
    response))

(defn add-following-selection-by-ids
  "Record [client-id store-ids] as :following-selection-by-ids in the
  store's ephemeral-data. do-contextual-action will copy this
  to :select-by-ids in the response. And when a dom showing one of the
  store-ids is created and sent to the client, the AJAX handler will
  tell the client to select it, and it will replace
  the :following-selection-by-ids in the store by
  a :following-selection with the actual client id. Make no change if
  store-ids is empty."
  [store client-id store-ids]
  (cond-> store
    (seq store-ids) (assoc-in [:ephemeral-data :following-selection-by-ids]
                              [client-id store-ids])))

(defn- text->value
  "Return the value that text typed by the user stands for. A blank
  stands for 'anything, which update-change-content makes 'nothing for
  a non-selector; to actually set the empty string, the user types two
  quotation marks. Other text is parsed as a number if possible."
  [text]
  (let [text (clojure.string/trim text)]
    (cond (= text "") 'anything
          (= text "\"\"") ""
          :else (parse-string-as-number text))))

(defn current-content-matches-from?
  "Return true if the store's content for the id matches the from value
  that the client reported. We use this to make sure the store we are
  about to change looks like what the user saw when they asked for a
  change."
  [store id from]
  ;; There are several special cases for what counts as match:
  ;;   * If the store has a number, the client's from will be a
  ;;     string.
  ;;   * If the client's from is an uninterned object, any
  ;;     semantically equivalent one should count as a match. (Actions
  ;;     like add-twin can make multiple non-interned objects, which
  ;;     are semantically identical. So we allow that.
  ;;   * If the client had ..., it was a wild card, and we could
  ;;     have anything.
  ;;   * if the content has 'anything or 'nothing, the client could
  ;;     have "".
  ;;   * if the content has "", the client could have a pair of
  ;;     double quotes.
  (let [from (when from (parse-string-as-number from))
        current-content (directed-id->content-value store id)]
    (or
     ;; A nil from means the client had nothing to match against.
     (nil? from)
     ;; Equivalent primitives
     (and ; The nots here avoid a crash in equivalent-primitives?
      (not (item-id? current-content))
      (not (item-id? from))
      (equivalent-primitives? from current-content))
     ;; Had an object, which the client described with a primitive
     (and (item-id? current-content)
          (not (item-id? from))
          (or (= from "") ; This is what the client sends when they
                          ; don't have a name handy.
              (some #(equivalent-primitives? % from)
                    (->> (label->elements
                          (id->entity current-content store) name-label)
                         (map content)
                         (remove object?)))))
     ;; Wildcard text matches anything, because it has to match
     ;; instances too in batch edit.
     (= from "\u00A0...")
     ;; The client shows 'anything and 'nothing as blank.
     (and (= from "") (#{'anything 'nothing} current-content))
     ;; The client shows the empty string as a pair of double quotes.
     (and (= from "\"\"") (= current-content "")))))

(defn best-element-to-hold-value
  "Return the best element of the object to hold the given value, while
  keeping the object satisfying any positive queries it already
  satisfied, and avoiding introducing a seemingly extraneous connection
  between the value and existing sub-elements."
  [object value]
  (let [;; Only consider forward semantic elements that are not labels.
        candidates (filter #(and (semantic-element? %)
                                 (not (label-element? %)))
                           (forward-elements object))
        holding-value (filter #(= (content %) value) candidates)
        holding-blank (filter #(#{'anything 'nothing} (content %))
                              candidates)]
    (cond
      ;; We already have an element holding the value.
      (seq holding-value) (first (ordered-entities holding-value))
      ;; We have exactly one candidate with a blank value.
      (empty? (rest holding-blank)) (first holding-blank)
      ;; Pick a candidate with a blank value and no sub-elements.
      :else (first (filter #(empty? (semantic-elements %))
                           (ordered-entities holding-blank))))))

(defn- object-template-holding-value
  "Return an object template that holds the value as content. The
  template's object is used, or an empty object if the template allows
  anything. The value goes in the element chosen by
  best-element-to-hold-value, or, if there is none, in a new forward
  element with no label."
  [template value]
  (let [object-template (cond-> (final-template template) element? content)
        object-template (if (object? object-template)
                          object-template
                          (do (assert (generic-primitive? object-template)
                                      object-template)
                              (make-tree-object [])))
        slot (best-element-to-hold-value object-template value)]
    (if slot
      (make-tree-object (replace-first
                         #{slot}
                         (make-tree-element value (all-elements slot))
                         (all-elements object-template)))
      (add-elements-to-entity object-template [value]))))

(defn update-change-content
  "Set the content to to. 'anything becomes 'nothing for a non-selector.
  A reverse element can't hold any other primitive, so for one, an
  object matching the template is made to hold the primitive, as
  described in object-template-holding-value. A forward element loses
  its transparency if its new content no longer permits it."
  ([store id to]
   (update-change-content store id to nil))
  ([store id to template]
   (let [to (if (and (= to 'anything)
                     (not (selector? (id->entity id store))))
              'nothing
              to)
         modified (if (and (reverse-id? id)
                           (not (or (object-id? to)
                                    (#{'anything 'nothing} to))))
                    (first (adjust-flavors-and-create-entity
                            (object-template-holding-value template to)
                            id id :after false store))
                    (cond-> (update-directed-id-content-value store id to)
                      (not (reverse-id? id))
                      (remove-stale-transparency id)))]
     (or (abandon-problem-changes modified id) store))))

(defn object-to-merge-into-renamed
  "When an object is given the given name, the store may already hold a
  different object with that name and the same general type. If the
  name is non-trivial and there is such an object, return its id, so
  it can be merged into the renamed object. Otherwise return nil."
  [store renamed-object-id name]
  (when (and (string? name) (not= name ""))
    (when-let [existing (find-object-by-name
                         store name (id->entity renamed-object-id store))]
      (when (not= (:item-id existing) renamed-object-id)
        (:item-id existing)))))

(defn- selector-getting-identifying-name?
  "Return whether given id is a selector object that would become
  uniquely identified if it got the given name."
  [store object-id name]
  (and object-id
       (object-selector? (id->entity object-id store))
       (not (generic-primitive? name))))

(defn- replace-renamed-selector
  "Replace the selector object with the given id with a non-selector
  whose tree form equals the selector-to-tree of the selector, except
  for having an element matching the name element.
  Return the new store, and the ids to select, which will be the one
  matching the name element. If the replacement makes no sense or
  would cause a problem, return the original store and nothing to
  select."
  [store selector-id name-element]
  (if-let [[new-store name-id] (replace-selector-by-named-object
                                store selector-id name-element)]
    (let [store (or (abandon-problem-changes new-store name-id) store)]
      [store (when (identical? store new-store) [name-id])])
    [store nil]))

(defn- change-object-references-to-new-objects
  "For each subject, make a new object matching the template, marked as
  a selector when the subject is, and make it the subject's content.
  The template must not describe a uniquely named object.
  Return the store and the new object ids."
  [store subject-ids template]
  (assert (not (uniquely-identified-object? template)))
  (reduce (fn [[store object-ids] subject-id]
            (let [[store object-id] (adjust-flavors-and-create-entity
                                     template subject-id subject-id
                                     :after false store)]
              [store (conj object-ids object-id)]))
          [store []] subject-ids))

(defn- change-object-references-to-named-object
  "Get or make an object with the name, satisfying the template, which
  must include the name, and make it the content of each subject.
  Return the store and the object id."
  [store subject-ids name template]
  (assert (not (generic-primitive? name)) name)
  (let [order-element (order-element-for-item
                       (id->element (first subject-ids) store) store)
        [store-with-object object-id remainder]
        (get-or-make-ordered-object-by-name
         store name template (content order-element) :after false)
        store-with-object (update-source store-with-object
                                         (:item-id order-element) remainder)
        store-with-replacements (reduce
                                 (fn [store subject-id]
                                   (update-change-content
                                    store subject-id object-id))
                                 store-with-object subject-ids)]
    [store-with-replacements [object-id]]))

(defn set-object-reference-content
  "Handle the special case of set-content when the value goes into a
  place that must hold a named object. So the new content has to be an
  object whose name matches the to value. If the name is generic, each
  subject gets a new object with that name, marked as a selector when
  the subject is. Otherwise, get or make an object with the name, and
  swap it in. Return nil if no subject was changed."
  [store {:keys [subject-ids template virtual-object-reference-template
                 client-id to]}]
  (let [object-template (or
                         ;; A virtual object reference.
                         virtual-object-reference-template
                         ;; An existing object reference.
                         (content (final-template template)))
        _ (assert (object? object-template))
        name (text->value to)
        ;; Replace generic contents with nil, so a name will match a
        ;; generic, and a generic name will fall into the template's
        ;; generic name, rather than adding a second one.
        strip-generic #(replace-matching-contents % #{'anything 'nothing} nil)
        ;; If the template has an existing name element with a generic
        ;; name, the name the user gives will replace the generic
        ;; name. Otherwise, the user's name gets a new element.
        named-template (make-tree-object-copying-id
                        object-template
                        (->> (merge-element-lists
                              (all-elements (strip-generic object-template))
                              [(strip-generic `(~name (~name-label)))])
                             (map #(replace-matching-contents
                                    % nil? 'anything))))
        [new-store object-ids]
        (if (generic-primitive? name)
          ;; Each subject gets a new object.
          (change-object-references-to-new-objects
           store subject-ids named-template)
          (change-object-references-to-named-object
           store subject-ids name named-template))]
    (when (seq object-ids)
      (add-following-selection-by-ids
       new-store client-id
       (keep #(first (target-label->ids new-store % name-label-id))
             object-ids)))))

(defn set-content-in-new-object
  "For each subject, which must be an element whose content is an
  object, put the value into that object: into the element chosen by
  best-element-to-hold-value, if there is one, and otherwise into a new
  unlabeled element after the object's other elements. Select the
  elements that got the content."
  [store subject-ids client-id value]
  (let [[ids store]
        (threaded-map
         (fn [subject-id store]
           (let [subject (id->entity subject-id store)
                 object (content subject)
                 _ (assert (and (element? subject) (object? object)) subject)
                 slot (best-element-to-hold-value object value)]
             (if slot
               [(:item-id slot)
                (update-change-content store (:item-id slot) value)]
               (let [elements (ordered-entities
                               (filter semantic-element?
                                       (forward-elements object)))
                     adjacent-id (if (seq elements)
                                   (:item-id (last elements))
                                   (:item-id object))
                     [store [id]] (create-possible-selector-entities
                                   value [(:item-id object)] [adjacent-id]
                                   :after false store)]
                 [id store]))))
         subject-ids store)]
    (add-following-selection-by-ids store client-id ids)))

(defn named-object-expected?
  "Return true if the specification calls for a named object: either it
  has a :virtual-object-reference-template, or its :template is a
  named object, or is an element whose content is a named object."
  [{:keys [template virtual-object-reference-template]}]
  (or virtual-object-reference-template
      (let [template (final-template template)]
        (or (named-object? template)
            (and (element? template)
                 (named-object? (content template)))))))

(defn virtual-object-created?
  "Return true if the action is on a virtual item whose template is an
  element with an object as its content, so that the item was just
  created holding a new object."
  [{:keys [virtual template]}]
  (and virtual
       (let [template (final-template template)]
         (and (element? template)
              (object? (content template))))))

(declare do-delete)

(defn- set-content
  "Set the content the client asked for, returning the new store, or
  nil if nothing should change."
  [store {:keys [subject-ids client-id component from to template
                 new-subjects]
          :as arguments}]
  (when (and from to (seq subject-ids)
             ;; Typing at a component that shows sub-components, like
             ;; an object with its elements, must not replace them all.
             (empty? (:id->subcomponent @component))
             (every? (fn [id] (link-id? (store-item-id id))) subject-ids)
             ;; New subjects were just created from virtuals, so even an
             ;; unchanged value asks for them to be kept.
             (or new-subjects (not (equivalent-primitives? from to)))
             (every? #(current-content-matches-from? store % from)
                     subject-ids))
    (let [value (text->value to)
          ;; If we are changing the name of a single object, find that
          ;; object.
          renamed-object-id
          (let [subject-id (first subject-ids)]
            (when (and (= (count subject-ids) 1)
                       (not (reverse-id? subject-id)))
              (let [target-id (id->target store subject-id)
                    element (id->entity subject-id store)]
                (when (and (object-id? target-id)
                           (name-element? element))
                  target-id))))]
      (cond
        ;; Blanking a non-selector that holds a label object means the
        ;; same thing as deleting it.
        (and (= value 'anything)
             (every? (fn [id]
                       (let [subject (id->entity id store)]
                         (and (not (selector? subject))
                              (label-object? (content subject)))))
                     subject-ids))
        (do-delete store arguments)
        (named-object-expected? arguments)
        (set-object-reference-content store arguments)
        (virtual-object-created? arguments)
        (set-content-in-new-object store subject-ids client-id value)
        ;; A selector that gets an identifying name is replaced by a
        ;; non-selector object with the name.
        (selector-getting-identifying-name? store renamed-object-id value)
        (let [_ (println "Replacing selector" renamed-object-id
                         "by object named" value)
              naming-element-id (first subject-ids)
              ;; The replacement's name is the existing name element,
              ;; with the new content.
              name-element (make-tree-element
                            value
                            (all-elements (semantic-to-tree
                                           (id->entity naming-element-id
                                                       store))))
              [store ids] (replace-renamed-selector
                           store renamed-object-id name-element)]
          (add-following-selection-by-ids store client-id ids))
        :else
        (let [;; Find any existing object that already has the new name,
              ;; to merge with afterwards.
              donor-id (when renamed-object-id
                         (object-to-merge-into-renamed
                          store renamed-object-id value))
              _ (println "Setting" (count subject-ids) "items from" from "to"
                         (if (object-id? value)
                           (object-semantic-to-tree (id->entity value store))
                           value))
              store (reduce
                     (fn [store id]
                       (update-change-content store id value template))
                     store subject-ids)
              store (cond-> store
                      ;; Merge the renamed object with the object that
                      ;; already had its new name, if the rename took effect.
                      (and donor-id
                           (interned-object?
                            (id->entity renamed-object-id store)))
                      (merge-objects renamed-object-id donor-id)
                      ;; If the rename made the object uniquely identified,
                      ;; the links holding it can no longer be transparent.
                      renamed-object-id
                      (remove-stale-holder-transparency renamed-object-id)
                      ;; If the rename made the object no longer uniquely
                      ;; identified, selectors can no longer hold it.
                      renamed-object-id
                      (replace-unidentified-object-in-selectors
                       renamed-object-id))]
          ;; We might have set the content on a virtual item.
          ;; This will make sure any newly created item is selected.
          (add-following-selection-by-ids store client-id subject-ids))))))

(defn do-set-content
  "Set the content the client asked for. If the subjects were just
  created from virtuals and the content gave one of them a problem,
  like a vacuous column header, return nil, so that the virtuals are
  never created."
  [store {:keys [subject-ids new-subjects] :as arguments}]
  (let [new-store (set-content store arguments)]
    (if new-subjects
      (reduce (fn [new-store id]
                (some-> new-store (abandon-problem-changes id)))
              new-store subject-ids)
      new-store)))

(defn do-add-twin
  [store {:keys [subject-ids template virtual session-state client-id]
          :as arguments}]
  ;; A virtual item has nothing to twin, so do nothing.
  (when (and (not virtual) (not= (content template) :singular))
    (let [template (cond (not template) 'anything
                         (object? template) (do (assert
                                                 (named-object-expected?
                                                  arguments))
                                                `(~template))
                         true template)
          [store ids] (create-possible-selector-entities
                       template
                       (map #(id->target store %) subject-ids)
                       subject-ids
                       :after true store)]
      (add-following-selection-by-ids store client-id ids))))

(defn do-add-element
  "Add an element to each subject, unless the subjects are already new,
  in which case virtual items got added, so just select the subjects."
  [store {:keys [subject-ids session-state client-id new-subjects]}]
  (let [[store ids] (if new-subjects
                      [store subject-ids]
                      (create-possible-selector-entities
                       `(~'anything) subject-ids subject-ids
                       :before false store))]
    (add-following-selection-by-ids store client-id ids)))

(defn- swappable-endpoint?
  "Return whether a link endpoint is acceptable as both the target and
  the source of a link."
  [endpoint]
  (or (symbol? endpoint) (object-id? endpoint)))

(defn do-reverse-direction
  "For each subject that is a link whose source and target can legally
  be swapped, swap them. A subject that is an object whose
  corresponding past subject is a link is replaced by that link.
  Swapped links keep their transparency, seen from their new
  directions. Select the swapped links as seen from their subjects'
  new directions. Does nothing if no subject qualifies."
  [store {:keys [subject-ids past-subject-ids session-state client-id]}]
  (let [candidate-ids (map (fn [id past-id]
                             (if (and (object-id? id)
                                      past-id
                                      (link-id? (store-item-id past-id)))
                               past-id
                               id))
                           subject-ids
                           (concat (first past-subject-ids) (repeat nil)))
        swapped-ids (filter (fn [id]
                              (let [store-id (store-item-id id)]
                                (and (link-id? store-id)
                                     (swappable-endpoint?
                                      (id->target store store-id))
                                     (swappable-endpoint?
                                      (id->source store store-id)))))
                            candidate-ids)]
    (when (seq swapped-ids)
      (let [store (reduce (fn [store id]
                            (let [store-id (store-item-id id)
                                  target (id->target store store-id)
                                  source (id->source store store-id)]
                              (-> store
                                  (update-target store-id source)
                                  (update-source store-id target)
                                  (reverse-transparency-direction store-id))))
                          store swapped-ids)]
        (add-following-selection-by-ids
         store client-id (map flip-id-direction swapped-ids))))))

(defn do-add-label
  [store {:keys [subject-ids session-state client-id]}]
  ;; We disallow adding a label to a label.
  (when (not-any? #(label-element? (id->entity % store)) subject-ids)
    (let [[store ids] (create-possible-selector-entities
                       `(~label-object-template) subject-ids subject-ids
                       :before false store)]
      (add-following-selection-by-ids store client-id ids))))

(defn do-make-name
  "For each subject that is an object, add a new name element (content
  'anything, with a name-label). For each subject that is an element
  whose target is an object and whose content is a string or 'anything,
  add a name-label element to the subject, making it a name of that
  object. Does nothing to other subjects."
  [store {:keys [subject-ids session-state client-id]}]
  (let [;; the objects that will get name elements added
        object-ids (filter object-id? subject-ids)
        ;; the elements that will become name elements
        name-ids (filter (fn [id]
                           (and (link-id? id)
                                (object-id? (id->target store id))
                                (let [element-content (id->source store id)]
                                  (or (string? element-content)
                                      (= element-content 'anything)))))
                         subject-ids)

        ;; TODO: !!! The following doesn't work correctly when there are
        ;; several different subjects turned into non-trivial names,
        ;; which can happen in a batch-edit where there are multiple
        ;; object matches leading to element matches all with the same
        ;; non-name content.

        ;; If a single subject is being turned into a non-trivial name
        ;; of an object, find any existing object that already has that
        ;; name, to merge into afterwards.
        name-id (first name-ids)
        renamed-object-id (when (= (count name-ids) 1)
                            (id->target store name-id))
        name (when renamed-object-id (id->source store name-id))
        donor-id (when renamed-object-id
                   (object-to-merge-into-renamed
                    store renamed-object-id name))]
    (when (or (seq object-ids) (seq name-ids))
      (let [;; Add names to objects.
            [store object-new-ids] (create-possible-selector-entities
                                    `(~'anything (~name-label))
                                    object-ids object-ids
                                    :before false store)
            ;; Turn elements into names.
            [store name-new-ids]
            (if (selector-getting-identifying-name?
                 store renamed-object-id name)
              ;; A selector that gets an identifying name is replaced by
              ;; a non-selector object with the name. The replacement's
              ;; name is the subject element, made a name.
              (replace-renamed-selector
               store renamed-object-id
               (add-elements-to-entity
                (semantic-to-tree (id->entity name-id store))
                [`(~name-label)]))
              (let [[store name-new-ids] (create-possible-selector-entities
                                          `(~name-label) name-ids name-ids
                                          :before false store)
                    ;; Merge the newly-named object with the object that
                    ;; already had that name, if the naming took effect.
                    store (cond-> store
                            (and donor-id
                                 (interned-object?
                                  (id->entity renamed-object-id store)))
                            (merge-objects renamed-object-id donor-id))
                    ;; If the naming made the object uniquely identified,
                    ;; the links holding it can no longer be transparent.
                    store (cond-> store
                            renamed-object-id
                            (remove-stale-holder-transparency
                             renamed-object-id))]
                [store name-new-ids]))]
        (add-following-selection-by-ids
         store client-id (concat object-new-ids name-new-ids))))))

(defn- non-blank-primitive?
  "Return whether the value is a primitive that says something, rather
  than an id or a blank."
  [value]
  (and (not (item-id? value))
       (not (generic-primitive? value))))

(defn- move-content-into-new-object
  "Get the subject's content, and remove any name marks it had, It the
  content was a name, get or make an object with that name. If it
  wasn't a name, make a new object holding an element with the
  content. Return the updated store and the id of the object."
  [store subject-id]
  (let [subject (id->entity subject-id store)
        current (content subject)
        name-marks (content->elements subject name-label)
        store (reduce remove-entity-by-id store (map :item-id name-marks))
        object-template (make-tree-object
                         [(if (seq name-marks)
                            `(~current (~name-label))
                            current)])]
    (adjust-flavors-and-create-entity object-template subject-id subject-id
                                      :after false store)))

(defn do-make-object
  "Set the content(s) of the subject element(s) to object(s). Does
  nothing to subjects that are not elements.
    * If the subject is a name, and the template is 'anything or
      :singular, the new content becomes an object with that name, and
      the subject element stops being a name.
    * If the subject is not a name, the template is 'anything or
      :singular, and the subject's current content is a non-blank
      primitive, it's content becomes a new object that holds an
      element with the old content.
  
    * Otherwise, if the subject is not a name, and doesn't already
      hold an object, the subject's content becomes a new object
      matching the template."
  [store {:keys [subject-ids template virtual-object-reference-template
                 client-id]}]
  (let [;; Since our subject is an element holding the current
        ;; content, the template we get is typically the template for
        ;; the element as a whole. If the template we are given is an
        ;; element, we're in that case, and we need to use its content
        ;; as our template.
        content-template (or virtual-object-reference-template
                             (cond-> (final-template template)
                               element? content))
        ;; Turn generic templates into objects.
        template (if (generic-primitive? content-template)
                   (make-tree-object [])
                   content-template)
        [store ids-to-select]
        (if (object? template)
          (reduce (fn [[store ids-to-select] subject-id]
                    (let [subject (id->entity subject-id store)
                          current (directed-id->content-value
                                   store subject-id)]
                      (cond
                        ;; Don't set the content if our subject isn't an
                        ;; element.
                        (not (link-id? (store-item-id subject-id)))
                        [store ids-to-select]
                        ;; A non-blank primitive, or the primitive content
                        ;; of a name, moves into the new object, but only
                        ;; for a generic template.
                        (or (non-blank-primitive? current)
                            (and (generic-primitive? current)
                                 (name-element? subject)))
                        (if (#{'anything :singular} content-template)
                          (let [[store object-id]
                                (move-content-into-new-object store subject-id)]
                            [store (conj ids-to-select object-id)])
                          [store ids-to-select])
                        ;; Otherwise, don't set the content if our
                        ;; subject is a name.
                        (name-element? subject)
                        [store ids-to-select]
                        ;; Our content is already an object. But if this
                        ;; is a virtual component, it may have been
                        ;; added by the action-data. Don't change it,
                        ;; but ask for it to be selected.
                        (object-id? current)
                        [store (conj ids-to-select current)]
                        :else
                        (let [[s1 object-id]
                              (adjust-flavors-and-create-entity
                               template subject-id subject-id :after false
                               store)]
                          (if (abandon-problem-changes s1 subject-id)
                            [s1 (conj ids-to-select object-id)]
                            [store ids-to-select])))))
                  [store []] subject-ids)
          ;; Our template is not an object, and couldn't be converted
          ;; into one. Do nothing.
          [store []])]
    (when (seq ids-to-select)
      (add-following-selection-by-ids store client-id ids-to-select))))

(defn do-add-row
  [store {:keys [row-id table-id column-ids client-id]}]
  (println "adding row")
  (when (and row-id table-id)
    (let [table-entity (id->entity table-id store)
          row-template (table-row-template table-entity)
          [store ids] (create-possible-selector-entities
                       row-template [nil] [row-id]
                       :after false store)]
      (if (and column-ids client-id)
        ;; Select the cell in the new row that is in the same column
        ;; as the cell that was selected.
        (let [relative-ids (client-id->relative-ids client-id)
              prefix-ids (truncate-at-value relative-ids row-id)
              new-cell-client-id (relative-ids->client-id
                                  (concat prefix-ids
                                          [(first ids) (first column-ids)]))]
          (assoc-in store [:ephemeral-data :following-selection]
                    new-cell-client-id))
        store))))

(defn do-add-column
  [store {:keys [column-ids table-id row-id client-id]}]
  (println "adding column")
  (when (and column-ids table-id)
    (let [column-headers-id (table-column-headers-id table-id store)
          [store ids] (create-possible-selector-entities
                       unspecified-column-header-template
                       [column-headers-id] [(last column-ids)]
                       :after false store)]
      (if (and row-id client-id)
        ;; Select the cell in the new column that is in the same row
        ;; as the cell that was selected.
        (let [relative-ids (client-id->relative-ids client-id)
              prefix-ids (truncate-at-value relative-ids row-id)
              new-cell-client-id (relative-ids->client-id
                                  (concat prefix-ids
                                          [row-id (first ids)]))]
          (assoc-in store [:ephemeral-data :following-selection]
                    new-cell-client-id))
        store))))

(defn empty-content?
  "Return true if the content of the subject is vacuous:
     nil, 'anything, 'nothing, the empty string, or the id of an empty
     object."
  [store id]
  (let [current-content (directed-id->content-value store id)]
    (or (nil? current-content)
        (= current-content 'anything)
        (= current-content 'nothing)
        (= current-content "")
        (and (object-id? current-content)
             (empty? (semantic-elements (id->entity current-content store)))))))

(defn has-displayed-elements?
  "Return true if the entity has a semantic forward element whose
  content is not a universal object. In other words, does it have an
  element that is displayed?"
  [entity]
  (some (fn [element]
          (and (semantic-element? element)
               (not (universal-object? (content element)))))
        (forward-elements entity)))

(defn anonymous-objects?
  "Return true if every subject id is an object that is not uniquely
  identified."
  [store subject-ids]
  (every? (fn [id] (and (object-id? id)
                        (not (uniquely-identified-object?
                              (id->entity id store)))))
          subject-ids))

(defn- replace-unidentified-object-of-changed-element
  "Given the store before and after a change to the element with the
  given id, see if there is an object that became no longer uniquely
  identified. If so, replace it in selectors with new selector
  objects, with each affected selector getting a different object."
  [original-store changed-store id]
  (let [target (id->target original-store (store-item-id id))
        object-candidate (if (link-id? target)
                           (id->target original-store target)
                           target)]
    (cond-> changed-store
      (object-id? object-candidate)
      (replace-unidentified-object-in-selectors object-candidate))))

(defn do-delete
  "Delete the subject ids. Depending on the situation, this may require
  deleting more. The general principle is to delete as little as
  possible, subject to:
    * The UI appearance has to change.
    * Everything that the deletion would cause to disappear from the
      dom that immediately contains the subject has to be deleted.
      For example, if deleting content would make an element no longer
      satisfy the template, then the whole element should be deleted."
  [store {:keys [subject-ids past-subject-ids template complete-entity
                 virtual tab-id]}]
  (assert (= (count subject-ids) (count (distinct subject-ids)))
          subject-ids)
  (cond
    (if (every? #(= % tab-id) subject-ids)
      ;; We are trying to delete a tab. Disallow it if this is the
      ;; only one.
      (let [tabs (matching-items tab-query store)]
        (println "Total tabs" (count tabs))
        (= (count tabs) 1))
      ;; A delete on a virtual item deletes the item for the containing
      ;; dom, because the virtual isn't created when the action data is
      ;; made. Don't delete if that item has elements being displayed.
      (and virtual
           (some (fn [id] (has-displayed-elements? (id->entity id store)))
                 subject-ids)))
    nil
    ;; If the subjects are objects, and the template doesn't call for
    ;; an object. Remove the objects, while leaving the elements that
    ;; hold them intact, with 'nothing as content. An object that is
    ;; still held somewhere else is kept.
    (and (every? object-id? subject-ids)
         (not (object? template))
         (not (and (element? template) (object? (content template)))))
    (let [holder-ids (filter
                      (fn [id] (some #{(directed-id->content-value store id)}
                                     subject-ids))
                      (first past-subject-ids))
          store (reduce (fn [store id]
                          (update-change-content store id 'anything))
                        store holder-ids)]
      (reduce (fn [store id]
                (cond-> store
                  (empty? (source->ids store id))
                  (remove-entity-by-id (store-item-id id))))
              store subject-ids))
    ;; In these cases, we want to remove the entire subject-id, not
    ;; just its current content.
    (or
     ;; The component consists of nothing but the content.
     complete-entity
     ;; The template requires an object as content, deleting just
     ;; the content would make the whole element disappear from the UI,
     ;; so our action should match that.
     (and (element? template) (object? (content template)))
     ;; The subject is an object. There's no other candidate to delete.
     (some object-id? subject-ids)
     ;; The content is trivial. Maybe non-trivial content was just deleted.
     (every? #(empty-content? store %) subject-ids))
    (when (not= (content template) :singular)
      (reduce (fn [store id]
                ;; We want the target id here, no matter what direction
                ;; the element-id has, because that is the id that
                ;; abandon-problem-changes needs to check from.
                (let [store-id (store-item-id id)
                      target (id->target store store-id)
                      modified (remove-entity-by-id store store-id)]
                  (replace-unidentified-object-of-changed-element
                   store
                   (if (item-id? target)
                     (or (abandon-problem-changes modified target) store)
                     modified)
                   id)))
              store subject-ids))
    ;; We have non-trivial content in a context where deleting the
    ;; entire element would cause label doms to disappear. So we
    ;; instead replace the content with the empty content. If the user
    ;; wants to delete the whole thing, they can just delete again,
    ;; and we'll be in the first case.
    :else
    (reduce (fn [store id]
              (replace-unidentified-object-of-changed-element
               store (update-change-content store id 'anything) id))
            store subject-ids)))

(defn do-delete-row
  [store {:keys [row-id]}]
  (println "deleting row")
  (when row-id
    (remove-entity-by-id store row-id)))

(defn do-delete-column
  [store {:keys [column-ids table-id]}]
  (println "deleting column")
  (when (and column-ids table-id)
    (let [column-headers-id (table-column-headers-id table-id store)
          column-headers-entity (id->entity column-headers-id store)
          columns (semantic-elements column-headers-entity)]
      (when (and (> (count columns) 1) ; Don't remove the last column.
                 (= (count column-ids) 1)) ; Don't remove multiple columns.
        (remove-entity-by-id store (first column-ids))))))

(defn id-to-open
  "Return the id of the item to open, given the action data, or nil if
  there is nothing to open. If the user clicked on an object reference,
  the item is the referenced object. Otherwise, it is the first
  subject, except that in two cases we want to show the subject of the
  subject's link, rather than the subject, itself:
     * The subject is an element with nothing but a label.
     * The subject is the current root."
  [store {:keys [subject-ids object-reference-id session-state]}]
  (or object-reference-id
      (when-let [subject-id (first subject-ids)]
        (let [root-id (map-reporter-get-current (:client-state session-state)
                                                :root-id)
              link-subject (directed-id->subject-value store subject-id)
              show-link-subject (when (item-id? link-subject)
                                  (or (let [entity (id->entity subject-id store)
                                            displayed-elements
                                            (semantic-elements entity)]
                                        (and (<= (count displayed-elements) 1)
                                             (every? label-element?
                                                     displayed-elements)))
                                      (= subject-id root-id)))]
          (if show-link-subject link-subject subject-id)))))

(defn do-open-in-new-tab
  "Add a tab that examines the subject, or the object it references,
  and make it the current tab."
  [store {:keys [session-state] :as action-data}]
  (when-let [id (id-to-open store action-data)]
    (let [[store tab-id] (add-item-tab store id)]
      {:store store
       :root-id tab-id
       :set-url (str (:url-path session-state)
                     "?root=" (id->string tab-id))})))

(defn do-open-in-new-window
  "Open a new window that examines the subject, or the object it
  references."
  [store action-data]
  (when-let [id (id-to-open store action-data)]
    {:store store
     :open (str "?root=" (id->string id))}))

(defn matching-element-ids
  "Given an id and an id that is a template for one of its elements,
  return the ids of the elements that matches it."
  [id template-id store]
  (when id
    (let [query (selector->term-query
                 (id->entity template-id store))]
      (map :item-id
       (matching-elements query (id->entity id store))))))

(defn do-batch-edit
  [store {:keys [query-ids stack-ids
                 selected-index selection-sequence must-show-label
                 session-state client-id]}]
  (let [ephemeral-id (:session-ephemeral-id session-state)
        ephemeral-item (id->entity ephemeral-id store)]
    (if query-ids
      (let [[new-ids [store _]]
            ;; For each of query-id and stack-id, replace the
            ;; ephemeral item's elements with the new elements.
            (reduce
             ;; This function returns a list of new ids, plus a new
             ;; [store order] pair.
             (fn [[_ [store order]] [item-label ids]]
               (let [item (label->element ephemeral-item item-label)
                     target-id (:item-id item)
                     new-lists (map #(ordered-semantic-to-tree
                                      (id->entity % store))
                                    ids)
                     store (remove-semantic-elements store (:item-id item))]
                 (threaded-map
                  (fn [new-list [store order]]
                    (let [[store id remainder]
                          (update-add-element-with-order-and-ephemeral
                           store target-id new-list
                           order :before :false)]
                      [id [store remainder]]))
                  new-lists
                  [store order])))
             [nil [store initial]]
             [[:batch-query query-ids]
              ;; By passing the stack ids last, the new ids
              ;; corresponding to them will be what the reduce
              ;; returns.
              [:batch-stack stack-ids]])
            selected-ids (when selected-index
                           (reduce
                            (fn [ids template-id]
                              (mapcat (fn [id] (matching-element-ids
                                                 id template-id store))
                                      ids))
                            [(nth new-ids selected-index)]
                            selection-sequence))]
        {:store (-> store
                    (update-equivalent-undo-point true)
                    (add-following-selection-by-ids client-id selected-ids))
         :batch-editing true})
      ;; TODO: This can be confusing when the user has something selected that
      ;; doesn't have batch editing information. Check for no selection before
      ;; doing this.
      (when (seq (semantic-elements
                  (label->element ephemeral-item :batch-query)))
        ;; Reuse the last batch edit specification.
        {:store store
         :batch-editing true}))))

(defn do-quit-batch-edit
  [mutable-store session-state]
  (map-reporter-reset! (:client-state session-state)
                       {:batch-editing false})
  {})

(defn normalize-handler-response
  "Whatever format the handler's response, normalize it to be a pair of
  an updated store and a map of data for the client.
  The store argument must be the original store, without any virtuals
  instantiated. It's the store we return if the handler returns nil."
  [response store]
  (if response
    (if (satisfies? Store response)
      [response {}]
      (do
        (assert (map? response))
        (assert (:store response))
        [(:store response) (dissoc response :store)]))
    (do (println "handler didn't update store.")
        [store {}])))

(defn get-contextual-handler
  "Return the handler for the command.
  A handler is a function of the current store and a map of arguments
  and action data. If it doesn't want to make any changes, it must
  return nil (which tells the calling code to throw out any virtual
  instantiations it made to prepare for the handler). Otherwise it
  either returns a revised store, or a map with a :store value and any
  additional information it wants to convey."
  [action]
  ({:add-element do-add-element
    :reverse-direction do-reverse-direction
    :add-label do-add-label
    :make-name do-make-name
    :make-object do-make-object
    :add-twin do-add-twin
    :add-row do-add-row
    :add-column do-add-column
    :delete do-delete
    :delete-row do-delete-row
    :delete-column do-delete-column
    :set-content do-set-content
    :open-in-new-tab do-open-in-new-tab
    :open-in-new-window do-open-in-new-window
    :batch-edit do-batch-edit}
   action))

(defn do-contextual-action
  "Do an action that applies to a DOM component, and whose
  interpretation depends on that component. We will call a contextual
  action handler with a map of the action data for the component,
  which includes the :template that corresponds to its subject ids,
  plus :virtual, :complete-entity, and
  :virtual-object-reference-template from the spec,
  plus :client-id, :session-state, and any other arguments the client
  provided, plus :new-subjects, which is true if the first subject id
  was not known in the store before the action. In addition to information
  for the client, the handler can also specify whether we
  are :batch-editing, and a new :root-id."
  [mutable-store session-state [action-type client-id & {:as client-args}]]
  (let [handler (get-contextual-handler action-type) 
        manager (:dom-manager session-state)
        ephemeral-id (:session-ephemeral-id session-state)]
    (cond (not handler)
          (println "Unhandled action type:" action-type)
          (not client-id)
          (println "No context specified:" action-type)
          :else
          (let [_ (println "command: "
                           (map simplify-for-print
                                (list* action-type client-id
                                       (map concat (seq client-args)))))
                result
                (store-update-control-return!
                 mutable-store
                 (fn [store]
                   (let [history-store (update
                                        store :ephemeral-data
                                        #(-> %
                                             (assoc
                                              :preceding-selection client-id)
                                             (dissoc
                                              :following-selection
                                              :following-selection-by-ids)))
                         action-data (client-id->action-data
                                      @manager client-id action-type
                                      history-store)
                         spec (:dom-specification @(:component action-data))
                         spec-info (select-keys
                                    spec [:virtual :complete-entity
                                          :virtual-object-reference-template
                                          :object-reference-id])
                         subject-ids (:subject-ids action-data)
                         new-subjects (and (seq subject-ids)
                                           (not (id-known?
                                                 store
                                                 (store-item-id
                                                  (first subject-ids)))))
                         arguments (-> action-data
                                       (into spec-info)
                                       (into client-args)
                                       (assoc :session-state session-state
                                              :client-id client-id)
                                       (cond-> new-subjects
                                         (assoc :new-subjects true)))
                         _ (println "HANDLER ARGUMENTS: "
                                    (simplify-for-print
                                     (dissoc arguments :session-state)))
                         store-with-virtuals (or (:store action-data)
                                                 history-store)
                         response (when action-data
                                    (handler
                                     (update-equivalent-undo-point
                                      store-with-virtuals false)
                                     arguments))
                         [updated-store client-info]
                         (normalize-handler-response response store)
                         updated-store (tabs-cleanup updated-store)
                         {:keys [following-selection
                                 following-selection-by-ids]}
                         (when response (:ephemeral-data updated-store))
                         ;; If the user is typing into a field, and
                         ;; then clicks somewhere else, we don't want
                         ;; our filling in the content to change the
                         ;; new selection. So we tell the client to
                         ;; make a new selection only if the current
                         ;; selection is still the item we are acting
                         ;; on.
                         if-selected (when
                                         (and (or following-selection
                                                  following-selection-by-ids)
                                              client-id )
                                       [client-id])
                         client-info
                         (assoc client-info
                                :select following-selection
                                :select-by-ids following-selection-by-ids
                                :if-selected if-selected)]
                     [updated-store client-info])))]
            (when (contains? result :batch-editing)
              (map-reporter-reset! (:client-state session-state)
                                   {:batch-editing (:batch-editing result)}))
            (when (contains? result :root-id)
              (map-reporter-reset! (:client-state session-state)
                                   {:root-id (:root-id result)}))
            (dissoc result :batch-editing :root-id)))))

;;; While do-selected takes a client id, like a contextual action
;;; does, it doesn't rely on what that client id references. In
;;; particular, it does not want to create more items if a virtual id
;;; is selected. So it can't be handled like other contextual
;;; handlers.
(defn do-selected
  [mutable-store session-state client-id & _]
  (when client-id
    (let [{:keys [client-state dom-manager]} session-state
          action-data (client-id->action-data
                       @dom-manager client-id :select
                       (current-store mutable-store))
          {:keys [tab-id]} action-data]
      (map-reporter-reset! client-state {:select-by-ids nil
                                         :if-selected nil})
      (when tab-id
        (do
          (map-reporter-reset! client-state {:root-id tab-id})
          {:set-url (str (:url-path session-state)
                         "?root=" (id->string tab-id))})))))

(defn do-undo
  [mutable-store session-state & _]
  (let [old-store (current-store mutable-store)]
    (undo! mutable-store)
    (when (not= old-store (current-store mutable-store))
      (when-let [preceding (get-in old-store
                                   [:ephemeral-data :preceding-selection])]
        {:select preceding}))))

(defn do-redo
  [mutable-store session-state & _]
  (let [old-store (current-store mutable-store)]
    (redo! mutable-store)
    (when (not= old-store (current-store mutable-store))
      (when-let [following (get-in (current-store mutable-store)
                                   [:ephemeral-data :following-selection])]
        {:select following}))))

;;; TODO: Check for :handle-action, and do what it says. In
;;; particular, there should be a version that takes keyword arguments
;;; of special handlers for specific actions.
(defn do-action
  "Update the store, in accordance with the action, and return a map
  of any additional instructions to give the client.
  The map can have any of:
                  :open  A url to open in a new window
               :set-url  A url to set as the current url
                :select  A client id to select
  
         :select-by-ids  A [client-id store-ids] pair that means
                         that the first time we send a dom to the
                         client that shows one of the stored-ids, we
                         would also like to send the client a select
                         request for it. And if we have a choice of
                         doms, we prefer to select the one most similar
                         to the client-id.
           :if-selected  A seq of client ids, one of which must currently
                         be selected by the client for :select or 
                         :select-by-ids to have an effect."
  [mutable-store session-state action]
  (let [[action-type & extra-args] action]
    (println)
    (println)
    (println "DOING ACTION " action-type)
    (if-let [handler (case action-type
                       :undo do-undo
                       :redo do-redo
                       :selected do-selected
                       :quit-batch-edit do-quit-batch-edit
                       nil)]
      (do (println "command: " (map simplify-for-print action))
          (apply handler mutable-store session-state extra-args))
      (if (= (mod (count action) 2) 0)
        (do-contextual-action mutable-store session-state action)
        (println "Error: odd number of keyword/argument pairs:" action)))))

(defn do-actions
  "Run the actions, and return any additional information to be returned
  to the client."
  [mutable-store session-state action-sequence]
  (try
    (let [client-info
          (reduce (fn [client-info action]
                    (let [for-client
                          (do-action mutable-store session-state action)]
                      (println "Equivalent undo:"
                               (equivalent-undo-point?
                                (current-store mutable-store)))
                      (println "for client " (simplify-for-print for-client))
                      (into (cond-> client-info
                              (or (:select for-client)
                                  (:select-by-ids for-client))
                              ;; Get rid of obsolete selection information.
                              (dissoc :select :select-by-ids :if-selected))
                            (select-keys for-client
                                         [:select :select-by-ids :if-selected
                                          :open :set-url]))))
                  {} action-sequence)]
      (let [{:keys [client-state]} session-state
            root-id (map-reporter-get-current client-state :root-id)]
        ;; If the root id has become invalid, set our copy to nil, and
        ;; tell the client to set its url back to no root
        ;; id. Otherwise, if creating a new tab is undone, the client
        ;; url will still have its old id, and when some new item gets
        ;; that id, we will try to focus on it.
        (if (and root-id
                 (not (:set-url client-info))
                 (not (id-known? (current-store mutable-store) root-id)))
          (do
            (map-reporter-change-value! client-state :root-id (constantly nil))
            (assoc client-info :set-url (str (:url-path session-state) "?")))
          client-info)))
    (catch Exception e
      (queue-to-log [:error (str e)] (:url-path session-state))
      (println "Error" (str e))
      (clojure.stacktrace/print-stack-trace e)
      nil)))

(defn confirm-actions
  "Check that the actions have not already been done, update the
  last-action to reflect that these actions have
  been done, and return the sequence of actions to be done."
  [actions client-state]
  (map-reporter-change-value-control-return!
   client-state :last-action
   (fn [last-action]
     (let [later-times (cond->> (sort (keys actions))
                         last-action
                         (filter #(pos? (compare % last-action))))]
       [(if (empty? later-times) last-action (last later-times))
        (map actions later-times)]))))
