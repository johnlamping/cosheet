(ns cosheet.server.hierarchy
  (:require (cosheet
             [utils :refer [multiset multiset-diff multiset-sum
                            multiset-to-generating-values update-last]]
             [query :refer [extended-by?]]
             query-impl
             [reporter-macros :refer [let-R]])
            (cosheet.server
             [flavors :refer [entity->canonical-semantic semantic-elements
                              semantic-label-elements
                              selector->fixed-term-with-negations]])))

;;; A hierarchy organizes a sequence of "leaves" into a hierarchy,
;;; based on a multiset of "properties" associated with each leaf.
;;; The hierarchy consists of a vector of nodes, each of which
;;; corresponds to the properties shared by all its descendants. It is
;;; represented as a map that has:
;;;       ::hierarchy-node  true (used to identify hierarchy nodes)
;;;            :properties  A multiset of the properties added by this node.
;;; :cumulative-properties  The multiset union of the properties of this node
;;;                         and all its ancestors.
;;;                :leaves  A vector of leaves whose properties exactly
;;;                         match the cumulative-properties of this node.
;;;                         All leaves must come before all children in the
;;;                         order from which the hierarchy was built. This
;;;                         means that some children may contain leaves that
;;;                         would have qualified to be leaves of the node,
;;;                         except for coming after other non-leaves.
;;;           :child-nodes  An optional vector of child nodes.
;;;      :example-elements  Elements of the node's first descendant leaf
;;;                         that exemplify its properties, chosen so
;;;                         that none is also an example element of an
;;;                         ancestor. Set by hierarchy-by-canonical-info.
;;;
;;; All the functions below that take a node-or-leaf argument also work
;;; on non-hierarchy nodes, which are assumed to be leaves of the hierarchy.
;;; These are interpreted as nodes with just themselves as a leaf,
;;; and no added properties and no child nodes.

(defn hierarchy-node?
  [node]
  (and (map? node)
       (contains? node ::hierarchy-node)))

(defn append-to-hierarchy
  "Given a sub-part of a hierarchy, a leaf, and its properties that are
  not already accounted for by the containing hierarchy, add it into
  the hierarchy. The cumulative properties of all ancestors must also
  be provided.
  Don't merge nodes with empty properties at the top level."
  [hierarchy leaf properties ancestor-properties]
  (let [make-node (fn [leaves properties]
                    {::hierarchy-node true
                     :leaves leaves
                     :properties properties
                     :cumulative-properties (multiset-sum
                                             properties ancestor-properties)})]
    (if (empty? hierarchy)
      [(make-node [leaf] properties)]
      (let [last-entry (last hierarchy)]
        (if (and ;; Don't merge a leaf with empty properties.
             (or (empty? (:properties last-entry)) (empty? properties))
             ;; Unless both are empty and we are not at top level.
             (not (and (not (empty? ancestor-properties))
                       (empty? (:properties last-entry))
                       (empty? properties)))) 
          (conj hierarchy (make-node [leaf] properties))
          (let [[old-only new-only both] (multiset-diff
                                          (:properties last-entry) properties)]
            (if (empty? old-only)
              (update-last
               hierarchy
               (if (and (empty? new-only)
                        (not (contains? last-entry :child-nodes)))
                 (fn [last] (update-in last [:leaves]
                                       #((fnil conj []) % leaf)))
                 (fn [last] (update-in
                             last [:child-nodes]
                             #(append-to-hierarchy
                               % leaf new-only
                               (multiset-sum both ancestor-properties))))))
              (if (empty? both)
                (conj hierarchy (make-node [leaf] properties))
                (append-to-hierarchy
                 (update-last hierarchy
                              (fn [last]
                                (assoc (make-node [] both)
                                       :child-nodes
                                       [(assoc last :properties old-only)])))
                 leaf properties ancestor-properties)))))))))

(defn replace-hierarchy-leaves-by-nodes
  "Given a hierarchy, interpolate nodes as necessary so that if a node
  has leaves, it has only one leaf, and no children."
  [hierarchy]
  (vec
   (mapcat
    (fn [node]
      (let [leaves (:leaves node)
            cum-props (:cumulative-properties node)
            children (when-let [children (:child-nodes node)]
                       (replace-hierarchy-leaves-by-nodes children))]
        (if (and (seq leaves)
                 (or (> (count leaves) 1) (seq (:child-nodes node))))
          (let [children (vec (concat
                               (map (fn [leaf]
                                      {::hierarchy-node true
                                       :leaves [leaf]
                                       :cumulative-properties cum-props})
                                    (:leaves node))
                               children))]
            (if (empty? (:properties node))
              children
              [(-> node
                   (dissoc :leaves)
                   (assoc :child-nodes children))]))
          [(if children (assoc node :child-nodes children) node)])))
    hierarchy)))

(defn hierarchy-node-descendants
  "Return all leaves at or below the node,
  with the node's direct leaves first."
  [node-or-leaf]
  (if (hierarchy-node? node-or-leaf)
    (concat (:leaves node-or-leaf)
            (mapcat hierarchy-node-descendants (:child-nodes node-or-leaf)))
    [node-or-leaf]))

(defn hierarchy-node-next-level
  "Return the concatenation of the leaves and children of the node.
  If any children have empty :properties, splice in their leaves."
  [node-or-leaf]
  (if (hierarchy-node? node-or-leaf)
    (concat (:leaves node-or-leaf)
            (mapcat #(if (empty? (:properties %))
                       (do (assert (empty? (:child-nodes %)))
                           (:leaves %))
                       [%])
                    (:child-nodes node-or-leaf)))
    [node-or-leaf]))

(defn hierarchy-node-leaves
  "Return the leaves at the level of the hierarchy node."
  [node-or-leaf]
  (if (hierarchy-node? node-or-leaf)
    (:leaves node-or-leaf)
    [node-or-leaf]))

(defn hierarchy-node-logical-leaves
  "Return the leaves at the level of the hierarchy node, plus the leaves
   of any children that have no properties."
  [node-or-leaf]
  (if (hierarchy-node? node-or-leaf)
    (concat (:leaves node-or-leaf)
            (mapcat hierarchy-node-logical-leaves
                    (filter #(empty? (:properties %))
                            (:child-nodes node-or-leaf))))
    [node-or-leaf]))

(defn hierarchy-node-properties
  "Return the local properties of the hierarchy node."
  [node-or-leaf]
  (when (hierarchy-node? node-or-leaf)
    (:properties node-or-leaf)))

(def hierarchy-nodes-extent)

;;; TODO: This code should be aware of refinements of properties, not just
;;; added properties.
(defn hierarchy-node-extent
  "Return a seq of descendants of the node that is just big enough
  that their leaves 'cover' all the descendants. That is, for any
  descendant of the node, there is a leaf of the extent whose
  properties are a subset of the properties of the descendant."
  [node]
  (if (seq (:leaves node))
    [(first (:leaves node))]
    ;; Check for a child with no properties. Its leaves work as extents.
    (if-let [child-leaves (seq (filter #(and (not (empty? (:leaves %)))
                                              (empty? (:properties %)))
                                        (:child-nodes node)))]
      [(first (:leaves (first child-leaves)))]
      (hierarchy-nodes-extent (:child-nodes node)))))

(defn hierarchy-nodes-extent
  "Return a seq of descendants of the nodes that is just big enough
  that their leaves 'cover' all the descendants. That is, for any
  descendant of the node, there is a leaf of the extent whose
  properties are a subset of the properties of the descendant."
  [nodes]
  (seq (apply clojure.set/union (map #(set (hierarchy-node-extent %)) nodes))))

;;; The following code assumes that the leaves of a hierarchy are
;;; entity info maps, containing at least the following:
;;;              :entity  The entity that corresponds to the leaf.
;;;   :property-elements  The elements of the entity that contribute
;;;                       to the cumulative properties of this node
;;;                       in the hierarchy. Their canonical-semantics
;;;                       are the properties of the leaf in the hierarchy.

(defn- add-example-elements
  "Given hierarchy nodes and the set of elements that their ancestors
  have taken as example elements, return the nodes with
  :example-elements set on them and on all their descendants."
  [nodes taken]
  (mapv (fn [node]
          (let [example (first (hierarchy-node-descendants node))
                candidates (remove taken (:property-elements example))
                examples (multiset-to-generating-values
                          (:properties node)
                          (map entity->canonical-semantic candidates)
                          candidates)]
            (cond-> (assoc node :example-elements examples)
              (:child-nodes node)
              (update :child-nodes add-example-elements
                      (into taken examples)))))
        nodes))

(defn hierarchy-by-canonical-info
  "Given a sequence of entity info maps, return a hierarchy."
  [entity-info-maps]
  (-> (reduce (fn [hierarchy entity-info-map]
                (append-to-hierarchy
                 hierarchy entity-info-map
                 (multiset (map entity->canonical-semantic
                                (:property-elements entity-info-map)))
                 {}))
              [] entity-info-maps)
      (add-example-elements #{})))

(defn entity-map-by-elements
  "Given an entity and a seq of elements of the entity that characterize
   how it should fit in a hierarchy, return an entity info map."
  [entity elements]
  {:entity entity
   :property-elements elements})

(defn entity-maps-by-elements
  "Given parallel sequences of entities in order, and lists of their
   elements that characterize their properties,
   return entity info maps for each entity."
  [entities elements]
  (map entity-map-by-elements entities elements))

(defn hierarchy-by-selected-elements
  "Given a sequence of entities, and a filter function, generate
   a hierarchy based on their elements that pass the filter function."
  [entities filter-function]
  (let [entities-elements (map #(filter filter-function
                                        (semantic-elements %))
                               entities)
        entity-maps (entity-maps-by-elements entities entities-elements)]
    (println "hierarchy entities elements" entities-elements)
    (hierarchy-by-canonical-info entity-maps)))

(defn hierarchy-by-all-elements
  "Given a sequence of entities, generate a hierarchy based on all their
  elements."
  [entities]
  (hierarchy-by-selected-elements entities #(true)))

(defn hierarchy-by-labels
  "Given a sequence of entities, generate a hierarchy based on all their
  labels."
  [entities]
  (let-R [entities-labels (map semantic-label-elements entities)
          entity-maps (entity-maps-by-elements entities entities-labels)]
    (hierarchy-by-canonical-info entity-maps)))

(defn hierarchy-node-example-elements
  "Given a hierarchy node, return its example elements: elements of its
  shallowest leaf that exemplify its properties, none of which is also
  an example element of an ancestor."
  [node-or-leaf]
  (when (hierarchy-node? node-or-leaf)
    (:example-elements node-or-leaf)))

(defn hierarchy-node-descendant-cover
  "Given a hierarchy node from a hierarchy whose leaves are entity maps
   with selector :entity values, return a seq of its descendants, such
   that the entity of each descendant of the node is an extension of one
   of the entities
   of nodes in the seq."
  [node]
  (let [logical-leaves (hierarchy-node-logical-leaves node)
        leaf-queries (map #(selector->fixed-term-with-negations (:entity %))
                          logical-leaves)]
    (concat logical-leaves
            (filter (fn [descendant]
                      (not-any? (fn [leaf-query]
                                  (extended-by? leaf-query
                                                (:entity descendant)))
                                leaf-queries))
                    (mapcat hierarchy-node-descendant-cover
                            (filter #(not (empty? (:properties %)))
                                    (:child-nodes node)))))))

(defn hierarchy-node-non-immediate-descendant-cover
  "Given a hierarchy node from a hierarchy whose leaves are entity maps
   with selector :entity values, return a seq of its descendants, such
   that the entity of each descendant of the node, other than a leaf or
   logical leaf, is an extension of one of the entities of nodes in the
   seq."
  [node]
  (->> (:child-nodes node)
       ;; Don't consider logical leaves, either.
       (filter #(not (empty? (:properties %))))
       (mapcat hierarchy-node-descendant-cover)))
