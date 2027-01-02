(ns cosheet.dom-utils)

(defn dom-text [target]
  (let [child (.-firstChild target)]
    (or (and child (.-nodeValue child)) "")))

(defn has-class?
  [node class-name]
  (when (and node (exists? node))
    (let [classes (.-classList node)]
      (when (and classes (exists? classes))
        (.contains classes class-name)))))

(defn is-selectable? [node]
  (has-class? node "selectable"))

(defn is-virtual? [node]
  (has-class? node "virtual"))

(defn is-immutable? [node]
  (has-class? node "immutable"))

(defn element-index-in-parent
  "Return the index of the child among the elements of its parent."
  [child]
  (.indexOf (js/Array.from (.-children (.-parentNode child))) child))

(declare first-mutable-selectable-descendant)

(defn first-mutable-selectable-element-starting-at-position
  "Given a node and an element index, return the next selectable element after
  the position, or nil if there is none."
  [node index]
  (first (keep first-mutable-selectable-descendant
               (nthrest (js/Array.from (.-children node)) index))))

(defn first-mutable-selectable-descendant
  "Given a node, return that node if it is selectable, otherwise first
  selectable descendant of the node, or nil if there is none."
  [node]
  (if (and (is-selectable? node) (not (is-immutable? node)))
    node
    (first-mutable-selectable-element-starting-at-position node 0)))

(defn next-mutable-selectable
  "Given a selectable dom element, return the next selectable element
  in tab order, or nil if there is none."
  [node]
  (let [parent (.-parentNode node)]
    (when (and parent (exists? parent))
      (or (first-mutable-selectable-element-starting-at-position
           parent (inc (element-index-in-parent node)))
          (next-mutable-selectable parent)))))

(defn descendant-with-selectable
  "Given a node, if it has selectable children, return it. If a unique
  descendant  does, return it. If none do, return nil, while if more
  than one does, return false."
  [node]
  (let [children (array-seq (.-childNodes node))]
    (if (some is-selectable? children)
      node
      (let [candidates (filter #(not (nil? %))
                               (map descendant-with-selectable children))]
        (cond (empty? candidates) nil
              (empty? (rest candidates)) (first candidates)
              true false)))))

(defn find-selectable
  "Given a target and click event, return the target if it is selectable,
   or the nearest child to the click event, if that child is selectable.
   If neither is found, recurse on the parent node, unless the parent is
   absent or has id \"root\"."
  [target event]
  (when target
    (or
     (if (is-selectable? target)
       target
       (let [holder (descendant-with-selectable target)]
         (when holder
           (let [x (.-clientX event)
                 y (.-clientY event)
                 [closest-child _]
                 (reduce (fn [[closest best-distance] child]
                           (let [rect (.getBoundingClientRect child)
                                 dist (+ (max 0 (- (.-left rect) x))
                                         (max 0 (- x (.-right rect)))
                                         (max 0 (- (.-top rect) y))
                                         (max 0 (- y (.-bottom rect))))]
                             (if (< dist best-distance)
                               [child dist]
                               [closest best-distance])))
                         [nil 1e10]
                         (array-seq (.-childNodes holder)))]
             (when (is-selectable? closest-child)
               closest-child)))))
     (let [parent (.-parentNode target)]
       (when (and parent (exists? parent) (not= (.-id parent) "root"))
         (find-selectable parent event))))))

(defn find-ancestor-with-class
  "Return the first ancestor with the given class,
  not going above max-depth ancestors (if present)"
  [node class-name & [max-depth]]
  (if (has-class? node class-name)
    node
    (when (not= max-depth 0)
      (let [parent (.-parentNode node)]
        (when (and parent (exists? parent))
          (find-ancestor-with-class
           parent class-name (when max-depth (dec max-depth))))))))

(defn offset-parent-below-ancestor
  "Return the offset parent of the node, as long as it is at or below
  the ancestor."
  [node ancestor]
  (when-let [parent (.-offsetParent node)]
    (loop [node (.-parentNode node)]
      (if (= node parent)
        node
        (when (and node (exists? node) (not= node ancestor))
          (recur (.-parentNode node)))))))

(defn offsets-in-ancestor
  "Return the left offset and top offset of the node with respect to
   the given ancestor."
  [node ancestor]
  (if (= node ancestor)
    [0 0]
    (let [offset-parent (offset-parent-below-ancestor node ancestor)]
      (if offset-parent
        (let [[left top] (offsets-in-ancestor offset-parent ancestor)]
          [(+ (.-offsetLeft node) left)
           (+ (.-offsetTop node) top)])
        [0 0]))))

(defn scroll-horizontally-to-be-visible
  "Horizontally scroll the node to be fully visible, assuming that the ancestor
   is the node with the scrolling content."
  [node ancestor]
  (let [[left top] (offsets-in-ancestor node ancestor) 
        right (+ left (.-offsetWidth node) 3)
        available (.-clientWidth ancestor)
        current (.-scrollLeft ancestor)]
    (if (> (- right current) available)
      (set! (.-scrollLeft ancestor) (max 0 (- right available)))
      (if (< left current)
        (set! (.-scrollLeft ancestor) left)))))

(defn scroll-vertically-to-be-visible
  "Vertically scroll the node to be fully visible, assuming that the ancestor
   is the node with the scrolling content."
  [node ancestor]
  (let [[left top] (offsets-in-ancestor node ancestor) 
        bottom (+ top (.-offsetHeight node) 3)
        available (.-clientHeight ancestor)
        current (.-scrollTop ancestor)]
    (if (> (- bottom current) available)
      (set! (.-scrollTop ancestor) (max 0 (- bottom available)))
      (if (< top current)
        (set! (.-scrollTop ancestor) top)))))

(defn scroll-to-be-visible
  "Scroll the node horizontally and vertically to be visible,
  if it is in a table."
  [node]
  (when-let [table-main (find-ancestor-with-class node "table-main")]
    (scroll-horizontally-to-be-visible node table-main))
  (when-let [table-rows (find-ancestor-with-class node "table-rows")]
    (scroll-vertically-to-be-visible node table-rows)))
