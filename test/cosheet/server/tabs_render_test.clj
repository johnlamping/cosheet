(ns cosheet.server.tabs-render-test
  (:require [clojure.test :refer [deftest is]]
            (cosheet
             [orderable :refer [split initial]]
             [entity :refer [label->elements make-tree-object]]
             [store :refer [new-element-store]]
             store-impl
             [store-utils :refer [add-element add-isolated-element
                                  link-type-object object-type-object]]
             [entity :refer [id->element id->object]]
             [query :refer [matching-elements]]
             [debug :refer [simplify-for-print]]
             entity-impl
             [test-utils :refer [check any as-set]])
            (cosheet.server
             [item-render :refer [render-item-DOM-R
                                  render-virtual-DOM
                                  get-virtual-DOM-rendering-data]]
             [render-utils :refer [make-sequential-template]]
             [model-utils :refer [starting-store add-at-end-of-tabs
                                  tab-object-template
                                  new-table-object-template]]
             [flavors :refer [make-non-semantic-tree-object]]
             [action-data :refer [default-get-action-data
                                  get-item-or-exemplar-action-data
                                  get-item-do-batch-edit-action-data
                                  get-virtual-action-data
                                  composed-get-action-data
                                  parallel-items-get-action-data
                                  parallel-items-get-do-batch-edit-action-data]]
             [tabs-render :refer :all])
             ; :reload
            ))

(defn virt-DOM [] render-virtual-DOM)
(defn tab-DOM [] render-tab-elements-DOM)

(defn virt-RD [] get-virtual-DOM-rendering-data)
(defn tab-RD [] get-tab-elements-rendering-data)

(defn item-AD [] get-item-or-exemplar-action-data)
(defn default-AD [] default-get-action-data)
(defn parallel-AD [] parallel-items-get-action-data)
(defn item-do-batch-AD [] get-item-do-batch-edit-action-data)
(defn parallel-do-batch-AD [] parallel-items-get-do-batch-edit-action-data)
(defn virt-AD [] get-virtual-action-data)
(defn comp-AD [] composed-get-action-data)

(def orderables (reduce (fn [os _]
                          (vec (concat (pop os)
                                       (split (peek os) :after))))
                        [initial]
                        (range 3)))
(def o1 (nth orderables 0))
(def o2 (nth orderables 1))
(def o3 (nth orderables 2))
(def unused-orderable (nth orderables 3))

(deftest tabs-DOM-test
  (let [specification {:priority 1
                       :width 3.0}
        tab-template (fn [names]
                       (tab-object-template
                        names (make-non-semantic-tree-object [:table])))
        [s1 t1-id] (add-at-end-of-tabs (starting-store nil)
                                       (tab-template ["foo"]))
        [s2 t2-id] (add-at-end-of-tabs s1 (tab-template ["foo" "bar"]))
        [store t3-id] (add-at-end-of-tabs s2 (tab-template ["baz" "bletch"]))
        t1 (id->object t1-id store)
        t2 (id->object t2-id store)
        t3 (id->object t3-id store)
        t1-foo  (first (matching-elements "foo" t1))
        t2-foo (first (matching-elements "foo" t2))
        t2-bar (first (matching-elements "bar" t2))
        t3-baz (first (matching-elements "baz" t3))
        t3-bletch (first (matching-elements "bletch" t3))
        spec {:chosen-tab-id (:item-id t1)}
        dom (render-tabs-DOM spec store)
        tabs-dom (nth dom 4)
        virt-tab-dom (nth tabs-dom 3)
        tab3-dom (nth tabs-dom 4)
        tab12-dom (nth tabs-dom 5)
        tab2-dom (nth (nth tab12-dom 3) 2)
        tab1-dom (nth (nth tab12-dom 3) 3)]  
    (is (check
         dom
         [:div {:class "tabs-wrapper"}
          [:div#batch-edit.tool
           [:img {:src "../icons/edit.gif"}]
           [:div.tooltip "batch edit (C-B)"]]
          [:div.toolgap]
          [:div {:class "tabs-holder"}
           [:div]
           [:component
            {:relative-id :virtual-tab
             :target-item-id (:item-id t3)
             :class "tab virtualTab"
             :template (make-sequential-template
                        (tab-object-template nil new-table-object-template)
                        'anything)
             :incoming-subject-is :adjacent
             :use-bigger true
             :virtual true
             :render-dom (virt-DOM)
             :get-action-data [(comp-AD) (item-AD) (virt-AD)]}]
           [:component
            {:relative-id (:item-id t3)
             :width 0.75
             :template (tab-object-template nil nil)
             :render-dom (tab-DOM)
             :get-action-data (item-AD)
             :example-element-ids (as-set [(:item-id t3-baz)
                                           (:item-id t3-bletch)])
             :tab-id (:item-id t3)
             :class "tab"}]
           [:div {:class "tab-tree"}
            [:component
             {:relative-id (:item-id t1)
              :width 1.5
              :template (tab-object-template nil nil)
              :render-dom (tab-DOM)
              :example-element-ids [(:item-id t1-foo)]
              :parallel-ids [(:item-id t1) (:item-id t2)]
              :get-action-data [(parallel-AD) (item-AD)]
              :get-do-batch-edit-action-data [(parallel-do-batch-AD)
                                              (item-do-batch-AD)]
              :class "multi-tab"}]
            [:div {:class "tab-sequence"}
             [:component
              {:relative-id [(:item-id t2) :D1]
               :width 0.75
               :template (make-non-semantic-tree-object [:tab "foo"])
               :render-dom (tab-DOM)
               :example-element-ids [(:item-id t2-bar)]
               :parallel-ids [(:item-id t2)]
               :get-action-data [(parallel-AD) (item-AD)]
               :get-do-batch-edit-action-data [(parallel-do-batch-AD)
                                               (item-do-batch-AD)]
               :tab-id (:item-id t2)
               :class "tab"}]
             [:component
              {:relative-id [(:item-id t1) :D1]
               :width 0.75
               :template (any)
               :render-dom (tab-DOM)
               :example-element-ids []
               :parallel-ids [(:item-id t1)]
               :get-action-data [(parallel-AD) (item-AD)]
               :get-do-batch-edit-action-data [(parallel-do-batch-AD)
                                               (item-do-batch-AD)]
               :tab-id (:item-id t1)
               :class "chosen tab"}]]]]]))
    (is (check
         (render-tab-elements-DOM (second tab3-dom) store)
         (as-set [:div {:class "vertical-stack"}
                  [:component {:relative-id (:item-id t3-baz)
                               :render-dom render-item-DOM-R
                               :complete-entity true
                               :get-action-data (default-AD)
                               :width 0.75
                               :template (any)}]
                  [:component {:relative-id (:item-id t3-bletch)
                               :render-dom render-item-DOM-R
                               :complete-entity true
                               :get-action-data (default-AD)
                               :width 0.75
                               :template (any)}]])))
    (is (check
         (render-virtual-DOM (second virt-tab-dom) store)
         [:div {:class "tab virtualTab selectable virtual"}]))
    (is (check
         (render-tab-elements-DOM (second tab1-dom) store)
         [:component {:relative-id :virtual
                      :class "empty-child"
                      :virtual true
                      :render-dom (virt-DOM)
                      :template 'anything
                      :get-action-data (virt-AD)}]))))
