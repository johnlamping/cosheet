(ns cosheet.client
  (:require
   reagent.core 
   reagent.dom
   ;; Note: We seem to have to declare any closure packages used by
   ;; our libraries in order for them to be visible to Chrome.
   [cosheet.client-utils :refer [component components add-pending-clean]]
   [cosheet.dom-utils :refer [is-immutable? is-virtual?
                               find-selectable
                               dom-text find-ancestor-with-class
                               next-mutable-selectable]]
   cosheet.hiccup-utils
   [cosheet.ajax :refer [timed-log request-action request-replay
                          ajax-request ajax-if-pending]]
   [cosheet.interaction-state :refer [edit-field-open-on
                                       open-edit-field
                                       open-context-menu
                                       close-context-menu
                                       close-popups
                                       selected deselect
                                       select-and-clear-pending]]
            ))

(reset! components {"root" (reagent.core/atom [:div {:id "root" :version 0}])})

(defn request-set-content
  "Ask the server to set the target's content to value, telling it
  what the target showed, so it can check that nothing has changed."
  [target old-value value]
  (.log js/console (str "storing " value
                        " into " (.-id target)))
  (request-action
   [:set-content (.-id target) :from old-value :to value]))

(defn store-edit-field
  "Store the edit field's value if it differs from what its target
  shows. When always-store-in-virtual is true, also store an unchanged
  value into a virtual target, since even a blank asks for the virtual
  to be created."
  ([] (store-edit-field false))
  ([always-store-in-virtual]
   (let [target @edit-field-open-on]
     (when target
       (let [edit-input (js/document.getElementById "edit-input")
             value (.-value edit-input)
             old-value (dom-text target)]
         (when (or (not= value old-value)
                   (and always-store-in-virtual (is-virtual? target)))
           (request-set-content target old-value value)))))))

(defn store-and-close-popups
  "Store the edit field, and close the popups."
  []
  (store-edit-field)
  (close-popups))

(defn target-in-select-holder? [target]
  (find-ancestor-with-class target "select_holder" 4))

(defn open-new-window-popup
  "Open the popup window for the open in new window command.
  This should be called while in any event handler that will end up opening
  up the window, so we are less likely to be stopped by a popup blocker
  and more likely to get a popup, rather than a new tab."
  []
  (.open
   js/window "" "CosheetNewWindow",
   (str "width=640,height=600,left=150,top=100,centerscreen=yes,toolbar=yes")))

(defn request-command-action
  [logical-target]
  (let [id (.-id logical-target)
        command-name (if (or (clojure.string.ends-with? id "-tool")
                             (clojure.string.ends-with? id "-menu"))
                       (subs id 0 (- (count id) 5))
                       id)
        keyword (case command-name
                  "undo" :undo
                  "redo" :redo
                  "quit-batch-edit" :quit-batch-edit
                  nil)
        contextual-keyword (case command-name
                             "open-in-new-tab" :open-in-new-tab
                             "open-in-new-window" :open-in-new-window
                             "add-twin" :add-twin
                             "add-element" :add-element
                             "reverse-direction" :reverse-direction
                             "add-label" :add-label
                             "make-name" :make-name
                             "make-object" :make-object
                             "add-sibling" :add-sibling
                             "add-row" :add-row
                             "add-column" :add-column
                             "delete-column" :delete-column
                             "delete-row" :delete-row
                             "batch-edit" :batch-edit
                             nil)
        selection @selected]
    (.log js/console (str "command " id))
    (cond keyword
          (request-action [keyword])
          (and contextual-keyword
               (or selection (= contextual-keyword :batch-edit)))
          (do (when (= contextual-keyword :open-in-new-window)
                (open-new-window-popup))
              (request-action [contextual-keyword
                               (when selection (.-id selection))])))))

(defn toolbar-click-handler
  "Handle a click in the toolbar."
  [event]
  (let [target (.-target event)] 
    (.log js/console (str "Command click on id " (.-id target) "."))
    (when-let [command-target
               ;; Many tool clicks are on images. We promote them to
               ;; be on the tool.
               (find-ancestor-with-class target "tool" 1)]
      (store-and-close-popups)
      (request-command-action command-target))))

(defn context-menu-click-handler
  "Handle a click in the context menu."
  [event]
  (let [target (.-target event)]
    (.log js/console (str "Menu click on id " (.-id target) "."))
    ;; Tell the server we have selected the item the menu was opened
    ;; on, then to run the chosen command on it.
    (when-let [selection @selected]
      (request-action [:selected (.-id selection)]))
    (request-command-action target)
    ;; We don't close the menu until we've done the command.
    (store-and-close-popups)))

(defn click-handler
  "Handle a click in the main app."
  [event]
  (let [target (.-target event)
        ;; If a cell is selected, but not being edited, the select holder
        ;; is in front of it, but empty. Move the click to the cell.
        effective-target (if (= (.-id target) "select-holder")
                           @selected target)]
    (.log js/console (str "Click on id " (.-id target) "."))
    (.log js/console (str "with class " (.-className target) "."))
    (when (not (target-in-select-holder? effective-target))
      ;; We have to close popups before selecting, because if the user
      ;; clicks on a different tab, and the client processes that
      ;; first, it will no longer be able to find the dom
      ;; corresponding to the field that had been open.
      (store-and-close-popups)
      (let [selectable (find-selectable effective-target event)]
        (when (not= selectable @selected)
          (if selectable
            (select-and-clear-pending selectable)
            (deselect))
          ;; We have to tell the server about the selection, because
          ;; it needs to know when a different tab has been selected.
          (request-action [:selected (and selectable (.-id selectable))]))))))

(defn double-click-handler
  "Handle a double click in the main app."
  [event]
  (let [target (.-target event)
        ;; If a cell is selected, but not being edited, the select holder
        ;; is in front of it, but empty. Move the click to the cell.
        effective-target (if (= (.-id target) "select-holder")
                           @selected target)]
    (.log js/console (str "Double click on id " (.-id target) "."))
    (.log js/console (str "with class " (.-className target) "."))
    (when (not (target-in-select-holder? effective-target))
      (store-and-close-popups)
      (let [selectable (find-selectable effective-target event)]
        (if selectable
          (do (select-and-clear-pending selectable)
              (when (not (is-immutable? selectable))
                (open-edit-field selectable (dom-text selectable))))
          (deselect))
        (when (not= selectable @selected)
          ;; We have to tell the server about the selection, because
          ;; it needs to know when a different tab has been selected.
          (request-action [:selected (and selectable (.-id selectable))]))))))

(defn contextmenu-handler
  "Handle a contextmenu click in the main app."
  [event]
  (let [target (.-target event)
        ;; If a cell is selected, but not being edited, the select holder
        ;; is in front of it, but empty. Move the click to the cell.
        effective-target (if (= (.-id target) "select-holder")
                           @selected target)]
    (.log js/console (str "Context menu on id " (.-id target) "."))
    (.log js/console (str "with class " (.-className target) "."))
    (.preventDefault event) ;; Stop the browser menu from appearing.
    (when (not (target-in-select-holder? effective-target))
      (store-and-close-popups))
    (if-let [selectable (find-selectable effective-target event)]
      (do (select-and-clear-pending selectable)
          (open-context-menu selectable))
      (deselect))))

(defn document-click-handler
  "Close the context menu if there is a click anywhere outside it."
  [event]
  (let [context-menu (js/document.getElementById "context-menu")]
    (when (not (.contains context-menu (.-target event)))
      (close-context-menu))))

(defn keydown-handler
  [event]
  (let [ctrl (.-ctrlKey event)
        meta (.-metaKey event)
        alt (.-altKey event)
        key (.-key event)
        total-shift (count (filter identity [ctrl alt meta]))]
    (.log js/console
          (str "keydown "
               (if ctrl "ctrl " "") (if alt "alt " "") (if meta "meta " "")
               (str" key " key)))
    (.log js/console
          (str (if @selected "selected " "")
               (if @edit-field-open-on "edit field open " "")
               (if (is-immutable? @selected) "immutable " "")))
    (when (= total-shift 1)
      (case key
        "z" (do (.preventDefault event)
                (if @edit-field-open-on
                  (close-popups)
                  (do (.log js/console "undo")
                      (request-action [:undo]))))
        "y" (do (.preventDefault event)
                (when (not @edit-field-open-on)
                  (do (.log js/console "redo")
                      (request-action [:redo]))))
        "q" (do (.preventDefault event)
                (.log js/console "quit-batch-edit")
                (close-popups)
                (request-action [:quit-batch-edit]))
        nil))
    (when (and alt meta)
      (when (= "r" key)
        (request-replay :all)))
    (when (and ctrl (not alt) (not meta))
      (let [command (case key
                      ("=" "+") [:add-twin] 
                      "." [:add-element]
                      "l" [:add-label]
                      ("s" "#") [:add-sibling]
                      ("-" "_" "r") [:add-row]
                      ("\\" "|" "c") [:add-column]
                      "e" [:open-in-new-tab]
                      "k" [:open-in-new-window]
                      "b" [:batch-edit]
                      nil)
            id (when @selected (.-id @selected))]
        (when (and command (not @edit-field-open-on)
                   (or id (#{:batch-edit :quit-batch-edit} (first command))))
          (.log js/console (str command))
          (when (= (first command) :open-in-new-window)
            (open-new-window-popup))
          (request-action
           (apply vector (first command) id (rest command))))))
    (when (= total-shift 0)
      (if (= (count key) 1)
        ;; The key generates a character in a text field. Open up the
        ;; edit field if necessary.
        (when (and @selected
                   (not (is-immutable? @selected))
                   (not @edit-field-open-on))
          (open-edit-field @selected (str (.-charCode event)))))
      (case key
        "Escape" (close-popups)
        "Enter" (if @edit-field-open-on
                  (do (store-edit-field true)
                      (close-popups))
                  (do (close-popups)
                      ;; Enter at a virtual asks for it to be created,
                      ;; even with no content.
                      (when-let [selection @selected]
                        (when (and (is-virtual? selection)
                                   (not (is-immutable? selection)))
                          (request-set-content selection "" "")))))
        "Delete" (when (and @selected
                            (not @edit-field-open-on))
                   (.log js/console (str [:delete]))
                   (request-action
                    [:delete (.-id @selected)]))
        "Backspace" (when (not @edit-field-open-on)
                      ;; Prevent navigating to prev page.
                      (.preventDefault event)
                      (when @selected
                        (.log js/console
                              (str [:backspace]))
                        (request-action
                         [:delete (.-id @selected)])))
        "Tab" (do (.preventDefault event)
                  (when @edit-field-open-on
                    (store-and-close-popups))
                  (when-let [selection @selected]
                    (when (not (find-ancestor-with-class
                                selection "tabs-holder"))
                      (when-let [next (next-mutable-selectable selection)]
                        (select-and-clear-pending next)))))
        nil))))

(defn unload-handler
  [event]
  (.log js/console "Unloading.")
  (ajax-request {:unload true} 100)
  nil)

(defn ^:export run []
  (let [app (js/document.getElementById "app")
        toolbar (js/document.getElementById "toolbar")
        context-menu (js/document.getElementById "context-menu")]
    (reagent.dom/render [component {:id "root"}] app)
    (.addEventListener app "click" click-handler)
    (.addEventListener app "dblclick" double-click-handler)
    (.addEventListener app "contextmenu" contextmenu-handler)
    (.addEventListener js/document "keydown" keydown-handler)
    (.addEventListener js/document "click" document-click-handler)
    (.addEventListener toolbar "click" toolbar-click-handler)
    (.addEventListener context-menu "click" context-menu-click-handler)
    (.addEventListener js/window "unload" unload-handler))
  (timed-log "page loaded.")
  (add-pending-clean js/window.location.href)
  (ajax-if-pending)) 

