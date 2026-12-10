(ns cosheet.category-change-calculator
  (:require (cosheet [reporter :refer [reporter-data data-attended?
                                        set-attendee! set-attendee-and-call!
                                        remove-attendee! validity-category
                                        make-reporter universal-category
                                        reporter? data-value-or-invalid
                                        value-valid?]]
                      [calculator :refer [modify-and-act! copy-value
                                          copy-value-callback
                                          add-propagate-task
                                          update-to-invalid]]
                      [utils :refer [update-new-further-action]])))

;;; Manage a reporter that forwards requests to another reporter,
;;; while changing the categories of interest. That means that the
;;; value of this reporter won't necessarily agree with the value of
;;; the reporter it forwards to, since this reporter will only be
;;; updated for changes to the forwarded reporter that affect the
;;; specified categories. Put another way, the value of the category
;;; change reporter will be equal to the value of the reporter it
;;; forwards to only with respect to the categories of interest.

;;; The primary use of a category change reporter is when an
;;; application uses only part of the value of some reporter. By
;;; wrapping that reporter in a category change reporter, the
;;; application will only be informed of changes to the part it
;;; depends on. For example, an application reporter that does a query
;;; over a database will only be affected by changes to the database
;;; that might affect the result of its query. By interposing a
;;; reporter with this calculator between the application reporter and
;;; the database, only the relevant demand can be passed to the
;;; database, so the application will only be notified of changes that
;;; could affect the result of the query.

;;; This reporter's data must include
;;;    :value-source  The reporter it forwards to
;;;      :categories  The categories of demand it should pass down.
;;; and may include
;;;   :categories-fn  A function from the value of the value source to
;;;                   the categories of demand. If present, the
;;;                   categories are recomputed each time the value
;;;                   source notifies a change, and :categories holds
;;;                   the categories currently registered.
;;; Without a :categories-fn, the categories may not change once the
;;; category change reporter is created.

(defn- computed-categories
  "Return the set of categories the data's categories-fn gives for the
  value. If the value is invalid, return the data's current categories."
  [data value]
  (let [{:keys [categories categories-fn]} data]
    (if (value-valid? value)
      (let [computed (categories-fn value)]
        (assert (seq computed))
        (set computed))
      categories)))

(declare update-categories-callback)

(defn- update-further-action-for-attendance
  "Add to the reporter data a further action that makes the reporter's
  registration with its value source match the data: registered for
  its categories if it is attended, and not registered otherwise. If
  should-call is true, a registration also calls the callback right
  away."
  [data reporter should-call]
  (let [{:keys [value-source categories categories-fn priority]} data
        key (list :copy-value reporter)]
    (if (data-attended? data)
      (let [action (if should-call
                     set-attendee-and-call!
                     set-attendee!)
            categories (conj categories validity-category)
            callback (if categories-fn
                       update-categories-callback
                       copy-value-callback)]
        (update-new-further-action
         data action value-source key (+ 1 priority) categories callback))
      (update-new-further-action data remove-attendee! value-source key))))

(defn- update-categories
  "Data finalizer for copy-value for a reporter with a categories-fn.
  Recompute the categories from the value just copied, and if they have
  changed and the reporter is attended, request an update of the
  registration with the value source."
  [data reporter cd]
  (let [categories (computed-categories data (data-value-or-invalid data))
        changed (not= categories (:categories data))]
    (if changed
      (cond-> (assoc data :categories categories)
        (data-attended? data)
        (update-further-action-for-attendance reporter false))
      data)))

(defn- update-categories-callback
  "Callback for the value source of a reporter with a categories-fn.
  Copy the value, as copy-value-callback does, but with update-categories
  as the data finalizer."
  [& {[_ reporter] :key source :reporter}]
  (add-propagate-task reporter copy-value reporter source update-categories))

(defn category-change-calculator
  "Calculator that changes the categories of requests."
  [reporter cd]
  (modify-and-act!
   reporter
   (fn [{:keys [value-source categories] :as data}]
     (assert (reporter? value-source))
     (assert (seq categories))
     (-> data
         (assoc :value-source-priority-delta 1)
         (cond-> (not (data-attended? data))
           (update-to-invalid))
         (update-further-action-for-attendance reporter true)))))

(defn category-change-R
  "Takes a set of categories and a reporter and returns a reporter that
  tracks the input reporter's value, but only when it has a change in
  any of the given categories; the tracking reporter is only
  guaranteed to be up to date as of the last such change. The
  categories may instead be given as a function from the reporter's
  value to the categories, in which case they are recomputed whenever
  the reporter's value changes."
  [categories reporter]
  (assert (reporter? reporter))
  (cond (fn? categories)
        (make-reporter
         :value-source reporter
         :categories #{universal-category}
         :categories-fn categories
         :calculator category-change-calculator)
        (or (nil? categories)
            (= categories [universal-category]))
        reporter ; The categories don't make a difference.
        :else
        (make-reporter
         :value-source reporter
         :categories categories
         :calculator category-change-calculator)))
