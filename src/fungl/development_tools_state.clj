(ns fungl.development-tools-state)

;; This namespace must not depend on any other fungl or flow-gl namespace.
;; It is required by low level namespaces such as
;; fungl.swing.root-renderer, which are in turn required by the
;; development tools user interface. See fungl.development-tools.

(def ^:dynamic state-atom)

(defn state-bindings []
  {#'state-atom (atom {})})

(defn start-event-handling! []
  (swap! state-atom assoc :event-handling-log []))

(defn start-rendering! []
  (swap! state-atom
         assoc
         :rendering-log
         {}))

(defn end-rendering! []
  (swap! state-atom
         assoc
         :saved-rendering-log
         (:rendering-log @state-atom)))

(defn swap-rendering-log! [function]
  (swap! state-atom update :rendering-log function))

(defn write-to-event-handling-log! [message]
  (swap! state-atom update :event-handling-log conj message))
