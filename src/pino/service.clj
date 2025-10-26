(ns pino.service
  (:require [starfederation.datastar.clojure.expressions :refer [->expr]]
            [ring.util.response :as res]
            [pino.env :as env]
            [pino.datastar-utils :as ds-utils]
            [crypto.password.bcrypt]
            [malli.core :as malli]
            [malli.transform :as mt]
            [taoensso.telemere :as tel]
            [starfederation.datastar.clojure.api :as d*]
            [failjure.core :as f]
            [pino.model :as m]
            [pino.ui :as ui]))

;; A thin layer on top of Data-star
;; defcomp defview defaction

(def ^:dynamic *sse* nil)
(def routes (atom {}))

(defn- push-notification [sse msg]
  (let [html (ui/html (ui/notification msg))]
    (d*/patch-elements! sse html {d*/selector   "#notify"
                                  d*/patch-mode d*/pm-inner})))

(defn- push-redirect [sse path]
  (d*/execute-script! sse (->expr (setTimeout
                                   #(window.location.assign ~path)
                                   3000))))

(defn wrap-decode-signal-keys [handler signal]
  #(-> %
     (update-in [:params signal] ds-utils/decode-signals-keys)
     (handler)))

(defn add-routes [ident routes']
  (swap! routes assoc ident routes'))

(defn action-handler [{ident      :ident
                       handler    :handler
                       signal     :signal
                       sensetive  :sensetive
                       redirect   :redirect
                       notify-msg :notify}]
  (fn [{sse :sse :as req}]
    (tel/log! {:level     :debug
               :id        ident
               :sensetive sensetive
               :data      (select-keys req [:params])})
    (let [result (handler req)
          msg    (if (f/failed? result)
                   (:message result)
                   notify-msg)]
      (if msg
        (push-notification sse msg))
      (if (f/ok? result)
        (cond
          redirect (push-redirect sse redirect)
          signal
          (d*/patch-signals! sse (->expr ~{signal result})))))))

(defn view-handler [{view     :handler
                     fragment :fragment
                     layout   :layout}]
  (fn [req]
    (let [layout (or layout identity)
          html   (cond->> (view req)
                   (not fragment) (ui/page layout)
                   :always        (ui/html))]
      (if (d*/datastar-request? req)
        (d*/patch-elements! (:sse req) html {d*/patch-mode d*/pm-replace})
        (-> html
          (res/response)
          (res/content-type "text/html"))))))

(defn add-view [{ident :ident
                 path  :path
                 :as   view}]
  (let [handler (view-handler view)]
    (add-routes ident [path {:get handler
                             :put handler}])))

(defmacro defaction [action-ref opts & body]
  "Define datastar action @put('/...' {}) always PUT method
   opts
   :req passed to datastar @put as request-options 
   :notify (string) pushed to client on success, if acton result with HasFailed
     then :messaged pushed to client
   :signal passed to datastar @put as request-options as filter-signal"
  (let [ident    (symbol (str (ns-name *ns*)) (name action-ref))
        signal   (some-> opts :signal name)
        path     (->> ident hash (str "/"))
        req-opts (:req opts {})
        req-opts (cond-> req-opts
                   (not (nil? signal))
                   (assoc :filterSignals {:include `(RegExp. ~signal "i")}))
        ds-expr  (->expr (@put ~path ~req-opts))]
    `(def ~action-ref
       (let [f#           (fn ~@body)
             action#      (assoc ~opts :ident '~ident :handler f# :path ~path)
             handler#     (action-handler action#)
             wrap-signal# (if-let [signal# (:signal ~opts)]
                            #(wrap-decode-signal-keys % signal#))]
         (add-routes ~ident [~path {:middleware [wrap-signal#] 
                                    :put        handler#}])
         ~ds-expr))))

  (defmacro defview [view-ref opts & body]
    "Define view
     opts
     :path routing for view
     :layout layout
     body - [args] (...) should return valid hiccup"
    (let [ident    (symbol (str (ns-name *ns*)) (name view-ref))
          signal   (some-> opts :signal name)
          path     (or (:path opts) (->> ident hash (str "/")))
          req-opts (:req opts {})
          req-opts (cond-> req-opts
                     (not (nil? signal))
                     (assoc :filterSignals {:include `(RegExp. ~signal "i")}))
          ds-expr  (->expr (@get ~path ~req-opts))]
      `(def ~view-ref
         (let [f#    (fn ~@body)
               view# (assoc ~opts :ident '~ident :handler f#)]
           (add-view view#)
           ~ds-expr))))

(deftype Component [ds-expr opts]
  clojure.lang.IFn
  (invoke [this]
    (let [{:keys [init signal]} opts]
      [:div {:data-on-signal-patch-filter (->expr {:include (RegExp. ~signal "i")})
             :data-on-signal-patch ds-expr}
       (if init
         (init))])))

(defmacro defcomp [comp-ref opts & body]
  "Define reactive component, listen to signal and re-render itself on
  signal change"
  (let [ident    (symbol (str (ns-name *ns*)) (name comp-ref))
        signal   (some-> opts :signal name)
        path     (or (:path opts) (->> ident hash (str "/")))
        req-opts (:req opts {})
        req-opts (cond-> req-opts
                   (not (nil? signal))
                   (assoc :filterSignals {:include `(RegExp. ~signal "i")}))
        ds-expr  (->expr (@put ~path ~req-opts))]
    `(def ~comp-ref
       (let [f#    (fn ~@body)
             view# (merge ~opts {:ident    '~ident
                                 :handler  f#
                                 :path     ~path
                                 :fragment true})]
         (add-view view#)
         (->Component ~ds-expr ~opts)))))
