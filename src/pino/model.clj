(ns pino.model
  (:require [failjure.core :as f]
            [pino.store :as store]
            [pino.models.query :as q]
            [tick.core :as t]
            [pino.malli-ext :as malli-ext :refer [coerce]]
            [malli.core :as m]
            [malli.error :as me]))

(defn- calc-total-pages [total-docs {per-page :limit}]
  (let [total-pages (quot total-docs per-page)]
    (if (> (- total-docs (* total-pages per-page)) 0)
      (+ total-pages 1)
      total-pages)))

(defn- current-page [{offset :offset
                      limit  :limit}]
  (/ offset limit))

(defn only-acceptable-attrs [{acceptable-attrs :acceptable-attrs} attrs]
  (cond-> attrs
    (seq acceptable-attrs)
    (select-keys acceptable-attrs)))

(defn only-view-attrs [{view-attrs :view-attrs} attrs]
  (cond-> attrs
    (seq view-attrs)
    (select-keys view-attrs)))

(def where q/where)
(def order-by q/order-by)
(def query q/query)

(defn search [model params]
  (let [q        (-> model
                   (q/pagination)
                   (q/build-query params))
        ids      (sequence (map first) (store/q q))
        entities (store/pull-many '[*] ids)
        total    (store/q (q/<< q q/count-total))
        total    (or total 0)] 
    {:result       entities
     :total        total
     :current-page (current-page q)
     :total-pages  (calc-total-pages total q)}))

(defn create! [{ident          :model/ident
                before-create  :before-create
                schema         :schema
                {where :where} :scoped
                :or            {before-create identity}
                :as            model} attrs]
  (let [attrs (merge {:db/type ident} where attrs)]
    (f/ok->> attrs
      (coerce schema)
      (before-create)
      (store/persist!))))

(defn patch! [{schema :schema
              :as    model} attrs]
  (let [entity (store/retrieve (:db/id attrs))
        attrs  (only-acceptable-attrs model attrs) ]
    (if entity
      (f/ok->> attrs
        (merge entity)
        (coerce schema)
        (store/persist!)
        (only-view-attrs model))
      (f/fail "DB entity not found"))))
