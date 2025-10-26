(ns pino.models.query
  (:require [pino.models.datalog :as dl]))

(def default-per-page 15)
(def count-total
  ^::aggregate
  {:find '[(count ?e) .]})

(defn- pages [{page     :page
               per-page :per-page}]
  (let [per-page (or per-page default-per-page)
        page     (or page 1)]
    {:limit  per-page
     :offset (* per-page (abs (- page 1)))}))

(defn pagination? [model]
  (get-in model [:scoped :pagination]))

(defn pagination [model]
  (assoc-in model [:scoped :pagination] true))

(defn query [model pred]
  (update-in model [:scoped :query] (fnil conj #{}) pred))

(defn limit [model limit]
  (assoc-in model [:scoped :limit] 10))

(defn where [model pred]
  (update-in model [:scoped :where] merge pred))

(defn order-by [model & order]
  (update-in model [:scoped :order-by] (fnil into []) order))

(defn is-aggregate? [pred]
  (-> pred meta ::aggregate))

(defn << [query pred]
  (if (is-aggregate? pred)
    (as-> query q'
      (dissoc q' :limit :offset :order-by :find)
      (assoc q' :find [])
      (merge-with into q' pred))
    (merge-with into query pred)))

(defn- compose-query [query {{pred :query} :scoped}]
  (reduce << query pred))

(defn- compose-where [{{pred :where} :scoped}]
  (reduce-kv
   (fn [acc attr value]
     (update acc :where conj ['?e attr value]))
   {:where []}
   pred))

(defn- ref-var [k]
  (symbol (str "?" (namespace k) "-" (name k))))

(defn- compose-order-by [{{pred :order-by} :scoped}]
  (letfn [(order [[attr order]]
            (let [ref (ref-var attr)]
              {:find     [ref]
               :where    [['?e attr ref]]
               :order-by [ref order]}))]
    (apply merge-with
           into
           {:find  []
            :where []}
           (map order pred))))

(defn build-query [{ident :model/ident
                    :as   model} params]
  (let [model (where model {:db/type ident})
        q     (merge-with into
                          (dl/build-search model params)
                          (if (pagination? model)
                            (pages params))
                          (compose-where model)
                          (compose-order-by model))]
    (compose-query q model)))

