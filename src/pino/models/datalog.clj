(ns pino.models.datalog)

(defn build-search [{opts :search} params]
  (let [opts (or opts {})]
    (reduce-kv
     (fn [acc attr value]
       (if (and (not-empty (str value))
                (not= value (keyword "")))
         (if-let [f (get opts attr)]
           (merge-with into acc (f value))
           acc)
         acc))
     {:find '[?e]}
     params)))

(defn query-to-datalog [query]
  (let [find     (:find query '[?e])
        in       (-> query :in keys)
        values   (->  query :in vals)
        order-by (:order-by query)
        offset   (:offset query 0)
        limit    (:limit query)
        q        `[:find ~@find
                   :in ~@in
                   :where
                   ~@(:where query)
                   ~@(if order-by
                       [:order-by order-by]) 
                   :offset ~offset
                   :limit ~limit]]
    `[~q ~@values]))

