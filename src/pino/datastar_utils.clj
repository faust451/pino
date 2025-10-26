(ns pion.datastar-utils)

(defn decode-signals-keys [m]
  (reduce-kv
   (fn [acc k v]
     (if (map? v)
       (reduce-kv
        (fn [acc k-sub v]
          (assoc acc (keyword (name k) (name k-sub)) v))
        acc
        v)
       (assoc acc k v)))
   {}
   m))

(defn encode-signals-keys [m]
  (reduce-kv
   (fn [acc k v]
     (let [ns (namespace k)]
       (if ns
         (assoc-in acc [ns (name k)] v)
         (assoc acc k v))))
   {}
   m))
