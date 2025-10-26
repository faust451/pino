(ns pino.models.malli-ext
  (:require [malli.registry :as mr]
            [malli.core :as m]
            [malli.transform :as mt]
            [malli.experimental.time :as met]
            [malli.experimental.time.transform :as mett]
            [malli.error :as me]
            [tick.core :as t]
            [pino.utils.date :as date]
            [failjure.core :as f]))

(def NotEmptyString
  (m/-simple-schema
   {:type    `NotEmptyString
    :compile (fn [_properties opts _options]
               (let [{:keys [min max]} _properties]
                 {:pred            string?
                  :min             1
                  :max             1
                  :type-properties {:error/fn (fn [error a]
                                                (str "should be between " min " and " max ", was " error a))}}))}))


(def Email
  [:and
   [:string {:min           1
             :error/message {:en "email should not be empty"}}]
   [:re {:error/message {:en "Invalid email address"}} #"^[\w-\+\.]+@([\w-]+\.)+[\w-]{2,4}$"]])

(defn fail [errors]
  (prn "fail " errors)
  (if-let [[attr [err]] (-> errors seq first)]
    (assoc (f/fail (str attr " " err)) :errors errors)))

(defn inst? [o]
  (satisfies? date/IDate o))

(defn- try-to-pase-date [s pattern]
  (try
    (cond-> s
      (string? s) (date/parse pattern)
      (inst? s)   (date/inst))
    (catch java.time.format.DateTimeParseException ex
      s)))

(def Date
  (m/-simple-schema
   {:type    `Date
    :compile (fn [_properties opts _options]
               (let [{:keys [pattern]} _properties
                     error-msg         (format "Invalid date format, expected %s"
                                               pattern)]
                 {:pred            inst?
                  :type-properties {:decode/string #(try-to-pase-date % pattern)
                                    :error/message error-msg}}))}))



(def transformer
  (mt/transformer
   mt/string-transformer
   {:decoders {:float (fn [x] (float x))}}))

(def custom-types
  {:date Date
   :email Email
   :non-empty-string
   (m/-simple-schema {:type          :string
                      :pred          :string?
                      :property-pred (m/-min-max-pred count)})})

(def registry
  (merge
   (m/default-schemas)
   custom-types))

(defn get-schema [schema]
  (m/schema (cond-> schema
              (var? schema) (deref))
            {:registry registry}))

(defn coerce [schema attrs]
  (let [schema (get-schema schema)
        on-fail #(-> % :explain (me/humanize) fail)]
    (m/coerce schema attrs transformer identity on-fail)))

(defn validate [schema value]
  (let [schema    (get-schema schema)
        validator (m/validator schema)]
    (if (validator value)
      value
      (-> schema
        (m/explain value)
        (me/humanize)
        fail))))

;; ;; (let [model (-> {:model/ident :account}
;; ;;               (q/where {:account/id 1})
;; ;;               (q/order-by [:db/created-at :asc])
;; ;;               (q/query q/count-total))
;; ;;       q     (q/build-query model {})]
;; ;;   q)


