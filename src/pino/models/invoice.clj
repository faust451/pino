(ns pino.models.invoice
  (:require [pino.utils.date :as date]
            [pino.models.query :as q]
            [tick.core :as t]))

(def status [:paid :outstanding :overdue])

(def Item
  [:map
   [:item/title :string]
   [:item/quantity :int]
   [:item/unit :int]
   [:item/price :int]
   [:item/amount :int]])

(def Invoice
  [:map
   [:db/type [:= :invoice]]
   [:invoice/number :string [:string {:min 5 :max 50}]]
   [:invoice/vat-number :string]
   [:invoice/due-date [:date {:pattern date/uk-date-format}]]
   [:invoice/issue-date [:date {:pattern date/uk-date-format}]]
   [:invoice/total-amount :float]
   [:invoice/tax-amount :float]
   [:invoice/subtotal-amount :float]
   [:invoice/status [:and :keyword `[:enum ~@status]]]
   [:customer/company-number :string]
   [:customer/company-name [:string {:min 1 :max 50}]]
   [:account/id :int]
   [:invoice/items [:maybe Item]]])

(defn interval [period]
  (if-let [period (case period
                    "year"    (t/new-period 1 :years)
                    "quarter" (t/new-period 3 :months)
                    "month"   (t/new-period 1 :months)
                    "week"    (t/new-period 1 :weeks)
                    nil)]
    (let [start (t/<< (t/date) period)
          end   (t/date)]
      '{:beginning (date/to-date start)
        :end       (date/to-date end)})))

(defn by-status [status]
  {:where [['?e :invoice/status status]]})

(defn by-period [period]
  {:where '[[?e :invoice/issue-date ?issue-date]
            [(<= ?beginning-date ?issue-date)]
            [(>= ?end-date ?issue-date)]]
   :in    {'?beginning-date (:beginning period)
           '?end-date       (:end period)}})

(defn by-number [number]
  {:where '[[?e :invoice/number ?number]
            [(clojure.string/starts-with? ?number ?invoice-number)]]
   :in    {'?invoice-number number}})

(defn calc-status [{due-date :invoice/due-date}]
  (if (t/<= due-date (t/today))
    :outstanding
    :overdue))

(defn assign-status [invoice]
  (assoc invoice :invoice/status (calc-status invoice)))

(def stats-by-status
  ^::q/aggregate
  {:find  '[?status (count ?e) (sum ?total-amount)]
   :where '[[?e :invoice/status ?status]
            [?e :invoice/total-amount ?total-amount]]})

(def  stats
  ^::q/aggregate
  {:find  '[(count ?e) (sum ?total-amount)]
   :where '[[?e :invoice/total-amount ?total-amount]]})

(def model
  {:model/ident   :invoice
   :schema        #'Invoice
   :search        {:period #'by-period
                   :status #'by-status
                   :number #'by-number}
   :before-create assign-status})

