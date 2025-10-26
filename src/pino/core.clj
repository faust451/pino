(ns pino.core
  (:require [pino.service :refer [defaction defview defcomp]]
            [pino.model :as model]))

;; web layer
(def acceptable-attrs
  [:db/id :user/last-name :user/first-name :company/logo])

(def view-attrs
  (into acceptable-attrs [:user/email]))

(def account-model
  (assoc account/model
         :acceptable-attrs acceptable-attrs
         :view-attrs view-attrs))

(defn upload-s3 [{:keys [filename tempfile]}]
  '(let [res (s3/resource :images "bin" filename)]
     (s3/upload res tempfile)))

(defaction patch
  {:notify "Account was updated"
   :signal :account}
  [{{account :account} :params :as req}]
  (m/patch account-model account))

(defaction upload-logo
  {:req    {:contentType :form}
   :notify "Company logo was updated"
   :signal :account}
  [{{logo :logo-image} :params :as req}]
  (let [url (upload-s3 logo)]
    (m/patch account-model (assoc env/*account* :company/logo url))))

(defview profile
  {:path   "/profile"
   :layout dashboard}
  [req]
  (v/form {:account     env/*account*
           :patch       patch
           :upload-logo upload-logo}))


;; ----
;; reactive component
(defcomp select-company
  {:signal :company-name
   :init   ui/company-autocomplete-input}
  [{{q :company-name} :params :as req}]
  (ui/company-autocomplete-input (search-company q)))

(defview signup
  {:path "/signup"
   :layout onboarding}
  [req]
  [:form
   (select-company)
   [:div
    [:label "First Name"]
    [:input {:data-bind "account.user.first-name"}]]])


;; -----
;; data layer

(let [model (m/where account/model {:account/id 1})]
  (m/search model {:status :paid}))

(let [model (m/where account/model {:account/id 1})]
  (m/create! model {}))
