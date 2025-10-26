(ns pino.models.account
  (:require [failjure.core :as f]
            [pino.malli-ext :refer [validate]]
            [crypto.password.scrypt :refer [encrypt]]))

(def Account
  [:map
   [:company/id [:string {:min           1
                          :error/message {:en "company name should not be empty"}}]]
   [:company/name [:string {:min           1
                            :error/message {:en "company name should not be empty"}}]]
   [:company/logo-url {:optional true} :string]
   [:user/email :email]
   [:user/first-name [:string {:min           1
                               :error/message {:en "user first name should not be empty"}}]]
   [:user/last-name [:string {:min           1
                              :error/message {:en "user last name should not be empty"}}]]])

(def PasswordConfirmation
  [:and
   [:map
    [:account/confirmed [:= {:error/message "Account is not confirmed by email"}
                         true]]
    [:password [:string {:min           4
                         :max           10
                         :error/message "Password must be between 6 and 15 characters long."}]]
    [:password-confirmation [:string {:error/message "Password confirmation is required"}]]]
   [:fn {:error/message "Password and confirmation do not match."}
    (fn [{:keys [password password-confirmation]}]
      (= password password-confirmation))]])

(defn assoc-confirmation-code [doc]
  (let [code (apply str (utils/random-numbers 5))]
    (assoc doc :user/confirmation-code code)))

(defn confirm-code [code account]
  (if (= code (:user/confirmation-code account))
    (assoc account :account/confirmed true)
    (f/fail "Confirmation code mismatch")))

(defn set-password [account password]
  (f/if-let-ok? [_ (validate PasswordConfirmation (merge account password))]
    (assoc account :account/password (encrypt (:password password)))))

(def model
  {:model/ident   :account
   :schema        #'Account
   :order-by      [:db/created-at :desc]
   :before-create assoc-confirmation-code})
