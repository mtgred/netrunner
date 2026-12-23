(ns nr.auth
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require
   [cljs.core.async :refer [<!]]
   [nr.ajax :refer [GET POST]]
   [nr.appstate :refer [app-state]]
   [nr.local-storage :as ls]
   [nr.path :refer [path]]
   [reagent.core :as r]
   [views.auth-menu :as view]
   [views.utils :refer [valid-email?]]))

(defn authenticated [f]
  (if-let [user (:user @app-state)]
    (f user)
    (do (.modal (js/$ "#login-form") "show")
        nil)))

(defn handle-post [event form s]
  (.preventDefault event)
  (swap! s dissoc :flash-message)
  (let [params (-> event .-target js/$ .serialize)
        _ (.-serialize (js/$ (.-target event)))] ;; params is nil when built in :advanced mode. This fixes the issue.
    (go (let [response (<! (POST (str "/" (name form)) params))]
          (if-let [message (view/post-message form (:status response) (:json response))]
            (swap! s assoc :flash-message message)
            (-> js/document .-location (.reload true)))))))

(defn handle-logout [event]
  (.preventDefault event)
  (go (<! (POST "/logout" nil))
      (ls/remove-sync-settings!)
      (-> js/document .-location (.reload true))))

(defn check-username [value s]
  (go (let [response (<! (GET (str "/check-username/" value)))]
        (swap! s assoc :flash-message (view/check-message :username (:status response))))))

(defn check-email [value s]
  (go (let [response (<! (GET (str "/check-email/" value)))]
        (swap! s assoc :flash-message (view/check-message :email (:status response))))))

(defn register [event s]
  (.preventDefault event)
  (if-let [message (view/register-error @s)]
    (swap! s assoc :flash-message message)
    (handle-post event :register s)))

(defn- show [form] #(.modal (js/$ (str "#" (name form) "-form")) "show"))

(defn- field-attrs
  "The attributes of the input for field of the sign up form, as s keeps their values."
  [s field]
  (let [on-change #(swap! s assoc field (-> % .-target .-value))
        invalid-email #(when-not (valid-email? (.. % -target -value))
                         (swap! s assoc :flash-message "Please enter a valid email address"))]
    (merge {:ref (name field) :value (field @s) :on-change on-change}
           (case field
             :email {:on-blur #(do (check-email (-> % .-target .-value) s) (invalid-email %))}
             :username {:on-blur #(check-username (-> % .-target .-value) s)}
             :password nil
             :confirm-password {:on-blur #(let [value (-> % .-target .-value)]
                                            (when-not (subs value 0 (count (:password @s)))
                                              (swap! s assoc :flash-message "Please enter matching passwords")))}))))

(defn- form-ctx
  "The ctx of a form that keeps its state in s."
  [s]
  {:on (fn [element & [form field]]
         (case element
           :submit {:on-submit (if (= :register form) #(register % s) #(handle-post % form s))}
           :input (case form
                    :register (field-attrs s field)
                    :forgot {:on-blur #(when-not (valid-email? (.. % -target -value))
                                         (swap! s assoc :flash-message "Please enter a valid email address"))}
                    :login nil)
           :show {:on-click (show form)}))})

(defn- form [view]
  (r/with-let [s (r/atom {:flash-message ""})]
    [view (form-ctx s) (:flash-message @s)]))

(def ^:private menu-ctx
  {:href path
   :on (fn [element]
         (case element
           :logout {:on-click handle-logout}
           :signup {:on-click (fn [] (.focus (js/$ "input[name='email']")))}))})

(defn auth-menu []
  [view/auth-menu (:user @app-state) menu-ctx])

(defn auth-forms []
  (when-not (:user @app-state)
    [:div
     [form view/register-form]
     [form view/login-form]
     [form view/forgot-form]]))
