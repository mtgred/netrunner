(ns web.pages.next.auth
  "Sign up, log in, password reset and sign out. The forms post as the SPA's do, to the same
  handlers, and the page shows their flash message or reloads."
  (:require
   [views.auth-menu :refer [check-message post-message register-error]]
   [views.utils :refer [valid-email?]]
   [web.auth :as auth]
   [web.pages.next.ds :as ds]))

(defn- flash [request form message]
  (ds/respond request {:patch [:p.flash-message message] :selector (str "#" (name form) "-form .flash-message")}))

(defn- reload
  "Reloads the page, with the cookies of a handler's response set for the whole site: without a path
  they would only go to /next/auth."
  [request {:keys [cookies]}]
  (ds/respond request {:script "location.reload()" :cookies (update-vals cookies #(assoc % :path "/"))}))

(defn- post [form handler request]
  (let [{:keys [status body] :as response} (handler request)]
    (if-let [message (post-message form status body)]
      (flash request form message)
      (reload request response))))

(defn login-handler [request] (post :login auth/login-handler request))

(defn forgot-handler [request] (post :forgot auth/forgot-password-handler request))

(defn register-handler [request]
  (if-let [message (register-error (:params request))]
    (flash request :register message)
    (post :register auth/register-handler request)))

(defn logout-handler [request]
  (reload request (auth/logout-handler request)))

(defn check-handler
  "The flash message for a sign up or reset field the user left."
  [request]
  (let [{:keys [form field value]} (ds/data request)
        check #(check-message field (:status (% (assoc request :path-params {field value}))))]
    (case [form field]
      [:register :username] (flash request :register (check auth/check-username-handler))
      [:register :email] (flash request :register (check auth/check-email-handler))
      [:forgot :email] (if (valid-email? value)
                         {:status 204}
                         (flash request :forgot "Please enter a valid email address"))
      {:status 204})))
